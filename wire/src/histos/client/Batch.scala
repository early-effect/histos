package histos.client

import histos.lock.LockMode
import histos.plugin.CommandName
import histos.server.{Call, CatalogQuery, WatchPolicy}
import histos.{MainClass, PlatformSelection, ScalaSelection}

/** Batch argv the native client sends. Illegal argv is usage. A program is not a call until the client fills the shell.
  */
object Batch:
  enum Parsed:
    case Ready(call: Call, lock: Option[LockMode] = None)
    case Program(
        id: String,
        platform: Option[PlatformSelection],
        args: List[String],
        main: Option[MainClass] = None,
        scala: Option[ScalaSelection] = None,
        lock: Option[LockMode] = None,
    )

    /** `None` is a kind this client does not ask. It still stays off the JVM path. */
    case Names(query: Option[CatalogQuery])
    case Version(lock: Option[LockMode] = None)
    case Stop
    case Reload
    case Reboot
    case Watch(inner: Parsed, policy: WatchPolicy, lock: Option[LockMode] = None)
    case Jvm(command: String, args: List[String])
    case Local(command: LocalCommand)
  end Parsed

  enum LocalCommand:
    case Help(words: List[String])
    case Completion(args: List[String])
    case Explain(id: String)
    case New(args: List[String])
    case Init(args: List[String])
    case Update(args: List[String])
    case Toolchain(args: List[String])

  def parse(args: List[String]): Either[String, Parsed] =
    args match
      case Nil             => Right(Parsed.Local(LocalCommand.Help(Nil)))
      case "~" :: Nil      => Left("watch needs a command")
      case "~" :: "~" :: _ => Left("watch does not nest")
      case "~" :: rest     =>
        val (policy, body) = rest match
          case "--restart" :: tail => (WatchPolicy.Restart, tail)
          case other               => (WatchPolicy.After, other)
        parse(body).flatMap: inner =>
          watchable(inner, policy).map(found => Parsed.Watch(found, policy, lockOf(found)))
      case "--explain" :: Nil       => Left("--explain needs a check id")
      case "--explain" :: id :: Nil => Right(Parsed.Local(LocalCommand.Explain(id)))
      case "--explain" :: _         => Left("--explain takes one check id")
      case "completion" :: rest     => Right(Parsed.Local(LocalCommand.Completion(rest)))
      case "complete" :: rest       => Right(Parsed.Names(CatalogQuery.parse(rest)))
      case "help" :: rest           => Right(Parsed.Local(LocalCommand.Help(rest)))
      case "new" :: rest            => Right(Parsed.Local(LocalCommand.New(rest)))
      case "init" :: rest           => Right(Parsed.Local(LocalCommand.Init(rest)))
      case "update" :: rest         => Right(Parsed.Local(LocalCommand.Update(rest)))
      case "toolchain" :: rest      => Right(Parsed.Local(LocalCommand.Toolchain(rest)))
      case "bsp" :: rest            => Right(Parsed.Jvm("bsp", rest))
      case "mcp" :: rest            => Right(Parsed.Jvm("mcp", rest))
      case "server" :: rest         => Right(Parsed.Jvm("server", rest))
      case "portal" :: rest         => Right(Parsed.Jvm("portal", rest))
      case "version" :: rest        =>
        peeled(rest).flatMap: (kept, lock, refresh) =>
          refuseRefresh(refresh).flatMap: _ =>
            BatchWords.unknown(kept).flatMap(_ => admitted(Call.Version, lock).map(_ => Parsed.Version(lock)))
      case "stop" :: rest =>
        plain(rest).map(_ => Parsed.Stop)
      case "reload" :: rest =>
        plain(rest).map(_ => Parsed.Reload)
      case "reboot" :: rest =>
        plain(rest).map(_ => Parsed.Reboot)
      case "run" :: rest =>
        val (kept, argv) = BatchWords.splitDash(rest)
        peeled("run" :: kept).flatMap: (ready, lock, refresh) =>
          refuseRefresh(refresh).flatMap: _ =>
            BatchCompile.run(ready, argv, preview = false).flatMap(attachLock(_, lock))
      case "preview" :: "run" :: rest =>
        peeled("preview" :: "run" :: rest).flatMap: (ready, lock, refresh) =>
          refuseRefresh(refresh).flatMap: _ =>
            BatchCompile.run(ready, Nil, preview = true).flatMap(attachLock(_, lock))
      case other =>
        peeled(other).flatMap: (ready, lock, refresh) =>
          command(ready, refresh).flatMap: call =>
            admitted(call, lock).map(mode => Parsed.Ready(call, mode))

  def lockOf(parsed: Parsed): Option[LockMode] =
    parsed match
      case Parsed.Ready(_, lock)                                                                              => lock
      case Parsed.Program(_, _, _, _, _, lock)                                                                => lock
      case Parsed.Version(lock)                                                                               => lock
      case Parsed.Watch(_, _, lock)                                                                           => lock
      case Parsed.Names(_) | Parsed.Stop | Parsed.Reload | Parsed.Reboot | Parsed.Jvm(_, _) | Parsed.Local(_) =>
        None

  private def command(args: List[String], refresh: Option[List[String]]): Either[String, Call] =
    args match
      case head :: _ if !reserved(head) =>
        refresh match
          case Some(_) => Left("--refresh belongs to resolve")
          case None    => Right(Call.Contributed(args))
      case _ =>
        BatchRest.parse(args, refresh)

  private def reserved(raw: String): Boolean =
    CommandName.from(raw).toOption.exists(CommandName.reserved.contains)

  private def peeled(
      args: List[String]
  ): Either[String, (List[String], Option[LockMode], Option[List[String]])] =
    BatchWords.peelLock(args)

  private def plain(args: List[String]): Either[String, Unit] =
    peeled(args).flatMap: (kept, lock, refresh) =>
      refuseRefresh(refresh).flatMap: _ =>
        lock match
          case Some(_) => Left("--lock is only valid when the command prepares dependencies")
          case None    => BatchWords.unknown(kept)

  private def refuseRefresh(refresh: Option[List[String]]): Either[String, Unit] =
    refresh match
      case Some(_) => Left("--refresh belongs to resolve")
      case None    => Right(())

  private def admitted(call: Call, lock: Option[LockMode]): Either[String, Option[LockMode]] =
    BatchWords.admit(call, lock)

  private def attachLock(parsed: Parsed, lock: Option[LockMode]): Either[String, Parsed] =
    parsed match
      case Parsed.Ready(call, _) =>
        admitted(call, lock).map(mode => Parsed.Ready(call, mode))
      case Parsed.Program(id, platform, args, main, scala, _) =>
        BatchWords
          .admit(Call.Run(id, platform, histos.server.RunLaunch.Tool(Map.empty, None), args, main, scala), lock)
          .map(mode => Parsed.Program(id, platform, args, main, scala, mode))
      case other => Right(other)

  private def watchable(inner: Parsed, policy: WatchPolicy): Either[String, Parsed] =
    inner match
      case Parsed.Watch(_, _, _)                                             => Left("watch does not nest")
      case Parsed.Program(_, _, _, _, _, _) if policy == WatchPolicy.Restart => Right(inner)
      case _ if policy == WatchPolicy.Restart                                => Left("--restart watches a program")
      case Parsed.Ready(_, _) | Parsed.Program(_, _, _, _, _, _)             => Right(inner)
      case Parsed.Version(_) | Parsed.Stop | Parsed.Reload | Parsed.Reboot | Parsed.Names(_) | Parsed.Jvm(_, _) |
          Parsed.Local(_) =>
        Left("watch needs a command the server can repeat")
end Batch
