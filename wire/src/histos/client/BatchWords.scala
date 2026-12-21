package histos.client

import histos.lock.{DispositionSubject, LockMode, LockPrecedence, PrecedenceFault}
import histos.server.{Call, ResolveAction}
import histos.{ProjectName, ScalaSelection}

/** Shared argv helpers for the native parse families. */
private[client] object BatchWords:
  def projects(raw: List[String]): Either[String, List[ProjectName]] =
    raw.foldLeft[Either[String, List[ProjectName]]](Right(Nil)): (acc, token) =>
      acc.flatMap: have =>
        if token.startsWith("-") then Left(s"'$token' is not a project")
        else ProjectName.from(token).left.map(_.message).map(name => have :+ name)

  def names(raw: List[String]): Either[String, List[ProjectName]] =
    raw.foldLeft[Either[String, List[ProjectName]]](Right(Nil)): (acc, token) =>
      acc.flatMap(have => ProjectName.from(token).left.map(_.message).map(name => have :+ name))

  def flag(args: List[String], name: String): (Boolean, List[String]) =
    (args.contains(name), args.filterNot(_ == name))

  def option(args: List[String], name: String): Either[String, (Option[String], List[String])] =
    def loop(
        rest: List[String],
        kept: List[String],
        found: Option[String],
    ): Either[String, (Option[String], List[String])] =
      rest match
        case Nil                     => Right((found, kept.reverse))
        case `name` :: Nil           => Left(s"$name needs a value")
        case `name` :: value :: tail =>
          if found.isDefined then Left(s"$name is already set")
          else loop(tail, kept, Some(value))
        case head :: tail => loop(tail, head :: kept, found)
    loop(args, Nil, None)

  def integers(args: List[String], name: String): Either[String, (Option[Int], List[String])] =
    option(args, name).flatMap:
      case (None, rest)      => Right((None, rest))
      case (Some(raw), rest) =>
        raw.toIntOption match
          case Some(value) => Right((Some(value), rest))
          case None        => Left(s"$name needs an integer")

  def repeated(args: List[String], name: String): Either[String, (List[String], List[String])] =
    def loop(
        rest: List[String],
        kept: List[String],
        found: List[String],
    ): Either[String, (List[String], List[String])] =
      rest match
        case Nil                     => Right((found.reverse, kept.reverse))
        case `name` :: Nil           => Left(s"$name needs a value")
        case `name` :: value :: tail => loop(tail, kept, value :: found)
        case head :: tail            => loop(tail, head :: kept, found)
    loop(args, Nil, Nil)

  def unknown(args: List[String]): Either[String, Unit] =
    args.find(_.startsWith("-")) match
      case Some(flag) => Left(s"'$flag' is not a flag this command takes")
      case None       => Right(())

  def scalas(values: List[String]): Either[String, ScalaSelection] =
    if values.isEmpty then Right(ScalaSelection.All)
    else ScalaSelection.from(values).left.map(_.message)

  def subject(call: Call): DispositionSubject =
    call match
      case Call.Compile(_, _, _, _) | Call.Test(_, _, _, _) | Call.Run(_, _, _, _, _, _) | Call.Task(_, _) |
          Call.PublishCheck(_, _) | Call.PublishLocal(_, _) | Call.PublishSnapshots(_) | Call.PublishGithub(_) |
          Call.PublishRelease(_, _) | Call.Assembly(_) | Call.PreviewCompile(_, _, _) | Call.PreviewTest(_, _, _, _) |
          Call.PreviewPublishLocal(_) | Call.PreviewPublishSnapshots(_) | Call.PreviewRun(_, _, _, _) |
          Call.Coverage(_) | Call.Contributed(_) =>
        DispositionSubject.Prepare
      case Call.Resolve(action) => DispositionSubject.Resolve(action)
      case Call.Watch(inner, _) => subject(inner)
      case _                    => DispositionSubject.Plain

  def admit(call: Call, lock: Option[LockMode]): Either[String, Option[LockMode]] =
    LockPrecedence.admit(subject(call), lock).left.map(_.message)

  def peelLock(args: List[String]): Either[String, (List[String], Option[LockMode], Option[List[String]])] =
    def loop(
        rest: List[String],
        kept: List[String],
        lock: Option[LockMode],
        refresh: Option[List[String]],
        selecting: Boolean,
    ): Either[String, (List[String], Option[LockMode], Option[List[String]])] =
      rest match
        case Nil                                        => Right((kept.reverse, lock, refresh.map(_.reverse)))
        case "--lock" :: _                              => Left(PrecedenceFault.UnknownLock("").message)
        case head :: tail if head.startsWith("--lock=") =>
          lock match
            case Some(_) => Left(PrecedenceFault.RepeatedLock.message)
            case None    =>
              LockPrecedence.fromToken(head.drop("--lock=".length)) match
                case Left(fault) => Left(fault.message)
                case Right(mode) => loop(tail, kept, Some(mode), refresh, selecting = false)
        case "--refresh" :: tail =>
          refresh match
            case Some(_) => Left(PrecedenceFault.RefreshRepeated.message)
            case None    => loop(tail, kept, lock, Some(Nil), selecting = true)
        case head :: tail if selecting && !head.startsWith("-") =>
          refresh match
            case Some(found) => loop(tail, kept, lock, Some(head :: found), selecting = true)
            case None        => loop(tail, head :: kept, lock, refresh, selecting = false)
        case head :: tail =>
          loop(tail, head :: kept, lock, refresh, selecting = false)
    loop(args, Nil, None, None, selecting = false)

  def splitDash(args: List[String]): (List[String], List[String]) =
    def loop(seen: List[String], rest: List[String]): (List[String], List[String]) =
      rest match
        case "--" :: tail => (seen.reverse, tail)
        case head :: tail => loop(head :: seen, tail)
        case Nil          => (seen.reverse, Nil)
    loop(Nil, args)
end BatchWords
