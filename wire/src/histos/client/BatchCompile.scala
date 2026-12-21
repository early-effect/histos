package histos.client

import histos.plugin.{PluginArgs, PluginTaskId}
import histos.server.Call
import histos.task.TaskId
import histos.{CompileExtent, MainClass, Platform, PlatformSelection, ScalaSelection}

/** `compile`, `preview compile`, `run`, and `preview run`. */
private[client] object BatchCompile:
  final case class Selection(
      args: List[String],
      platforms: Option[PlatformSelection],
      versions: Option[ScalaSelection],
      main: Option[MainClass],
      tests: Boolean,
  )

  def peel(args: List[String], compiling: Boolean, running: Boolean): Either[String, Selection] =
    def loop(
        rest: List[String],
        kept: List[String],
        platforms: List[String],
        versions: List[String],
        main: Option[MainClass],
        tests: Boolean,
    ): Either[String, Selection] =
      rest match
        case Nil =>
          val chosen =
            if platforms.isEmpty then Right(None)
            else PlatformSelection.from(platforms.reverse).left.map(_.message).map(Some(_))
          val scalas =
            if versions.isEmpty then Right(None)
            else ScalaSelection.from(versions.reverse).left.map(_.message).map(Some(_))
          for
            selected <- chosen
            asked    <- scalas
            _        <- selected match
              case Some(PlatformSelection.Only(values)) if running && values.all.distinct.size != 1 =>
                Left(histos.SelectionError.RunMany(values).message)
              case _ => Right(())
            _ <- asked match
              case Some(ScalaSelection.Only(first, more)) if running && more.nonEmpty =>
                Left(histos.SelectionError.RunScalaMany(first :: more).message)
              case _ => Right(())
          yield Selection(kept.reverse, selected, asked, main, tests)
        case "--platform" :: Nil            => Left("--platform needs a platform")
        case "--platform" :: value :: tail  => loop(tail, kept, value :: platforms, versions, main, tests)
        case "--scala" :: Nil               => Left("--scala needs a Scala version")
        case "--scala" :: value :: tail     => loop(tail, kept, platforms, value :: versions, main, tests)
        case "--tests" :: tail if compiling =>
          if tests then Left("compile --tests is already set")
          else loop(tail, kept, platforms, versions, main, tests = true)
        case "--tests" :: _                       => Left("only compile takes --tests")
        case "--main" :: Nil                      => Left("--main needs a class")
        case "--main" :: value :: tail if running =>
          if main.isDefined then Left("run --main is already set")
          else
            MainClass
              .from(value)
              .left
              .map(_.message)
              .flatMap(found => loop(tail, kept, platforms, versions, Some(found), tests))
        case "--main" :: _ => Left("only a module run takes --main")
        case token :: tail => loop(tail, token :: kept, platforms, versions, main, tests)
    loop(args, Nil, Nil, Nil, None, tests = false)

  def compile(args: List[String], preview: Boolean): Either[String, Call] =
    peel(args, compiling = !preview, running = false).flatMap: selected =>
      BatchWords
        .projects(selected.args.drop(if preview then 2 else 1))
        .map: names =>
          val platforms = selected.platforms.getOrElse(PlatformSelection.All)
          val versions  = selected.versions.getOrElse(ScalaSelection.All)
          if preview then Call.PreviewCompile(names, platforms, versions)
          else
            val sources = if selected.tests then CompileExtent.MainAndTest else CompileExtent.Main
            Call.Compile(names, platforms, versions, sources)

  def run(args: List[String], argv: List[String], preview: Boolean): Either[String, Batch.Parsed] =
    val body = if preview then args.drop(1) else args
    peel(body, compiling = false, running = true).flatMap: selected =>
      selected.args match
        case "run" :: name :: rest =>
          val positional = rest match
            case token :: Nil if !token.startsWith("-") => Some(token)
            case Nil                                    => None
            case _                                      => None
          if rest.nonEmpty && positional.isEmpty then Left("run takes one module and an optional platform")
          else named(name, positional, selected, argv, preview)
        case _ => Left("run needs a module")

  private def named(
      name: String,
      positional: Option[String],
      selected: Selection,
      argv: List[String],
      preview: Boolean,
  ): Either[String, Batch.Parsed] =
    val positionalPlatform =
      positional match
        case None        => Right(None)
        case Some(token) =>
          Platform.from(token).left.map(_.message).map(found => Some(PlatformSelection.only(found)))
    positionalPlatform.flatMap: fromPositional =>
      namedPlatform(name, positional, fromPositional, selected, argv, preview)

  private def namedPlatform(
      name: String,
      positional: Option[String],
      fromPositional: Option[PlatformSelection],
      selected: Selection,
      argv: List[String],
      preview: Boolean,
  ): Either[String, Batch.Parsed] =
    val platform = selected.platforms.orElse(fromPositional)
    if name.contains("/") then
      if positional.isDefined || selected.platforms.isDefined then Left(s"'$name' does not take a platform")
      else if argv.nonEmpty then Left(s"'$name' does not take program arguments")
      else
        PluginTaskId
          .parse(name)
          .left
          .map(_.message)
          .map: id =>
            if preview then Batch.Parsed.Ready(Call.PreviewRun(id.render, None))
            else Batch.Parsed.Ready(Call.Task(id.render, PluginArgs.empty))
    else
      TaskId
        .from(name)
        .left
        .map(_ => s"'$name' is not a module")
        .flatMap: id =>
          val task = id.builtIn
          if task && (positional.isDefined || selected.platforms.isDefined) then
            Left(s"'${id.value}' does not take a platform")
          else if task && argv.nonEmpty then Left(s"'${id.value}' does not take program arguments")
          else if task then
            Right(
              if preview then Batch.Parsed.Ready(Call.PreviewRun(id.value, None))
              else Batch.Parsed.Ready(Call.Task(id.value, PluginArgs.empty))
            )
          else if preview then
            Right(Batch.Parsed.Ready(Call.PreviewRun(id.value, platform, selected.main, selected.versions)))
          else Right(Batch.Parsed.Program(id.value, platform, argv, selected.main, selected.versions))
end BatchCompile
