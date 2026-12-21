package histos.scalafix

import histos.plugin.{InvocationPluginEvent, PluginEventError, PluginEvents, PluginRunError}
import histos.resolve.{BuildResolvers, Resolve, ToolId, ToolRequest, ToolRole, ToolRoots, ToolVariant, Transitivity}
import histos.{Dep, DepKind, Platform, ProjectGraph, ScalaVersion, Scalafix}

import java.nio.file.Path

import zio.{IO, ZIO}

/** `histos scalafix`: the declared configuration, the locked scalafix-cli, then the tool. */
object ScalafixRun:
  val revision: String     = "0.14.10"
  val scalaBinary: String  = "2.13.18"
  val organization: String = "ch.epfl.scala"
  val artifact: String     = "scalafix-cli_2.13.18"

  def run(repo: Path, graph: ProjectGraph, check: Boolean): ZIO[Resolve, ScalafixError, String] =
    graph.scalafix match
      case Scalafix.Off      => ZIO.fail(ScalafixError.NotDeclared)
      case Scalafix.On(conf) =>
        for
          jars <- fetched(graph)
          _    <- cliJar(jars)
          javaBin = Path.of(sys.props.getOrElse("java.home", ".")).resolve("bin/java")
          args    = argv(check, repo.resolve(conf.relative), repo)
          code <- histos.plugin.Program
            .run(
              javaBin.toString :: "-cp" :: jars.mkString(java.io.File.pathSeparator) :: "scalafix.cli.Cli" :: args,
              repo,
              Silent,
            )
            .mapError(program)
          _ <- ZIO.when(code != 0)(ZIO.fail(ScalafixError.Failed(code)))
        yield if check then "scalafix check passed" else "scalafix wrote sources"

  private def fetched(graph: ProjectGraph): ZIO[Resolve, ScalafixError, List[Path]] =
    val request = ToolRequest(
      ToolId(ToolRole.Scalafix, ScalaVersion("2.13.18"), ToolVariant.Jvm),
      List(
        ToolRoots.of(
          Dep.trusted(organization, artifact, revision, DepKind.Java),
          ScalaVersion("2.13.18"),
          Platform.Jvm,
          Transitivity.Closure,
          None,
        )
      ),
      BuildResolvers(graph.resolvers),
    )
    ZIO
      .serviceWithZIO[Resolve](_.resolveTool(request))
      .mapBoth(ScalafixError.Resolved(_), classpath => classpath.artifacts.map(_.path))

  private def cliJar(jars: List[Path]): IO[ScalafixError, Path] =
    jars.find(_.getFileName.toString.startsWith("scalafix-cli")) match
      case Some(path) => ZIO.succeed(path)
      case None       => ZIO.fail(ScalafixError.MissingCli)

  private def argv(check: Boolean, conf: Path, repo: Path): List[String] =
    val mode = if check then List("--check") else Nil
    mode ++ List("--config", conf.toString, repo.toString)

  private def program(error: PluginRunError): ScalafixError =
    error match
      case PluginRunError.Failed(_) => ScalafixError.Failed(-1)
      case _                        => ScalafixError.Failed(-1)

  private object Silent extends PluginEvents.Invocation:
    def emit(event: InvocationPluginEvent): IO[PluginEventError, Unit] = ZIO.unit
end ScalafixRun
