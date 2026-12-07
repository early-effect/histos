package histos.mcp

import heddle.endpoint.Schema
import heddle.mcp.{Mcp, McpBuildError}
import histos.{
  CoverageFloorError,
  CoverageFloors,
  FloorInput,
  ProjectName,
  ProjectNameError,
  ScalaSelection,
  SelectionError,
}
import histos.cli.{Cli, Command, Completed, DepsAction, Grammar, LockChoice, ScaffoldChoice, SelectionText, Stdio}
import histos.coverage.{CoverageError, CoverageLines, Excludes}
import histos.jdk.Machine
import histos.scaffold.ImportSource
import histos.supply.{CommandRunner, PolicyWrite, ZipxConfirm}
import histos.version.{BumpPart, ShipName}

import java.nio.file.Path
import java.util.concurrent.TimeUnit

import zio.*
import zio.json.JsonCodec

private[mcp] object RepoTools:
  final case class Outcome(code: Int, out: String, err: String) derives Schema, JsonCodec
  object Outcome:
    def from(done: Completed): Outcome    = Outcome(done.exit.code, done.out, done.err)
    def invalid(message: String): Outcome = Outcome(2, "", message)

  final case class BaseArgs(base: String) derives Schema, JsonCodec
  final case class ExplainArgs(id: String) derives Schema, JsonCodec
  final case class FloorArgs(
      statements: Option[Int] = None,
      branches: Option[Int] = None,
      fileStatements: Option[Int] = None,
      fileBranches: Option[Int] = None,
      packageStatements: Option[Int] = None,
      packageBranches: Option[Int] = None,
  ) derives Schema,
        JsonCodec:
    def input: FloorInput = FloorInput(
      statements.map(BigInt(_)),
      branches.map(BigInt(_)),
      fileStatements.map(BigInt(_)),
      fileBranches.map(BigInt(_)),
      packageStatements.map(BigInt(_)),
      packageBranches.map(BigInt(_)),
    )
  final case class CoverageArgs(
      projects: List[String] = Nil,
      scala: List[String] = Nil,
      floors: Option[FloorArgs] = None,
      excludeClass: List[String] = Nil,
      excludeFile: List[String] = Nil,
  ) derives Schema,
        JsonCodec
  final case class BumpArgs(part: String = "patch", ships: List[String] = Nil) derives Schema, JsonCodec
  final case class NewArgs(name: String, bare: Boolean = false, branch: Option[String] = None) derives Schema, JsonCodec
  final case class InitArgs(bare: Boolean = false, from: Option[String] = None, branch: Option[String] = None)
      derives Schema,
        JsonCodec
  final case class SetupArgs(from: Option[String] = None, fix: Boolean = false, yes: Boolean = false)
      derives Schema,
        JsonCodec
  enum DepsOp derives Schema, JsonCodec:
    case Check, Update, Audit, Pr, Alert, Snapshot
  final case class DepsArgs(
      operation: DepsOp,
      yes: Boolean = false,
      security: Boolean = false,
      report: Boolean = false,
      open: Boolean = false,
      submit: Boolean = false,
  ) derives Schema,
        JsonCodec:
    def action: DepsAction = operation match
      case DepsOp.Check    => DepsAction.Check
      case DepsOp.Update   => DepsAction.Update(yes, security)
      case DepsOp.Audit    => DepsAction.Audit(report)
      case DepsOp.Pr       => DepsAction.Pr(security, open)
      case DepsOp.Alert    => DepsAction.Alert
      case DepsOp.Snapshot => DepsAction.Snapshot(submit)

  def install(
      base: Mcp[HistosMcp.Env],
      repo: Path,
      apiJar: Path,
      machine: Machine,
  ): Either[NonEmptyChunk[McpBuildError], Mcp[HistosMcp.Env]] =
    import HistosMcp.Names
    def fresh(name: Option[String], bare: Boolean, source: Option[ImportSource], branch: Option[String]) =
      Cli
        .fresh(repo, apiJar, name, ScaffoldChoice.from(bare, yes = true), source, branch, CommandRunner.captured)
        .provideSomeLayer[HistosMcp.Env](ZLayer.succeed(machine) ++ ZLayer.succeed(Stdio.redirected))
        .map(Outcome.from)
    for
      affected <- base.tool[BaseArgs](Names.affected, "List affected modules relative to base, or use all.")(args =>
        Cli.affected(repo, apiJar, Some(args.base)).map(Outcome.from)
      )
      explained <- affected.tool[ExplainArgs](Names.explain, "Explain a doctor check by id.")(args =>
        ZIO.succeed(Outcome.from(Cli.explain(args.id)))
      )
      covered <- explained.tool[CoverageArgs](
        Names.coverage,
        "Measure JVM test coverage. Select projects and Scala versions; floors are percentages. excludeClass and excludeFile are regex lists.",
      )(args => coverage(repo, apiJar, machine, args))
      bumped <- covered.tool[BumpArgs](
        Names.bump,
        "Move .next past the newest stable for the named ships; part is major, minor, or patch.",
      ): args =>
        BumpPart.values.find(_.token == args.part) match
          case None       => ZIO.succeed(Outcome.invalid("part must be major, minor, or patch"))
          case Some(part) =>
            ZIO
              .foreach(args.ships)(raw => ZIO.fromEither(ShipName.from(raw)))
              .foldZIO(
                error => ZIO.succeed(Outcome.invalid(error.message)),
                ships => Cli.bump(repo, apiJar, part, ships).map(Outcome.from),
              )
      created <- bumped.tool[NewArgs](
        Names.newProject,
        "Create a project in a new directory. bare writes only the build and sources; branch defaults to main.",
      )(args => fresh(Some(args.name), args.bare, None, args.branch))
      initialized <- created.tool[InitArgs](
        Names.init,
        "Initialize the current repo. bare writes only the build and sources; from can be sbt or zipx.",
      ): args =>
        args.from match
          case None      => fresh(None, args.bare, None, args.branch)
          case Some(raw) =>
            ImportSource.from(raw) match
              case Some(source) => fresh(None, args.bare, Some(source), args.branch)
              case None         => ZIO.succeed(Outcome.invalid("from must be sbt or zipx"))
      deps <- initialized.tool[DepsArgs](
        Names.deps,
        "Check, Update, Audit (report), Pr (security, open), Alert, or Snapshot (submit) dependencies. Update with yes writes every offer; without yes it prints the report and writes nothing. The tool does not prompt.",
      )(args =>
        Cli
          .deps(repo, apiJar, args.action)(using histos.cli.Appearance.plain)
          .provideSomeLayer[HistosMcp.Env](ZLayer.succeed(Stdio.redirected))
          .map(Outcome.from)
      )
      setup <- deps.tool[SetupArgs](
        Names.setupSupplyChain,
        "Preview or write the supply-chain policy; fix applies it, from is zipx or a relative directory, and yes confirms the import.",
      ): args =>
        Grammar
          .setupSource(args.from)
          .foldZIO(
            error => ZIO.succeed(Outcome.invalid(error.message)),
            source =>
              Cli
                .setup(
                  repo,
                  source,
                  if args.fix then PolicyWrite.Write else PolicyWrite.Preview,
                  if args.yes then ZipxConfirm.Delete else ZipxConfirm.Ask,
                )
                .map(Outcome.from),
          )
    yield setup

  private def coverage(repo: Path, apiJar: Path, machine: Machine, args: CoverageArgs): URIO[HistosMcp.Env, Outcome] =
    val parsed: IO[ProjectNameError | CoverageFloorError | CoverageError | SelectionError, Command.Coverage] = for
      projects <- ZIO.foreach(args.projects)(raw => ZIO.fromEither(ProjectName.from(raw)))
      floors   <- ZIO.fromEither(CoverageFloors.parse(args.floors.getOrElse(FloorArgs()).input))
      excludes <- ZIO.fromEither(Excludes.check(args.excludeClass, args.excludeFile))
      scala    <-
        if args.scala.isEmpty then ZIO.succeed(ScalaSelection.All)
        else ZIO.fromEither(ScalaSelection.from(args.scala))
    yield Command.Coverage(projects, floors, excludes, scala)
    parsed.foldZIO(
      error =>
        ZIO.succeed(Outcome.invalid(error match
          case found: ProjectNameError   => found.message
          case found: CoverageFloorError => found.message
          case found: CoverageError      => found.message
          case found: SelectionError     => SelectionText.message(found))),
      asked =>
        for
          at   <- Clock.currentTime(TimeUnit.MILLISECONDS)
          out  <- Ref.make(Chunk.empty[String])
          err  <- Ref.make(Chunk.empty[String])
          done <- Cli.cover(
            repo,
            apiJar,
            machine,
            asked,
            at,
            CoverageLines(
              line => out.update(_ :+ line),
              line => err.update(_ :+ line),
            ),
          )(using LockChoice(None))
          seen <- out.get.zip(err.get)
        yield Outcome(
          done.exit.code,
          (seen._1 :+ done.out).filter(_.nonEmpty).mkString("\n"),
          (seen._2 :+ done.err).filter(_.nonEmpty).mkString("\n"),
        ),
    )
end RepoTools
