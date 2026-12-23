package histos

import histos.plugin.*
import histos.suite.HistosSpec

import zio.ZIO
import zio.test.*

object PluginGraphScopeSpec extends HistosSpec:
  private val project = ProjectName("consumer")
  private val version = ScalaVersion("3.10.1")
  private val plugin  = PluginId("fixture.generator")
  private val task    = TaskName("generate")
  private val output  = OutputName("sources")

  def spec =
    val graphScope = suite("plugin graph scope")(
      test("a JVM test-source emitter can wait for either JVM main or JS tests") {
        val jvmMain = TaskDep.CompileScoped(project, Some(version), Some(Jvm), SourceSet.Main)
        val jsTest  = TaskDep.CompileScoped(project, Some(version), Some(Js), SourceSet.Test)

        for
          main <- ZIO.fromEither(graph(jvmMain))
          js   <- ZIO.fromEither(graph(jsTest))
        yield assertTrue(
          main.plugins.flatMap(_.contribution.tasks) == List(declaration(jvmMain)),
          js.plugins.flatMap(_.contribution.tasks) == List(declaration(jsTest)),
        )
      },
      test("a JVM test-source emitter waiting for the same JVM test stage forms a cycle") {
        val dependency          = TaskDep.CompileScoped(project, Some(version), Some(Jvm), SourceSet.Test)
        val compile: BuildNode  = BuildNode.Compile(CompilationStage(Cell(project, version, Jvm), SourceSet.Test))
        val generate: BuildNode = BuildNode.Task(PluginTaskId(plugin, task))
        val path                = graph(dependency) match
          case Left(BuildError.Contract(ContractFault.Cycle(found))) => Some(found)
          case _                                                     => None

        assertTrue(
          path.exists(nodes => nodes.headOption == nodes.lastOption),
          path.map(_.length).contains(3),
          path.map(_.toSet).contains(Set(compile, generate)),
        )
      },
    )
    graphScope @@ TestAspect.tag("unit")
  end spec

  private def declaration(waitFor: TaskDep): DeclaredTask =
    DeclaredTask(
      task,
      Seal.Hermetic,
      Set.empty,
      Nil,
      List(DeclaredOutput.Directory(output, RepoPath("generated/test"))),
      List(
        TaskDep.EmitScoped(project, SourceSet.Test, PlatformSelection.only(Jvm), EmittedContent.SourceTree, output),
        waitFor,
      ),
    )

  private def graph(waitFor: TaskDep): Either[BuildError, ProjectGraph] =
    val generator = new HistosPlugin:
      def id: PluginId             = plugin
      def contribute: Contribution = Contribution(List(declaration(waitFor)), Nil, Nil)
      def run(request: RunRequest) = ZIO.succeed(PluginOutput(request.id.render, Nil))

    Projects(use(generator), module("consumer", Jvm, Js)(version))
  end graph
end PluginGraphScopeSpec
