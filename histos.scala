import dev.earlyeffect.specular.{Site, SiteCi, Specular}
import histos.*
import histos.plugin.{BuildServices, JobName, NoteKey, NoteText, PluginId, SecretName, Site as _, SitePublish}
import histos.doctor.DoctorPlacement
import histos.supply.{PrAuthor, SupplyChain, UpdatePolicy}
import zio.*

object build extends HistosBuild:
  def graph =
    val scala3        = scala"3.10.1"
    val nativeNightly = NativeVersion("0.5.13-20261122-fa4437d-SNAPSHOT")
    val zio           = dep"dev.zio::zio:2.1.27"
    val zioTest       = zio.module("zio-test")
    val zioTestSbt    = zio.module("zio-test-sbt")
    val suite         = module("suite", Jvm, Native)(scala3)
      .clang(ClangMajor(21))
      .nativeVersion(nativeNightly)
      .testDependencies(zioTest, zioTestSbt)
    val zioStreams = zio.module("zio-streams")
    val zioJson    = dep"dev.zio::zio-json:1.1.3"
    val api        = module("api", Jvm, Native)(scala3)
      .clang(ClangMajor(21))
      .nativeVersion(nativeNightly)
      .libraryDependencies(zio)
      .testDependencies(zioTest, zioTestSbt)
      .testDependsOn(suite)
    val pluginTestkit = module("plugin-testkit", Jvm)(scala3)
      .dependsOn(api)
      .libraryDependencies(zio)
      .testDependencies(zioTest, zioTestSbt)
      .testDependsOn(suite)
    val wire = module("wire", Jvm, Native)(scala3)
      .clang(ClangMajor(21))
      .nativeVersion(nativeNightly)
      .dependsOn(api)
      .libraryDependencies(zio, zioJson)
      .testDependencies(zioTest, zioTestSbt)
      .testDependsOn(suite)
    val heddle    = dep"rocks.earlyeffect::heddle:0.15.2"
    val heddleMcp = heddle.module("heddle-mcp")
    val central   = module("central", Jvm)(scala3)
      .dependsOn(api, wire)
      .libraryDependencies(zio, heddle)
      .testDependencies(zioTest, zioTestSbt, dep"rocks.earlyeffect::slayer:0.3.0")
      .testDependsOn(suite)
    val scalaCompiler   = dep"org.scala-lang::scala3-compiler:3.10.1"
    val scaladoc        = scalaCompiler.module("scaladoc")
    val asm             = dep"org.ow2.asm:asm:9.11.1"
    val asmTree         = asm.module("asm-tree")
    val grpc            = dep"io.grpc:grpc-api:1.86.0"
    val grpcNetty       = grpc.module("grpc-netty-shaded")
    val grpcStub        = grpc.module("grpc-stub")
    val jacksonCore     = dep"com.fasterxml.jackson.core:jackson-core:2.23.0"
    val jacksonDatabind = jacksonCore.module("jackson-databind")
    val jackson3        = dep"tools.jackson.core:jackson-core:3.3.0"
    val jackson3Bind    = jackson3.module("jackson-databind")
    val splice          = module("splice", Jvm)(scala3)
      .dependsOn(wire)
      .libraryDependencies(
        zio,
        dep"io.get-coursier::coursier-cache:2.1.27",
        dep"org.apache.commons:commons-compress:1.28.0",
        dep"com.google.javascript:closure-compiler:v20260726",
        dep"org.scala-js::scalajs-ir:1.23.0",
        dep"org.scala-js::scalajs-linker-interface:1.23.0",
      )
      .testDependencies(
        zioTest,
        zioTestSbt,
        dep"org.graalvm.polyglot:polyglot:25.6.5.1",
        dep"org.graalvm.js:js-language:25.6.5.1",
        dep"org.graalvm.truffle:truffle-runtime:25.6.5.1",
      )
      .testDependsOn(suite)
    val engine = module("engine", Jvm)(scala3)
      .dependsOn(central, api, wire, splice)
      .libraryDependencies(
        zio,
        zioJson,
        zioStreams,
        scalaCompiler,
        scaladoc,
        dep"org.scala-js::scalajs-linker:1.23.0",
        dep"org.scala-js::scalajs-sbt-test-adapter:1.23.0",
        dep"org.scala-js::scalajs-env-nodejs:1.7.0",
        dep"rocks.earlyeffect::chekhov-jsenv:0.1.3",
        dep"org.scala-sbt::zinc:2.1.1",
        dep"org.scala-sbt::sbinary:0.6.0",
        dep"org.scala-lang.modules::scala-parser-combinators:2.5.0",
        dep"io.get-coursier::coursier:2.1.27",
        asm,
        asmTree,
        dep"org.bouncycastle:bcpg-jdk18on:1.87",
        dep"org.scalameta:scalafmt-interfaces:3.11.5",
        grpc,
        grpcNetty,
        dep"com.fasterxml.jackson.core:jackson-annotations:2.23",
        jacksonCore,
        jacksonDatabind,
        dep"com.fasterxml.jackson.datatype:jackson-datatype-jsr310:2.23.0",
        jackson3,
        jackson3Bind,
        dep"tools.jackson.dataformat:jackson-dataformat-yaml:3.3.0",
        dep"org.jsoup:jsoup:1.24.1",
        dep"com.google.guava:guava:33.8.0-jre",
        dep"com.typesafe::mima-core:1.2.1",
      )
      .testDependencies(
        zioTest,
        zioTestSbt,
        dep"rocks.earlyeffect::slayer:0.3.0",
        grpcStub,
      )
      .testDependsOn(suite)
    val client = module("client", Native)(scala3)
      .clang(ClangMajor(21))
      .nativeVersion(nativeNightly)
      .dependsOn(wire)
      .libraryDependencies(zio, zioJson)
      .main(MainClass("histos.client.Main"))
    val ship   = Ship("histos")
    val histos = ship
      .parent(Jvm)(scala3)
      .in(path"app")
      .scalac(ScalacFlag.MaxInlines)
      .assembly(MainClass("histos.cli.Main"))
      .asset(asset"dist/histos.jar")
      .dependsOn(engine, central, api, wire)
      .libraryDependencies(
        zio,
        heddleMcp,
        dep"dev.zio::zio-cli:0.8.3",
        dep"dev.zio::zio-process:0.8.2",
      )
      .testDependencies(
        zioTest,
        zioTestSbt,
        dep"rocks.earlyeffect::slayer:0.3.0",
        asm,
        asmTree,
      )
      .testDependsOn(suite)
    val library =
      ship
        .next(0, 13, 0)(histos, api, wire, splice, central, engine)
        .toolchain(launcher = histos, client = client)
    val bench = module("bench", Jvm)(scala3)
      .dependsOn(engine, api, wire)
      .libraryDependencies(zio, zioJson)
      .testDependencies(zioTest, zioTestSbt)
      .testDependsOn(suite)
      .main(MainClass("histos.bench.ClockMain"))
    val docs = module("docs", Jvm, Js)(scala3)
      .dependsOn(Jvm)(api, histos)
      .note(PluginId("dev.earlyeffect.specular"), NoteKey("library"), shipNote(library.number.render))
      .main(MainClass("histos.docs.ClientMain"))
      .libraryDependencies(
        dep"rocks.earlyeffect::specular-core:0.22.0-SNAPSHOT",
        dep"rocks.earlyeffect::specular-site:0.22.0-SNAPSHOT".on(Jvm),
        dep"rocks.earlyeffect::early-effect-docs-theme:0.22.0-SNAPSHOT".on(Jvm),
        dep"rocks.earlyeffect::mermoid-ascent:0.2.0".on(Jvm),
        dep"org.scala-lang::scala3-tasty-inspector:3.10.1".on(Jvm),
        zio,
      )
      .testDependencies(
        dep"rocks.earlyeffect::specular-zio-test:0.22.0-SNAPSHOT".on(Jvm),
        zioTest.on(Jvm),
        zioTestSbt.on(Jvm),
      )
      .testDependsOn(Jvm)(suite)
    Projects
      .organization(organization"rocks.earlyeffect")
      .license(License(license"Apache-2.0", MetadataUri("https://www.apache.org/licenses/LICENSE-2.0.txt")))
      .developer(Developer(developer"russwyte", pom"Russ White"))
      .scm(
        Scm(
          MetadataUri("https://github.com/early-effect/histos"),
          connection"scm:git@github.com:early-effect/histos.git",
        )
      )
      .description(pom"Histos is a Scala build tool.")
      .url(MetadataUri("https://github.com/early-effect/histos"))
      .runnerTools(
        RunnerTools(
          Some(NodeFloor(25)),
          Some(ToolRevision("21.1.8")),
          Some(ToolRevision("1.62.1")),
        )
      )
      .supplyChain(
        SupplyChain(
          updates =
            UpdatePolicy(author = PrAuthor.App(SecretName("HISTOS_APP_ID"), SecretName("HISTOS_APP_PRIVATE_KEY"))),
          placement = DoctorPlacement.WorkflowJobOnly,
        )
      )
      .coverageExcludes(CoverageExcludes(classlikes = List(".*Macro.*")))
      .scalafmt
      .docCheck
      .verify(VerifyTask.InProcess(JobName("test"), VerifyRun.Tests(TestSelection())))
      .projectTasksIn(TaskProjection.Together)
      .resolvers(
        Resolver.Maven(RepositoryUrl("https://central.sonatype.com/repository/maven-snapshots/")),
        Resolver.Central,
      )(
        ships(library),
        api,
        wire,
        splice,
        client,
        central,
        engine,
        histos,
        pluginTestkit,
        suite,
        bench,
        docs,
      )

  override def services =
    BuildServices.default
      .add[Specular](ZLayer.succeed(site) >>> Specular.layer)
      .tasks[Specular](ZLayer.succeed(site) >>> Specular.layer)

  private val site =
    Site
      .forProject("docs", "histos.docs.BuildSite")
      .docsUrl("https://early-effect.github.io/histos/")
      .name("histos")
      .organization("rocks.earlyeffect")
      .libraryShip
      .title("Histos")
      .description("A Scala build tool. The build is a program. The work is an effect.")
      .homepage("https://github.com/early-effect/histos")
      .linkClient
      .preview
      .ci(SiteCi.Publish(SitePublish.Automatic))

  /** A ship revision is one line. `not-a-ship` is the branch a revision cannot take. */
  private def shipNote(revision: String): NoteText =
    NoteText.from(revision) match
      case Right(text) => text
      case Left(_)     => NoteText("not-a-ship")
end build
