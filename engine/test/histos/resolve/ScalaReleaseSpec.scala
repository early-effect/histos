package histos.resolve

import histos.jdk.Sha256
import histos.plugin.{
  Contribution,
  HistosPlugin,
  PluginId,
  PluginOutput,
  PluginRunError,
  RegisteredPlugin,
  RunRequest,
  ScalaReleaseDep,
}
import histos.suite.HistosSpec
import histos.workspace.Workspace
import histos.{ArtifactBase, Dep, Organization, Platform, ProjectGraph, ProjectName, Resolution, ScalaVersion}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipOutputStream}

import scala.util.Using

import zio.{Ref, Scope, UIO, ZIO, ZLayer}
import zio.test.*

object ScalaReleaseSpec extends HistosSpec:
  private val inspector = ScalaReleaseDep(Organization("org.scala-lang"), ArtifactBase("scala3-tasty-inspector"))
  private val compiler  = ScalaReleaseDep(Organization("org.scala-lang"), ArtifactBase("scala3-compiler"))
  private val carrier   = Dep("dev.earlyeffect.histos.test:carrier_3:1.0.0")
  private val version   = ScalaVersion("3.10.1")
  private val move      = "scala3-tasty-inspector_3 3.9.0 -> 3.10.1"
  private val digest    = Sha256("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
  private val fresh     = Sha256("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")

  def spec = suite("scala release")(
    test("a locked inspector at another Scala version is stale") {
      val cell = ResolveCell(
        ProjectName("carrier"),
        Nil,
        version,
        Platform.Jvm,
        Repositories.central,
        scalaRelease = List(inspector),
      )
      val old = LockedArtifact(
        "org.scala-lang",
        "scala3-tasty-inspector_3",
        "3.9.0",
        digest,
        Repository.Central,
      )
      assertTrue(
        ScalaRelease.stale(List(old), cell),
        ScalaRelease.moves(List(old), cell) == List(move),
        !ScalaRelease.stale(List(old.copy(revision = version.value)), cell),
        !ScalaRelease.stale(Nil, cell),
      )
    },
    test("a declaration is forced on the jvm and dropped on other platforms") {
      val one   = plugin(PluginId("dev.earlyeffect.scala-release"), List(inspector))
      val two   = plugin(PluginId("dev.earlyeffect.scala-release-b"), List(inspector, compiler))
      val graph = ProjectGraph
        .trusted(Nil)
        .withPlugins(
          List(
            RegisteredPlugin(one.id, one.contribute)(one),
            RegisteredPlugin(two.id, two.contribute)(two),
          )
        )
      val jvm = ResolveCell(
        ProjectName("carrier"),
        Nil,
        version,
        Platform.Jvm,
        Repositories.central,
        scalaRelease = List(inspector),
      )
      val js = jvm.copy(platform = Platform.Js, scalaRelease = List(inspector))
      assertTrue(
        ScalaRelease.of(graph) == List(inspector, compiler),
        ScalaRelease.attach(jvm, List(compiler)).scalaRelease == List(inspector, compiler),
        ScalaRelease.attach(js, List(compiler)).scalaRelease.isEmpty,
        ScalaRelease.forPlatform(List(inspector), Platform.Js).isEmpty,
        ScalaRelease.forPlatform(List(inspector), Platform.Jvm) == List(inspector),
      )
    },
    test("a remembered inspector at another Scala version is solved again") {
      ZIO.scoped:
        for
          repo     <- temp("histos-scala-release-solve")
          jar      <- touch(repo.resolve("inspector.jar"))
          resolves <- Ref.make(0)
          fetches  <- Ref.make(0)
          scripted = Scripted(jar, resolves, fetches)
          _       <- Resolve.write(ResolutionService.file(repo, Resolution.Solve), held)
          service <- ResolutionService
            .open(repo, graph(Resolution.Solve))
            .provide(ZLayer.succeed[Resolve](scripted))
          first  <- service.module(asked)
          second <- service.module(asked)
          solved <- resolves.get
          loaded <- fetches.get
        yield assertTrue(
          revision(first).contains(version.value),
          revision(second).contains(version.value),
          solved == 1,
          loaded == 0,
        )
    },
    test("a reload picks up a scala release declaration") {
      ZIO.scoped:
        for
          repo     <- temp("histos-scala-release-reload")
          jar      <- touch(repo.resolve("inspector.jar"))
          resolves <- Ref.make(0)
          fetches  <- Ref.make(0)
          scripted = Scripted(jar, resolves, fetches)
          _       <- Resolve.write(ResolutionService.file(repo, Resolution.Solve), held)
          service <- ResolutionService
            .open(repo, ProjectGraph.trusted(Nil))
            .provide(ZLayer.succeed[Resolve](scripted))
          before <- service.module(asked)
          _      <- service.adopt(graph(Resolution.Solve))
          after  <- service.module(asked)
          solved <- resolves.get
          loaded <- fetches.get
        yield assertTrue(
          revision(before).contains("3.9.0"),
          revision(after).contains(version.value),
          solved == 1,
          loaded == 1,
        )
    },
    test("a locked inspector at another Scala version is drift") {
      val drift = ResolveError.LockDrift(
        ProjectName("carrier"),
        version,
        Platform.Jvm,
        ClasspathScope.Compile,
        List(move),
      )
      ZIO.scoped:
        for
          repo     <- temp("histos-scala-release-lock")
          jar      <- touch(repo.resolve("inspector.jar"))
          resolves <- Ref.make(0)
          fetches  <- Ref.make(0)
          scripted = Scripted(jar, resolves, fetches)
          _       <- Resolve.write(ResolutionService.file(repo, Resolution.Lock), held)
          service <- ResolutionService
            .open(repo, graph(Resolution.Lock))
            .provide(ZLayer.succeed[Resolve](scripted))
          result <- service.module(asked).either
          solved <- resolves.get
          loaded <- fetches.get
        yield assertTrue(result == Left(drift), solved == 0, loaded == 0)
    },
    test("a module rewrites a transitive inspector to its Scala version") {
      ZIO.scoped:
        for
          repo  <- temp("histos-scala-release-repo")
          maven <- temp("histos-scala-release-maven")
          cache <- temp("histos-scala-release-cache")
          _     <- publish(maven, "org.scala-lang", "scala3-tasty-inspector_3", "3.9.0", None)
          _     <- publish(maven, "org.scala-lang", "scala3-tasty-inspector_3", version.value, None)
          _     <- publish(
            maven,
            "dev.earlyeffect.histos.test",
            "carrier_3",
            "1.0.0",
            Some(("org.scala-lang", "scala3-tasty-inspector_3", "3.9.0")),
          )
          service <- ResolutionService
            .open(repo, graph(Resolution.Solve))
            .provide(Resolve.retained(cache))
          classpath <- service.module(coursierCell(maven, carrier))
        yield assertTrue(revision(classpath).contains(version.value))
    },
    test("a module that never requests the inspector does not gain it") {
      ZIO.scoped:
        for
          repo    <- temp("histos-scala-release-plain-repo")
          maven   <- temp("histos-scala-release-plain-maven")
          cache   <- temp("histos-scala-release-plain-cache")
          _       <- publish(maven, "org.scala-lang", "scala3-tasty-inspector_3", version.value, None)
          _       <- publish(maven, "dev.earlyeffect.histos.test", "plain_3", "1.0.0", None)
          service <- ResolutionService
            .open(repo, graph(Resolution.Solve))
            .provide(Resolve.retained(cache))
          classpath <- service.module(coursierCell(maven, Dep("dev.earlyeffect.histos.test:plain_3:1.0.0")))
        yield assertTrue(revision(classpath).isEmpty)
    },
  )

  private def revision(classpath: Classpath): Option[String] =
    classpath.artifacts.collectFirst:
      case artifact if artifact.organization == "org.scala-lang" && artifact.name == "scala3-tasty-inspector_3" =>
        artifact.revision

  private def asked: ResolveCell =
    ResolveCell(ProjectName("carrier"), List(carrier), version, Platform.Jvm, Repositories.central)

  private def coursierCell(maven: Path, dependency: Dep): ResolveCell =
    ResolveCell(
      ProjectName("carrier"),
      List(dependency),
      version,
      Platform.Jvm,
      Repositories(Repository.Maven(RepoUrl.file(maven)), Nil),
    )

  private def held: DependencyLock =
    DependencyLock(
      List(
        LockedCell(
          ProjectName("carrier"),
          version,
          Platform.Jvm,
          List(
            LockedDirect(
              carrier.organization,
              carrier.name,
              carrier.revision.value,
              carrier.kind,
              carrier.exclusions,
              carrier.sbtSeries,
            )
          ),
          List(
            LockedArtifact(
              "org.scala-lang",
              "scala3-tasty-inspector_3",
              "3.9.0",
              digest,
              Repository.Central,
            )
          ),
          Nil,
        )
      )
    )

  private def graph(resolution: Resolution): ProjectGraph =
    val declared = plugin(PluginId("dev.earlyeffect.scala-release"), List(inspector))
    ProjectGraph
      .trusted(Nil)
      .withPlugins(List(RegisteredPlugin(declared.id, declared.contribute)(declared)))
      .withBootstrap(resolution, Nil)

  private def plugin(pluginId: PluginId, release: List[ScalaReleaseDep]): HistosPlugin =
    new HistosPlugin:
      val id                       = pluginId
      def contribute: Contribution =
        Contribution(Nil, Nil, Nil, scalaRelease = release)
      def run(request: RunRequest): ZIO[Scope & histos.plugin.PluginScopes, PluginRunError, PluginOutput] =
        ZIO.succeed(PluginOutput("", Nil))

  private def temp(prefix: String): ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory(prefix)).orDie): path =>
      ZIO.attemptBlocking(Workspace.deleteSync(path)).orDie

  private def touch(path: Path): UIO[Path] =
    ZIO.attemptBlocking {
      Files.write(path, Array[Byte](1))
      path
    }.orDie

  private def publish(
      root: Path,
      organization: String,
      artifact: String,
      revision: String,
      dependency: Option[(String, String, String)],
  ): UIO[Unit] =
    ZIO.attemptBlocking {
      val dir = root.resolve(s"${organization.replace('.', '/')}/$artifact/$revision")
      Files.createDirectories(dir)
      Files.writeString(dir.resolve(s"$artifact-$revision.pom"), pom(organization, artifact, revision, dependency))
      writeJar(dir.resolve(s"$artifact-$revision.jar"))
    }.orDie

  private def writeJar(path: Path): Unit =
    Using.resource(new ZipOutputStream(Files.newOutputStream(path))): out =>
      out.putNextEntry(new ZipEntry("META-INF/MANIFEST.MF"))
      out.write("Manifest-Version: 1.0\n".getBytes(StandardCharsets.UTF_8))
      out.closeEntry()

  private def pom(
      organization: String,
      artifact: String,
      revision: String,
      dependency: Option[(String, String, String)],
  ): String =
    val deps = dependency match
      case None                   => ""
      case Some((org, name, rev)) =>
        s"""  <dependencies>
           |    <dependency>
           |      <groupId>$org</groupId>
           |      <artifactId>$name</artifactId>
           |      <version>$rev</version>
           |    </dependency>
           |  </dependencies>
           |""".stripMargin
    s"""<?xml version="1.0" encoding="UTF-8"?>
       |<project>
       |  <modelVersion>4.0.0</modelVersion>
       |  <groupId>$organization</groupId>
       |  <artifactId>$artifact</artifactId>
       |  <version>$revision</version>
       |$deps</project>
       |""".stripMargin

  private final class Scripted(jar: Path, resolves: Ref[Int], fetches: Ref[Int]) extends Resolve:
    def resolveTool(request: ToolRequest): ZIO[Any, ResolveError, Classpath] =
      ZIO.dieMessage("resolveTool")

    def resolve(cell: ResolveCell): ZIO[Any, ResolveError, Classpath] =
      val selected = if carries(cell) then version.value else "3.9.0"
      val sha      = if selected == version.value then fresh else digest
      resolves.update(_ + 1).as(Classpath(List(resolved(jar, selected, sha)), Nil))

    def fetch(artifact: LockedArtifact): ZIO[Any, ResolveError, ResolvedArtifact] =
      fetches
        .update(_ + 1)
        .as(
          ResolvedArtifact(
            artifact.organization,
            artifact.name,
            artifact.revision,
            jar,
            artifact.sha256,
            artifact.repository,
            artifact.classifier,
          )
        )

    def resolvePlugin(dependency: Dep, repositories: Repositories): ZIO[Any, ResolveError, Classpath] =
      ZIO.dieMessage("resolvePlugin")

    def sources(
        organization: String,
        name: String,
        revision: String,
        repository: Repository,
    ): ZIO[Any, ResolveError, ResolvedArtifact] =
      ZIO.dieMessage("sources")

    private def carries(cell: ResolveCell): Boolean =
      cell.scalaRelease.exists: dep =>
        dep.organization == inspector.organization && dep.artifact == inspector.artifact

    private def resolved(path: Path, revision: String, sha: Sha256): ResolvedArtifact =
      ResolvedArtifact("org.scala-lang", "scala3-tasty-inspector_3", revision, path, sha, Repository.Central)
  end Scripted
end ScalaReleaseSpec
