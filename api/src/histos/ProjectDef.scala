package histos

import _root_.scala.annotation.{implicitNotFound, publicInBinary}

import histos.plugin.{ModuleNote, Need, NoteKey, NoteText, PluginId, RepoPath, SourceSet}

/** One or more platforms. The builder requires the first, so empty is not representable.
  */
final case class Platforms(first: Platform, rest: List[Platform]):
  def all: List[Platform] = first :: rest

/** One or more full Scala versions. The builder requires the first. */
final case class ScalaVersions(first: ScalaVersion, rest: List[ScalaVersion]):
  def all: List[ScalaVersion] = first :: rest

/** A project as written, before [[Projects]] checks names, duplicates, and cycles.
  */
sealed trait ProjectDef:
  def name: String
  def position: SourcePos

/** One upstream, before [[Projects]] checks it. No platforms means every platform of the depender.
  */
final case class ProjectEdge(
    project: ProjectDef,
    platforms: Option[List[Platform]],
    scope: SourceSet = SourceSet.Main,
)

/** A module as written. `P` is the platforms `module(...)` named, as a union of the case singleton types.
  *
  * A Js setting compiles only when [[Platform.Js]] is in `P`, and a Native setting only when [[Platform.Native]] is in
  * `P`. The refusal names the platform. There is no `copy`: a caller cannot put a Js field on a JVM module by copying.
  */
sealed trait ModuleDef[P] extends ProjectDef:
  def jsVersion(version: JsVersion)(using
      @implicitNotFound("jsVersion is a Js setting, and this module does not build Js") js: Platform.Js.type <:< P
  ): ModuleDef[P] =
    rewriteJsVersion(version)

  def jsOptimize(mode: JsOptimize)(using
      @implicitNotFound("jsOptimize is a Js setting, and this module does not build Js") js: Platform.Js.type <:< P
  ): ModuleDef[P] = rewriteJsOptimize(mode)

  /** Node, jsdom, or Firefox. */
  def jsEnv(env: JsEnv)(using
      @implicitNotFound("jsEnv is a Js setting, and this module does not build Js") js: Platform.Js.type <:< P
  ): ModuleDef[P] =
    rewriteJsEnv(env)

  /** `NoModule` is the linker default. Ascent's ES modules name [[JsModuleKind.ESModule]]. */
  def jsModule(kind: JsModuleKind)(using
      @implicitNotFound("jsModule is a Js setting, and this module does not build Js") js: Platform.Js.type <:< P
  ): ModuleDef[P] =
    rewriteJsModule(kind)

  /** The clang major this Native module must find on `PATH`. */
  def clang(major: ClangMajor)(using
      @implicitNotFound(
        "clang is a Native setting, and this module does not build Native"
      ) native: Platform.Native.type <:< P
  ): ModuleDef[P] =
    rewriteClang(major)

  /** The Scala Native toolchain this module links with. Unset means the engine default. */
  def nativeVersion(version: NativeVersion)(using
      @implicitNotFound(
        "nativeVersion is a Native setting, and this module does not build Native"
      ) native: Platform.Native.type <:< P
  ): ModuleDef[P] =
    rewriteNativeVersion(version)

  /** The stack every thread of this module's binary gets under `histos run` and `histos test`. Unset is
    * [[ThreadStack.default]].
    */
  def threadStack(stack: ThreadStack)(using
      @implicitNotFound(
        "threadStack is a Native setting, and this module does not build Native"
      ) native: Platform.Native.type <:< P
  ): ModuleDef[P] =
    rewriteThreadStack(stack)

  /** System libraries this Native module links. A second call replaces the set. */
  def link(library: NativeLibrary, rest: NativeLibrary*)(using
      @implicitNotFound(
        "link is a Native setting, and this module does not build Native"
      ) native: Platform.Native.type <:< P
  ): ModuleDef[P] =
    rewriteLink(library +: rest)

  /** This module's native test binary also runs the named modules' native tests. Every named module has to build
    * Native. A second call replaces the list.
    */
  def testAggregate(module: ModuleDef[?], rest: ModuleDef[?]*)(using
      @implicitNotFound(
        "testAggregate is a Native setting, and this module does not build Native"
      ) native: Platform.Native.type <:< P
  ): ModuleDef[P] =
    rewriteTestAggregate(module +: rest.toList)

  /** Replaces the ship or organization description for this module's POM. */
  def description(text: PomText): ModuleDef[P]

  /** Compile classpath. These are the dependencies the published pom lists. */
  def libraryDependencies(deps: Dep*): ModuleDef[P]

  /** Test classpath only. Compile does not see them, and publish does not write them. */
  def testDependencies(deps: Dep*): ModuleDef[P]

  def dependsOn(projects: ProjectDef*): ModuleDef[P]

  /** These upstreams are on the classpath only for the named platforms. */
  def dependsOn(platform: Platform, rest: Platform*)(projects: ProjectDef*): ModuleDef[P]

  /** Upstream test classes and resources are visible only to this module's tests. No upstream suites run. */
  def testDependsOn(module: ModuleDef[?], rest: ModuleDef[?]*): ModuleDef[P]

  def testDependsOn(platform: Platform, rest: Platform*)(modules: ModuleDef[?]*): ModuleDef[P]

  /** Exact scoped source or resource directories. A repeated root is one. */
  def roots(root: ScopedRoot, rest: ScopedRoot*): ModuleDef[P]

  /** Default for an omitted run selection. Projects validates it against the supported platforms. */
  def runPlatform(platform: Platform): ModuleDef[P]

  /** VM options are not program arguments. A second call replaces them. */
  def jvmOptions(options: JvmOptions)(using
      @implicitNotFound("jvmOptions is a Jvm setting, and this module does not build Jvm") jvm: Platform.Jvm.type <:< P
  ): ModuleDef[P] = rewriteJvmOptions(options)

  /** Opt out of the test provider and run this main. */
  def test(main: TestMain): ModuleDef[P]

  /** Where a passing `test` is recorded. A second call replaces the store. */
  def testStore(store: TestStore): ModuleDef[P]

  /** A need that keeps this module's work on this machine. A repeated need is one. */
  def needs(need: Need, rest: Need*): ModuleDef[P]

  /** Run this framework in the child. `TestProvider.Zio` is the one `histos test` uses when this is unset. */
  def testProvider(provider: TestProvider): ModuleDef[P]

  /** Sources live in `<directory>/src` instead of `<name>/src`. */
  def in(directory: ProjectPath): ModuleDef[P]

  /** More source directories, each with the same `scala` / `jvm` / `js` / `native` layout as the module directory. The
    * module directory stays the first root. A repeated path is one path.
    */
  def sources(root: ProjectPath, rest: ProjectPath*): ModuleDef[P]

  /** `Suite` is the everyday `histos test`. `Verify` runs only when the module is named, which is how a browser suite
    * stays out of that command. A second call replaces the lane.
    */
  def lane(lane: TestLane): ModuleDef[P]

  /** The class `histos run` starts. A module that does not name one is not linked. */
  def main(main: MainClass): ModuleDef[P]

  /** Apply a function of this same module. A plugin publishes `ModuleDef[P] => ModuleDef[P]`, so it cannot add a
    * platform.
    */
  def pipe(f: ModuleDef[P] => ModuleDef[P]): ModuleDef[P] =
    f(this)

  /** Replaces the base the owning ship would publish. No Scala or platform suffix. A second call replaces it. */
  def artifact(name: ArtifactBase): ModuleDef[P]

  /** Publish the library jar. A second publication on this module is refused at load. */
  def library: ModuleDef[P]

  /** Publish an sbt plugin. `series` is the binary series: `sbt"2"` stages `name_sbt2_3` on Scala 3. */
  def sbtPlugin(series: SbtSeries): ModuleDef[P]

  /** Publish the launcher coordinate. No Scala suffix. The pom lists the classpath, and the installing machine builds
    * the fat jar. A second publication is refused at load.
    */
  def assembly(main: MainClass): ModuleDef[P]

  /** Publish the thin jar. The pom lists the classpath. A second publication is refused at load. */
  def application: ModuleDef[P]

  /** A file this assembly already produced. It is not a Maven artifact. A second file, or a file on a module that is
    * not an assembly, is refused at load.
    */
  def asset(file: RepoPath): ModuleDef[P]

  /** Files written into the main class directory. A generated name replaces an unmanaged resource of that name. A
    * repeated name is refused at load. This is not the assembly file `publish assets` uploads.
    */
  def resources(asset: GeneratedAsset, rest: GeneratedAsset*): ModuleDef[P]

  /** Replace this module's scalac flags. A second call replaces the list. It does not append. */
  def scalac(flag: ScalacFlag, rest: ScalacFlag*): ModuleDef[P]

  /** Leave plugin-owned text on this module. A repeated plugin and key is refused later. */
  def note(plugin: PluginId, key: NoteKey, value: NoteText): ModuleDef[P]

  /** Publish this module as a plugin library with a rebuild recipe. */
  def pluginLibrary: ModuleDef[P] = pluginLibrary(PluginPublication.Rebuildable)

  /** Publish this module as a plugin library. Binary-only keeps binding metadata and no recipe. */
  def pluginLibrary(mode: PluginPublication): ModuleDef[P]

  /** Compiler plugins this module loads. The compile key includes each plugin jar. */
  def compilerPlugin(plugin: Dep, rest: Dep*): ModuleDef[P]

  /** SemanticDB for this module. Omission is on. */
  def semanticdb: ModuleDef[P] = semanticdb(SemanticDbMode.On)

  def semanticdb(mode: SemanticDbMode): ModuleDef[P]

  private[histos] def rewriteJsOptimize(mode: JsOptimize): ModuleDef[P]
  private[histos] def rewriteJvmOptions(options: JvmOptions): ModuleDef[P]
  private[histos] def rewriteJsVersion(version: JsVersion): ModuleDef[P]
  private[histos] def rewriteJsEnv(env: JsEnv): ModuleDef[P]
  private[histos] def rewriteJsModule(kind: JsModuleKind): ModuleDef[P]
  private[histos] def rewriteNativeVersion(version: NativeVersion): ModuleDef[P]
  private[histos] def rewriteClang(major: ClangMajor): ModuleDef[P]
  private[histos] def rewriteThreadStack(stack: ThreadStack): ModuleDef[P]
  private[histos] def rewriteLink(libraries: Seq[NativeLibrary]): ModuleDef[P]
  private[histos] def rewriteTestAggregate(modules: List[ModuleDef[?]]): ModuleDef[P]
end ModuleDef

object ModuleDef:
  /** Spliced by `module`. Source code outside this package cannot call it. */
  @publicInBinary private[histos] def make[P](
      name: String,
      platforms: Platforms,
      versions: ScalaVersions,
      position: SourcePos,
  ): ModuleDef[P] =
    new ModuleBody[P](
      name,
      platforms,
      versions,
      Nil,
      Nil,
      Nil,
      ClangPin.Unused,
      None,
      position,
      None,
      None,
      None,
      None,
      JsEnv.Node,
      JsModuleKind.NoModule,
      None,
      Nil,
      ScalacFlags.empty,
      None,
      Nil,
      Nil,
      Nil,
      TestStore.Off,
      Set.empty,
      ThreadStack.default,
      None,
      Nil,
      Set.empty,
      Nil,
      TestLane.Suite,
    )

/** The stored module. Graph reads these fields. Callers see [[ModuleDef]]. */
private[histos] final class ModuleBody[P](
    override val name: String,
    val platforms: Platforms,
    val versions: ScalaVersions,
    val dependencies: List[Dep],
    val testDependencies: List[Dep],
    val dependsOn: List[ProjectEdge],
    val clang: ClangPin,
    val test: Option[TestMain],
    override val position: SourcePos,
    val provider: Option[TestProvider],
    val nativeVersion: Option[NativeVersion],
    val jsVersion: Option[JsVersion],
    val directory: Option[ProjectPath],
    val jsEnv: JsEnv,
    val jsModule: JsModuleKind,
    val mainClass: Option[MainClass],
    val notes: List[ModuleNote],
    val flags: ScalacFlags,
    val published: Option[ArtifactBase],
    val publications: List[Publication],
    val assets: List[RepoPath],
    val resources: List[GeneratedAsset],
    val testStore: TestStore,
    val needs: Set[Need],
    val threadStack: ThreadStack,
    val pluginPublication: Option[PluginPublication],
    val sources: List[ProjectPath],
    val libraries: Set[NativeLibrary],
    val testAggregates: List[ModuleDef[?]],
    val lane: TestLane,
    val roots: List[ScopedRoot] = Nil,
    val runPlatform: Option[Platform] = None,
    val jsOptimize: Option[JsOptimize] = None,
    val jvmOptions: JvmOptions = JvmOptions.empty,
    val described: Option[PomText] = None,
    val compilerPlugins: List[Dep] = Nil,
    val semanticdbMode: SemanticDbMode = SemanticDbMode.On,
) extends ModuleDef[P]:
  override def description(text: PomText): ModuleDef[P] =
    revise(described = Some(text))

  override def libraryDependencies(deps: Dep*): ModuleDef[P] =
    revise(dependencies = dependencies ++ deps.toList)

  override def testDependencies(deps: Dep*): ModuleDef[P] =
    revise(testDependencies = testDependencies ++ deps.toList)

  override def dependsOn(projects: ProjectDef*): ModuleDef[P] =
    add(projects.toList.map(project => ProjectEdge(project, None)))

  override def dependsOn(platform: Platform, rest: Platform*)(projects: ProjectDef*): ModuleDef[P] =
    val chosen = (platform :: rest.toList).distinct
    add(projects.toList.map(project => ProjectEdge(project, Some(chosen))))

  override def testDependsOn(module: ModuleDef[?], rest: ModuleDef[?]*): ModuleDef[P] =
    add((module :: rest.toList).map(project => ProjectEdge(project, None, SourceSet.Test)))

  override def testDependsOn(platform: Platform, rest: Platform*)(modules: ModuleDef[?]*): ModuleDef[P] =
    val chosen = (platform :: rest.toList).distinct
    add(modules.toList.map(project => ProjectEdge(project, Some(chosen), SourceSet.Test)))

  override def roots(root: ScopedRoot, rest: ScopedRoot*): ModuleDef[P] =
    revise(roots = (roots ++ (root +: rest)).distinct)

  override def runPlatform(platform: Platform): ModuleDef[P] =
    revise(runPlatform = Some(platform))

  override private[histos] def rewriteJsOptimize(mode: JsOptimize): ModuleDef[P] =
    revise(jsOptimize = Some(mode))

  override private[histos] def rewriteJvmOptions(options: JvmOptions): ModuleDef[P] =
    revise(jvmOptions = options)

  override def test(main: TestMain): ModuleDef[P] =
    revise(tested = Some(main))

  override def testStore(store: TestStore): ModuleDef[P] =
    revise(testStore = store)

  override def needs(need: Need, rest: Need*): ModuleDef[P] =
    revise(needs = this.needs ++ (need +: rest))

  override def testProvider(provider: TestProvider): ModuleDef[P] =
    revise(provider = Some(provider))

  override def in(directory: ProjectPath): ModuleDef[P] =
    revise(directory = Some(directory))

  override def sources(root: ProjectPath, rest: ProjectPath*): ModuleDef[P] =
    revise(sources = (sources ++ (root +: rest)).distinct)

  override def lane(lane: TestLane): ModuleDef[P] =
    revise(lane = lane)

  override def main(main: MainClass): ModuleDef[P] =
    revise(mainClass = Some(main))

  override def artifact(name: ArtifactBase): ModuleDef[P] =
    revise(published = Some(name))

  override def library: ModuleDef[P] =
    revise(publications = publications :+ Publication.Library)

  override def sbtPlugin(series: SbtSeries): ModuleDef[P] =
    revise(publications = publications :+ Publication.SbtPlugin(series))

  override def assembly(main: MainClass): ModuleDef[P] =
    revise(publications = publications :+ Publication.Assembly(main))

  override def application: ModuleDef[P] =
    revise(publications = publications :+ Publication.Application)

  override def asset(file: RepoPath): ModuleDef[P] =
    revise(assets = assets :+ file)

  override def resources(asset: GeneratedAsset, rest: GeneratedAsset*): ModuleDef[P] =
    revise(resources = this.resources ++ (asset +: rest.toList))

  override def scalac(flag: ScalacFlag, rest: ScalacFlag*): ModuleDef[P] =
    revise(flags = ScalacFlags.of(flag, rest*))

  override def note(plugin: PluginId, key: NoteKey, value: NoteText): ModuleDef[P] =
    revise(notes = notes :+ ModuleNote(plugin, key, value))

  override def pluginLibrary(mode: PluginPublication): ModuleDef[P] =
    revise(pluginPublication = Some(mode))

  override def compilerPlugin(plugin: Dep, rest: Dep*): ModuleDef[P] =
    revise(compilerPlugins = compilerPlugins ++ (plugin :: rest.toList))

  override def semanticdb(mode: SemanticDbMode): ModuleDef[P] =
    revise(semanticdbMode = mode)

  override private[histos] def rewriteJsVersion(version: JsVersion): ModuleDef[P] =
    revise(jsVersion = Some(version))

  override private[histos] def rewriteJsEnv(env: JsEnv): ModuleDef[P] =
    revise(jsEnv = env)

  override private[histos] def rewriteJsModule(kind: JsModuleKind): ModuleDef[P] =
    revise(jsModule = kind)

  override private[histos] def rewriteNativeVersion(version: NativeVersion): ModuleDef[P] =
    revise(nativeVersion = Some(version))

  override private[histos] def rewriteClang(major: ClangMajor): ModuleDef[P] =
    revise(clang = ClangPin.Major(major))

  override private[histos] def rewriteThreadStack(stack: ThreadStack): ModuleDef[P] =
    revise(threadStack = stack)

  override private[histos] def rewriteLink(libraries: Seq[NativeLibrary]): ModuleDef[P] =
    revise(libraries = libraries.toSet)

  override private[histos] def rewriteTestAggregate(modules: List[ModuleDef[?]]): ModuleDef[P] =
    revise(testAggregates = modules.distinctBy(_.name))

  private def add(edges: List[ProjectEdge]): ModuleDef[P] =
    revise(edges = dependsOn ++ edges)

  private def revise(
      dependencies: List[Dep] = this.dependencies,
      testDependencies: List[Dep] = this.testDependencies,
      edges: List[ProjectEdge] = this.dependsOn,
      clang: ClangPin = this.clang,
      tested: Option[TestMain] = this.test,
      provider: Option[TestProvider] = this.provider,
      nativeVersion: Option[NativeVersion] = this.nativeVersion,
      jsVersion: Option[JsVersion] = this.jsVersion,
      directory: Option[ProjectPath] = this.directory,
      jsEnv: JsEnv = this.jsEnv,
      jsModule: JsModuleKind = this.jsModule,
      mainClass: Option[MainClass] = this.mainClass,
      notes: List[ModuleNote] = this.notes,
      flags: ScalacFlags = this.flags,
      published: Option[ArtifactBase] = this.published,
      publications: List[Publication] = this.publications,
      assets: List[RepoPath] = this.assets,
      resources: List[GeneratedAsset] = this.resources,
      testStore: TestStore = this.testStore,
      needs: Set[Need] = this.needs,
      threadStack: ThreadStack = this.threadStack,
      pluginPublication: Option[PluginPublication] = this.pluginPublication,
      sources: List[ProjectPath] = this.sources,
      libraries: Set[NativeLibrary] = this.libraries,
      testAggregates: List[ModuleDef[?]] = this.testAggregates,
      lane: TestLane = this.lane,
      roots: List[ScopedRoot] = this.roots,
      runPlatform: Option[Platform] = this.runPlatform,
      jsOptimize: Option[JsOptimize] = this.jsOptimize,
      jvmOptions: JvmOptions = this.jvmOptions,
      described: Option[PomText] = this.described,
      compilerPlugins: List[Dep] = this.compilerPlugins,
      semanticdbMode: SemanticDbMode = this.semanticdbMode,
  ): ModuleDef[P] =
    new ModuleBody[P](
      name,
      platforms,
      versions,
      dependencies,
      testDependencies,
      edges,
      clang,
      tested,
      position,
      provider,
      nativeVersion,
      jsVersion,
      directory,
      jsEnv,
      jsModule,
      mainClass,
      notes,
      flags,
      published,
      publications,
      assets,
      resources,
      testStore,
      needs,
      threadStack,
      pluginPublication,
      sources,
      libraries,
      testAggregates,
      lane,
      roots,
      runPlatform,
      jsOptimize,
      jvmOptions,
      described,
      compilerPlugins,
      semanticdbMode,
    )
end ModuleBody

final case class AggregateDef private (
    name: String,
    children: List[ModuleDef[?]],
    position: SourcePos,
) extends ProjectDef

object AggregateDef:
  /** Spliced by `aggregate`. Source code cannot call it. */
  @publicInBinary private[histos] def make(
      name: String,
      children: List[ModuleDef[?]],
      position: SourcePos,
  ): AggregateDef =
    new AggregateDef(name, children, position)
