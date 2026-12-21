package histos

import histos.plugin.{
  BuildServices,
  CiSettings,
  DeclaredInput,
  DeclaredTask,
  HistosPlugin,
  JobCheck,
  ModuleNote,
  Need,
  PluginCoordinate,
  PluginId,
  RegisteredPlugin,
  RepoPath,
  ResolutionIntent,
  TaskDep,
  TaskName,
  SourceSet,
}
import histos.supply.SupplyChain
import histos.theme.Theme
import histos.version.Catalog

import _root_.scala.util.control.NonFatal

import zio.ZLayer

sealed trait Project:
  def name: ProjectName
  def position: SourcePos

/** An upstream module. No platforms means every platform the depender builds.
  */
final case class ProjectDep(
    name: ProjectName,
    platforms: Option[List[Platform]],
    scope: SourceSet = SourceSet.Main,
):
  def applies(platform: Platform): Boolean =
    platforms match
      case None         => true
      case Some(chosen) => chosen.contains(platform)

final case class Module(
    name: ProjectName,
    platforms: Platforms,
    versions: ScalaVersions,
    dependencies: List[Dep],
    dependsOn: List[ProjectDep],
    position: SourcePos,
    clang: ClangPin = ClangPin.Unused,
    test: Option[TestMain] = None,
    testDependencies: List[Dep] = Nil,
    provider: Option[TestProvider] = None,
    nativeVersion: Option[NativeVersion] = None,
    jsVersion: Option[JsVersion] = None,
    directory: Option[ProjectPath] = None,
    jsEnv: JsEnv = JsEnv.Node,
    jsModule: JsModuleKind = JsModuleKind.NoModule,
    application: Option[MainClass] = None,
    notes: List[ModuleNote] = Nil,
    flags: ScalacFlags = ScalacFlags.empty,
    published: Option[ArtifactBase] = None,
    publication: Publication = Publication.Library,
    asset: Option[RepoPath] = None,
    testStore: TestStore = TestStore.Off,
    needs: Set[Need] = Set.empty,
    resources: List[GeneratedAsset] = Nil,
    threadStack: ThreadStack = ThreadStack.default,
    pluginLibrary: Option[PluginPublication] = None,
    sources: List[ProjectPath] = Nil,
    libraries: Set[NativeLibrary] = Set.empty,
    testAggregates: List[ProjectName] = Nil,
    lane: TestLane = TestLane.Suite,
    roots: List[ScopedRoot] = Nil,
    runPlatform: Option[Platform] = None,
    jsOptimize: Option[JsOptimize] = None,
    jvmOptions: JvmOptions = JvmOptions.empty,
    description: Option[PomText] = None,
    compilerPlugins: List[Dep] = Nil,
    semanticdb: SemanticDbMode = SemanticDbMode.On,
) extends Project:
  /** `<directory>/src`, or `<name>/src` when the module does not name a directory.
    */
  def baseDirectory: String =
    directory match
      case Some(path) => path.value
      case None       => name.value

  /** Upstream names on `platform`. Empty when this module does not build that platform.
    */
  def upstream(platform: Platform): List[ProjectName] =
    upstream(platform, SourceSet.Main)

  def upstream(platform: Platform, scope: SourceSet): List[ProjectName] =
    if platforms.all.contains(platform) then
      dependsOn.filter(dep => dep.applies(platform) && dep.scope == scope).map(_.name)
    else Nil

  /** Every upstream name, whichever platform the edge names. */
  def upstreamNames: List[ProjectName] =
    dependsOn.map(_.name)
end Module

object Module:
  /** Upstream modules on `platform`, each dependency before the module that uses it.
    */
  def chain(
      module: Module,
      modules: List[Module],
      platform: Platform,
  ): List[Module] =
    val byName = modules.map(item => item.name -> item).toMap
    def walk(
        names: List[ProjectName],
        seen: Set[ProjectName],
        acc: List[Module],
    ): (Set[ProjectName], List[Module]) =
      names.foldLeft((seen, acc)):
        case ((have, built), name) if have.contains(name) => (have, built)
        case ((have, built), name)                        =>
          byName.get(name) match
            case None             => (have + name, built)
            case Some(dependency) =>
              val (next, below) =
                walk(dependency.upstream(platform), have + name, built)
              (next, below :+ dependency)
    walk(module.upstream(platform), Set(module.name), Nil)._2

  /** Named modules plus every `upstreamNames` dependency, in `modules` order. Not the platform-filtered chain.
    */
  def closure(modules: List[Module], roots: Set[ProjectName]): List[Module] =
    val byName                                         = modules.map(module => module.name -> module).toMap
    def grow(have: Set[ProjectName]): Set[ProjectName] =
      val extra =
        have.flatMap(name => byName.get(name).toList.flatMap(_.upstreamNames))
      if extra.subsetOf(have) then have else grow(have ++ extra)
    val needed = grow(roots)
    modules.filter(module => needed.contains(module.name))
end Module

final case class Aggregate(
    name: ProjectName,
    children: List[ProjectName],
    position: SourcePos,
) extends Project

/** The project list is fixed once this value exists. Lookup is total: a missing name is `None`.
  */
final case class ProjectGraph private (
    projects: List[Project],
    splits: Splits,
    catalog: Catalog,
    organization: Option[Organization],
    resolvers: List[Resolver],
    plugins: List[RegisteredPlugin] = Nil,
    tools: ToolCatalog = ToolCatalog.default,
    runnerTools: RunnerTools = RunnerTools.empty,
    facts: OrganizationFacts = OrganizationFacts.empty,
    promote: Promote = Promote.Rebuild,
    testLog: Boolean = false,
    resolution: Resolution = Resolution.Solve,
    docCheck: DocCheck = DocCheck.Off,
    ci: CiSettings = CiSettings.empty,
    supply: SupplyChain = SupplyChain(),
    coverage: CoverageJob = CoverageJob.Off,
    coverageExcludes: CoverageExcludes = CoverageExcludes(),
    formatting: Formatting = Formatting.Off,
    coordinates: List[PluginCoordinate] = Nil,
    ciSetup: CiSetup = CiSetup.Remote,
    theme: Theme = Theme.standard,
    intent: ResolutionIntent = ResolutionIntent.Inherit,
    verify: List[Verification] = Nil,
    excludedVerify: Set[VerifyCheck] = Set.empty,
    parallelism: Option[ParallelismMax] = None,
    projectTasks: List[ProjectTask] = Nil,
    taskProjection: Option[TaskProjection] = None,
    aliases: List[BuildAlias] = Nil,
    verifyClean: VerifyClean = VerifyClean.Off,
    scalafix: Scalafix = Scalafix.Off,
):
  private[histos] def verifyJobs: List[VerifyTask] = verify.collect { case job: VerifyTask => job }

  private[histos] def verifyChecks: List[VerifyCheck | VerifyTask.InProcess] =
    VerifyCheck.values.toList.filter(check => !excludedVerify.contains(check) && check.enabled(this)) ++
      verify.collect { case check: VerifyTask.InProcess => check }

  /** Width of the longest project name. Compile and test lines pad the name to it. */
  val moduleColumn: Int =
    projects.iterator.map(_.name.value.length).maxOption.getOrElse(0)

  /** The wiring built these plugins. The rest of the graph is unchanged. */
  def withPlugins(registered: List[RegisteredPlugin]): ProjectGraph =
    copy(plugins = registered)

  private[histos] def withBootstrap(resolution: Resolution, coordinates: List[PluginCoordinate]): ProjectGraph =
    copy(resolution = resolution, coordinates = coordinates)

  def get(name: ProjectName): Option[Project] =
    projects.find(_.name == name)

  /** The alias `histos <name>` runs, when this build declares one. */
  def alias(name: histos.plugin.CommandName): Option[BuildAlias] =
    aliases.find(_.name == name)

  /** Floors from an opt-in coverage job. Off means the command has no build floor. */
  def coverageFloors: CoverageFloors = coverage match
    case CoverageJob.Off        => CoverageFloors()
    case CoverageJob.Ask(asked) => asked

  /** The command's floors and excludes, with the build filling what that run left out. */
  def coverageRequest(
      cliFloors: CoverageFloors,
      cliExcludes: CoverageExcludes,
  ): (CoverageFloors, CoverageExcludes) =
    (cliFloors.orElse(coverageFloors), coverageExcludes.union(cliExcludes))
end ProjectGraph

object ProjectGraph:
  private[histos] def trusted(projects: List[Project]): ProjectGraph =
    trusted(projects, Splits.aggregate)

  private[histos] def trusted(
      projects: List[Project],
      splits: Splits,
  ): ProjectGraph =
    trusted(projects, splits, Catalog.empty)

  private[histos] def trusted(
      projects: List[Project],
      splits: Splits,
      catalog: Catalog,
  ): ProjectGraph =
    trusted(projects, splits, catalog, None)

  private[histos] def trusted(
      projects: List[Project],
      splits: Splits,
      catalog: Catalog,
      organization: Option[Organization],
  ): ProjectGraph =
    trusted(projects, splits, catalog, organization, Nil)

  private[histos] def trusted(
      projects: List[Project],
      splits: Splits,
      catalog: Catalog,
      organization: Option[Organization],
      resolvers: List[Resolver],
      plugins: List[RegisteredPlugin] = Nil,
      tools: ToolCatalog = ToolCatalog.default,
      runnerTools: RunnerTools = RunnerTools.empty,
      facts: OrganizationFacts = OrganizationFacts.empty,
      promote: Promote = Promote.Rebuild,
      testLog: Boolean = false,
      resolution: Resolution = Resolution.Solve,
      docCheck: DocCheck = DocCheck.Off,
      ci: CiSettings = CiSettings.empty,
      supply: SupplyChain = SupplyChain(),
      coverage: CoverageJob = CoverageJob.Off,
      coverageExcludes: CoverageExcludes = CoverageExcludes(),
      formatting: Formatting = Formatting.Off,
      coordinates: List[PluginCoordinate] = Nil,
      ciSetup: CiSetup = CiSetup.Remote,
      theme: Theme = Theme.standard,
      intent: ResolutionIntent = ResolutionIntent.Inherit,
      verify: List[Verification] = Nil,
      excludedVerify: Set[VerifyCheck] = Set.empty,
      parallelism: Option[ParallelismMax] = None,
      projectTasks: List[ProjectTask] = Nil,
      taskProjection: Option[TaskProjection] = None,
      aliases: List[BuildAlias] = Nil,
      verifyClean: VerifyClean = VerifyClean.Off,
      scalafix: Scalafix = Scalafix.Off,
  ): ProjectGraph =
    new ProjectGraph(
      projects,
      splits,
      catalog,
      organization,
      resolvers,
      plugins,
      tools,
      runnerTools,
      facts,
      promote,
      testLog,
      resolution,
      docCheck,
      ci,
      supply,
      coverage,
      coverageExcludes,
      formatting,
      coordinates,
      ciSetup,
      theme,
      intent,
      verify,
      excludedVerify,
      parallelism,
      projectTasks,
      taskProjection,
      aliases,
      verifyClean,
      scalafix,
    )
end ProjectGraph

trait HistosBuild:
  def graph: Either[BuildError, ProjectGraph]
  def local: ZLayer[LocalPublish, Nothing, Publishing]   = Local.layer
  def sona: ZLayer[SonaPublish, Nothing, Publishing]     = Sona.layer(ReleaseMode.Automatic)
  def github: ZLayer[GithubPublish, Nothing, Publishing] = Github.layer

  /** The engine supplies [[PairProof]]. An override that needs nothing ignores it. */
  def dist: ZLayer[PairProof, Nothing, PairProof] = ZLayer.service[PairProof]

  /** Typed services and tasks. Omission installs nothing beyond the early strategies. */
  def services: BuildServices = BuildServices.default
end HistosBuild

object HistosBuild:
  /** A build whose graph is already known. `local` and `sona` stay the trait defaults. */
  def fixed(graph: ProjectGraph): HistosBuild =
    val found = graph
    new HistosBuild:
      def graph: Either[BuildError, ProjectGraph] = Right(found)

object Projects:
  def tools(catalog: ToolCatalog): Organized = Organized.empty.tools(catalog)

  /** Empty installs nothing. A build that never calls this asks the runner for no tools. */
  def runnerTools(tools: RunnerTools): Organized = Organized.empty.runnerTools(tools)

  /** Plain test logs under `.histos/tests`. Off unless a build asks.
    */
  def testLog: Organized = Organized.empty.testLog

  /** CI runs scaladoc beside the suite and fails on a warning. Off unless a build asks.
    */
  def docCheck: Organized = Organized.empty.docCheck

  /** Appends one task the verify section runs. A second call appends. */
  def verify(task: Verification): Organized = Organized.empty.verify(task)

  /** A full `histos verify` cleans before it compiles. [[VerifyClean.Off]] unless a build asks. */
  def verifyClean(clean: VerifyClean): Organized = Organized.empty.verifyClean(clean)

  /** Appends one alias. A second call appends. `histos <name>` runs the steps in order in one JVM. */
  def alias(name: histos.plugin.CommandName)(steps: AliasStep*): Organized =
    Organized.empty.alias(name)(steps*)

  def projectTask(task: ProjectTask): Organized = Organized.empty.projectTask(task)

  def projectTasksIn(projection: TaskProjection): Organized = Organized.empty.projectTasksIn(projection)

  def withoutVerify(checks: VerifyCheck*): Organized = Organized.empty.withoutVerify(checks*)

  /** Pin jars to `dependencies.lock`. Omission resolves from the build.
    */
  def locked: Organized = Organized.empty.locked

  /** Every published module uses this organization. A build that does not publish omits it.
    */
  def organization(organization: Organization): Organized = Organized.empty.organization(organization)

  /** Repositories this build adds. Ivy local, Sonatype snapshots, and Maven Central are always searched. A repository
    * already listed keeps that place.
    */
  def resolvers(first: Resolver, rest: Resolver*): Organized = Organized.empty.resolvers(first, rest*)

  /** How a push to main fills the main index. Omission, from [[apply]], is rebuild. */
  def promote(value: Promote): Organized = Organized.empty.promote(value)

  /** Runners, action pins, secrets, and graph env for the workflow. */
  def ci(settings: CiSettings): Organized = Organized.empty.ci(settings)

  /** How generated workflows install Histos. Omission is [[CiSetup.Remote]]. */
  def ciSetup(value: CiSetup): Organized = Organized.empty.ciSetup(value)

  /** Console colors for compile, test, and doctor. Omission is [[histos.theme.Theme.standard]]. A dependency's
    * [[histos.theme.Theme]] is applied the same way: pass the value here. Depending on the jar does not restyle the
    * console. [[histos.theme.Color.rgb]] is truecolor when the client allows it, and a named color stays that name at
    * every depth.
    */
  def theme(value: Theme): Organized = Organized.empty.theme(value)

  /** Caps every generated job. Omission writes no `timeout-minutes`. GitHub's default is 360 minutes.
    * [[JobTimeout.Unbounded]] is that omission.
    */
  def jobTimeout(value: JobTimeout): Organized = Organized.empty.jobTimeout(value)

  /** Caps each resource class. Omission is one permit per core. A second call replaces the ceiling. `max` is at least 1.
    */
  def parallelism(max: Int): Organized = Organized.empty.parallelism(max)

  /** CI runs `histos coverage`. Off unless a build asks. A floor on the ask is a flag on the job. */
  def coverage(floors: CoverageFloors = CoverageFloors()): Organized = Organized.empty.coverage(floors)

  /** Classes and files `histos coverage` always excludes. This does not turn the CI job on. */
  def coverageExcludes(excludes: CoverageExcludes): Organized = Organized.empty.coverageExcludes(excludes)

  /** `histos fmt` formats with the `.scalafmt.conf` at the repository root, and CI checks it. Off unless a build asks.
    */
  /** Plugin classes come from these modules and ship pins. The wiring compile uses them. The graph does not load the
    * plugins.
    */
  def plugins(first: PluginRef | ShipPlugin, rest: (PluginRef | ShipPlugin)*): Organized =
    Organized.empty.plugins(first, rest*)

  def scalafmt: Organized = Organized.empty.scalafmt

  /** `histos fmt` formats with the scalafmt configuration at `conf`, and CI checks it. */
  def scalafmt(conf: RepoPath): Organized = Organized.empty.scalafmt(conf)

  /** `histos scalafix` runs the scalafix configuration at the repository root. Off unless a build asks. */
  def scalafix: Organized = Organized.empty.scalafix

  /** `histos scalafix` runs the scalafix configuration at `conf`. */
  def scalafix(conf: RepoPath): Organized = Organized.empty.scalafix(conf)

  def apply(defs: ProjectDef*): Either[BuildError, ProjectGraph] =
    build(Organized.Settings(), Splits.aggregate, CatalogSpec.empty, defs.toList)

  def apply(
      splits: Splits,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    build(Organized.Settings(), splits, CatalogSpec.empty, defs.toList)

  def apply(
      catalog: CatalogSpec,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    build(Organized.Settings(), Splits.aggregate, catalog, defs.toList)

  def apply(
      splits: Splits,
      catalog: CatalogSpec,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    build(Organized.Settings(), splits, catalog, defs.toList)

  def apply(uses: Uses, defs: ProjectDef*): Either[BuildError, ProjectGraph] =
    build(Organized.Settings(), Splits.aggregate, CatalogSpec.empty, defs.toList, uses)

  def apply(
      uses: Uses,
      splits: Splits,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    build(Organized.Settings(), splits, CatalogSpec.empty, defs.toList, uses)

  def apply(
      uses: Uses,
      catalog: CatalogSpec,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    build(Organized.Settings(), Splits.aggregate, catalog, defs.toList, uses)

  def apply(
      uses: Uses,
      splits: Splits,
      catalog: CatalogSpec,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    build(Organized.Settings(), splits, catalog, defs.toList, uses)

  private[histos] def build(
      settings: Organized.Settings,
      splits: Splits,
      catalog: CatalogSpec,
      listed: List[ProjectDef],
      uses: Uses = Uses(Nil),
  ): Either[BuildError, ProjectGraph] =
    for
      registered  <- registerAll(uses)
      _           <- checkPlugins(registered)
      named       <- nameAll(listed)
      _           <- duplicates(named)
      _           <- shape(named)
      built       <- links(named)
      _           <- directories(built)
      _           <- cycle(built)
      _           <- bindPlugins(registered, built)
      _           <- GraphContracts.validate(built, registered)
      ships       <- ShipLink.catalog(catalog, built)
      coordinates <- pluginCoordinates(settings.pluginSources, built)
      _           <- uniqueResolvers(settings.resolvers)
      ceiling     <- settings.parallelism match
        case None      => Right(None)
        case Some(raw) => ParallelismMax.from(raw).left.map(BuildError.Contract(_)).map(Some(_))
      builtGraph <-
        Right(
          ProjectGraph.trusted(
            built,
            splits,
            ships,
            settings.organization,
            settings.resolvers,
            registered,
            settings.tools,
            settings.runnerTools,
            settings.facts,
            settings.promote,
            settings.testLog,
            settings.resolution,
            settings.docCheck,
            settings.ci,
            settings.supply,
            settings.coverage,
            settings.coverageExcludes,
            settings.formatting,
            coordinates,
            settings.ciSetup,
            settings.theme,
            settings.intent,
            settings.verify,
            settings.excludedVerify,
            ceiling,
            settings.projectTasks,
            settings.taskProjection,
            settings.aliases,
            settings.verifyClean,
            settings.scalafix,
          )
        )
      _ <- GraphContracts.verify(builtGraph)
      _ <- JobCheck.arrange(builtGraph)
    yield builtGraph

  private def pluginCoordinates(
      sources: List[PluginRef],
      projects: List[Project],
  ): Either[BuildError, List[PluginCoordinate]] =
    sources.foldLeft[Either[BuildError, List[PluginCoordinate]]](Right(Nil)): (acc, source) =>
      acc.flatMap: seen =>
        source match
          case PluginRef.Module(raw, position) =>
            ProjectName.from(raw) match
              case Left(_)     => Left(BuildError.BadName(raw, position))
              case Right(name) =>
                projects.find(_.name == name) match
                  case None =>
                    Left(BuildError.PluginGraph(PluginGraphFault.UnknownPluginModule(raw, position)))
                  case Some(_: Aggregate) =>
                    Left(BuildError.PluginGraph(PluginGraphFault.PluginOnAggregate(name, position)))
                  case Some(_: Module) =>
                    val coordinate = PluginCoordinate.Module(name)
                    if seen.contains(coordinate) then
                      Left(
                        BuildError.PluginGraph(PluginGraphFault.DuplicatePluginCoordinate(coordinate.render, position))
                      )
                    else Right(seen :+ coordinate)
          case PluginRef.Ship(dependency, link, position) =>
            val coordinate = PluginCoordinate.Published(dependency, link)
            val repeat     = seen.exists:
              case PluginCoordinate.Published(have, _) => have == dependency
              case PluginCoordinate.Module(_)          => false
            if repeat then
              Left(BuildError.PluginGraph(PluginGraphFault.DuplicatePluginCoordinate(coordinate.render, position)))
            else Right(seen :+ coordinate)

  private def uniqueResolvers(
      resolvers: List[Resolver]
  ): Either[BuildError, Unit] =
    resolvers
      .foldLeft[Either[BuildError, List[Resolver]]](Right(Nil)): (acc, resolver) =>
        acc.flatMap: seen =>
          if seen.contains(resolver) then Left(BuildError.DuplicateResolver(token(resolver)))
          else Right(seen :+ resolver)
      .map(_ => ())

  private def token(resolver: Resolver): String = resolver match
    case Resolver.Central       => "central"
    case Resolver.Maven(url, _) => url.value

  private def nameAll(defs: List[ProjectDef]): Either[BuildError, List[Named]] =
    defs.foldLeft[Either[BuildError, List[Named]]](Right(Nil)): (acc, d) =>
      acc.flatMap: soFar =>
        ProjectName.from(d.name) match
          case Left(ProjectNameError.Empty) =>
            Left(BuildError.EmptyName(d.position))
          case Left(ProjectNameError.Bad(_)) =>
            Left(BuildError.BadName(d.name, d.position))
          case Right(name) => Right(soFar :+ Named(name, d))

  private def duplicates(named: List[Named]): Either[BuildError, Unit] =
    named
      .foldLeft[Either[BuildError, List[Named]]](Right(Nil)): (acc, n) =>
        acc.flatMap: seen =>
          seen.find(_.name == n.name) match
            case Some(first) =>
              Left(
                BuildError
                  .DuplicateName(n.name, first.defn.position, n.defn.position)
              )
            case None => Right(seen :+ n)
      .map(_ => ())

  private def shape(named: List[Named]): Either[BuildError, Unit] =
    named.flatMap(shapeOf) match
      case err :: _ => Left(err)
      case Nil      => Right(())

  private def shapeOf(n: Named): Option[BuildError] =
    n.defn match
      case m: ModuleBody[?] =>
        duplicate(m.platforms.all)
          .map(BuildError.DuplicatePlatform(n.name, _, m.position))
          .orElse(
            duplicate(m.versions.all).map(
              BuildError.DuplicateScalaVersion(n.name, _, m.position)
            )
          )
          .orElse(clangOf(n.name, m))
          .orElse(duplicateNote(n.name, m))
          .orElse(duplicateResource(n.name, m))
      case a: AggregateDef =>
        val children = a.children.map(_.name)
        if children.contains(a.name) then Some(BuildError.AggregateIncludesItself(n.name, a.position))
        else
          duplicate(children).map: raw =>
            ProjectName.from(raw) match
              case Right(child) =>
                BuildError.DuplicateChild(n.name, child, a.position)
              case Left(_) => BuildError.BadName(raw, a.position)

  private def links(named: List[Named]): Either[BuildError, List[Project]] =
    val byName = named.map(n => n.name.value -> n).toMap
    first(named.map(n => link(n, byName)))

  private def link(
      n: Named,
      byName: Map[String, Named],
  ): Either[BuildError, Project] =
    n.defn match
      case m: ModuleBody[?] => linkModule(n, m, byName)
      case a: AggregateDef  => linkAggregate(n, a, byName)

  private def linkModule(
      n: Named,
      m: ModuleBody[?],
      byName: Map[String, Named],
  ): Either[BuildError, Project] =
    m.dependsOn
      .foldLeft[Either[BuildError, List[ProjectDep]]](Right(Nil)): (acc, edge) =>
        acc.flatMap: deps =>
          lookup(edge.project, byName) match
            case Left(err)                              => Left(err)
            case Right(target) if target.name == n.name =>
              Left(BuildError.SelfDependency(n.name, m.position))
            case Right(target) =>
              target.defn match
                case _: AggregateDef =>
                  Left(
                    BuildError
                      .DependsOnAggregate(n.name, target.name, m.position)
                  )
                case upstream: ModuleBody[?] =>
                  val wanted = edge.platforms.getOrElse(m.platforms.all)
                  if deps.exists(dep =>
                      dep.name == target.name && dep.scope == edge.scope &&
                        dep.platforms.getOrElse(m.platforms.all).exists(wanted.contains)
                    )
                  then
                    Left(
                      BuildError
                        .DuplicateDependency(n.name, target.name, m.position)
                    )
                  else
                    accept(n.name, m, target.name, upstream, edge).map(
                      deps :+ _
                    )
      .flatMap: deps =>
        aggregateNames(n.name, m, byName).flatMap: aggregates =>
          if m.testStore == TestStore.Remote && m.needs.nonEmpty then
            Left(BuildError.RemoteNeeds(n.name, m.needs, m.position))
          else linked(n, m, deps, aggregates)

  /** Native test members, after the names exist. A member that does not build Native is refused. */
  private def aggregateNames(
      owner: ProjectName,
      module: ModuleBody[?],
      byName: Map[String, Named],
  ): Either[BuildError, List[ProjectName]] =
    module.testAggregates.foldLeft[Either[BuildError, List[ProjectName]]](Right(Nil)): (acc, member) =>
      acc.flatMap: names =>
        if member.name == module.name then Left(BuildError.TestAggregateSelf(owner, module.position))
        else
          lookup(member, byName).flatMap: named =>
            named.defn match
              case body: ModuleBody[?] if body.platforms.all.contains(Platform.Native) =>
                Right(names :+ named.name)
              case _: ModuleBody[?] =>
                Left(BuildError.TestAggregatePlatform(owner, named.name, module.position))
              case _: AggregateDef =>
                Left(BuildError.TestAggregatePlatform(owner, named.name, module.position))

  private def linked(
      n: Named,
      m: ModuleBody[?],
      deps: List[ProjectDep],
      aggregates: List[ProjectName],
  ): Either[BuildError, Project] =
    (m.test, m.provider) match
      case (Some(_), Some(_)) =>
        Left(BuildError.MixedTest(n.name, m.position))
      case _ =>
        publicationOf(n.name, m).map: (publication, asset) =>
          Module(
            n.name,
            m.platforms,
            m.versions,
            m.dependencies,
            deps,
            m.position,
            m.clang,
            m.test,
            m.testDependencies,
            m.provider,
            m.nativeVersion,
            m.jsVersion,
            m.directory,
            m.jsEnv,
            m.jsModule,
            m.mainClass,
            m.notes,
            m.flags,
            m.published,
            publication,
            asset,
            m.testStore,
            m.needs,
            m.resources,
            m.threadStack,
            m.pluginPublication,
            m.sources,
            m.libraries,
            aggregates,
            m.lane,
            m.roots,
            m.runPlatform,
            m.jsOptimize,
            m.jvmOptions,
            m.described,
            m.compilerPlugins,
            m.semanticdbMode,
          )

  private def publicationOf(
      name: ProjectName,
      module: ModuleBody[?],
  ): Either[BuildError, (Publication, Option[RepoPath])] =
    val chosen = module.publications match
      case Nil       => Right(Publication.Library)
      case List(one) =>
        one match
          case Publication.Assembly(_)
              if module.platforms.all != List(Platform.Jvm) || module.versions.all.lengthIs != 1 =>
            Left(BuildError.AssemblyShape(name, module.position))
          case found => Right(found)
      case _ => Left(BuildError.TwoPublications(name, module.position))
    chosen.flatMap: publication =>
      (publication, module.assets) match
        case (Publication.Assembly(_), Nil)        => Right((publication, None))
        case (Publication.Assembly(_), List(file)) => Right((publication, Some(file)))
        case (Publication.Assembly(_), _)          => Left(BuildError.TwoAssets(name, module.position))
        case (_, Nil)                              => Right((publication, None))
        case _                                     => Left(BuildError.AssetWithoutAssembly(name, module.position))

  private def linkAggregate(
      n: Named,
      a: AggregateDef,
      byName: Map[String, Named],
  ): Either[BuildError, Project] =
    a.children
      .foldLeft[Either[BuildError, List[ProjectName]]](Right(Nil)): (acc, child) =>
        acc.flatMap: names =>
          lookup(child, byName).flatMap: target =>
            target.defn match
              case _: ModuleDef[?] => Right(names :+ target.name)
              case _               =>
                Left(
                  BuildError.AggregateChild(n.name, target.name, a.position)
                )
      .map(children => Aggregate(n.name, children, a.position))

  private def clangOf(
      name: ProjectName,
      module: ModuleBody[?],
  ): Option[BuildError] =
    module.clang match
      case ClangPin.Unused if module.platforms.all.contains(Platform.Native) =>
        Some(BuildError.MissingClang(name, module.position))
      case _ => None

  private def directories(projects: List[Project]): Either[BuildError, Unit] =
    val modules = projects.collect { case module: Module => module }
    modules
      .foldLeft[Either[BuildError, List[Module]]](Right(Nil)): (acc, module) =>
        acc.flatMap: seen =>
          seen.find(_.baseDirectory == module.baseDirectory) match
            case Some(first) =>
              Left(
                BuildError.DuplicateDirectory(
                  module.name,
                  first.name,
                  module.baseDirectory,
                )
              )
            case None => Right(seen :+ module)
      .map(_ => ())

  /** The platforms an edge actually builds. An unscoped edge is every platform of the depender.
    */
  private def accept(
      module: ProjectName,
      depender: ModuleBody[?],
      target: ProjectName,
      upstream: ModuleBody[?],
      edge: ProjectEdge,
  ): Either[BuildError, ProjectDep] =
    val wanted = edge.platforms match
      case Some(chosen) => chosen
      case None         => depender.platforms.all
    wanted.find(platform => !depender.platforms.all.contains(platform)) match
      case Some(platform) =>
        Left(
          BuildError.EdgeWithoutPlatform(module, platform, depender.position)
        )
      case None =>
        wanted.find(platform => !upstream.platforms.all.contains(platform)) match
          case Some(platform) =>
            Left(
              BuildError.UpstreamMissingPlatform(
                module,
                target,
                platform,
                depender.position,
              )
            )
          case None => Right(ProjectDep(target, edge.platforms, edge.scope))

  private def cycle(projects: List[Project]): Either[BuildError, Unit] =
    val modules = projects.collect { case module: Module => module }
    List(Platform.Jvm, Platform.Js, Platform.Native)
      .foldLeft[Either[BuildError, Unit]](Right(())): (acc, platform) =>
        acc.flatMap: _ =>
          val edges =
            modules.map(module => module.name -> module.upstream(platform))
          findCycle(edges) match
            case Some(path) => Left(BuildError.Cycle(platform, path))
            case None       => Right(())

  /** `path` is newest-first. A name already on it is the cycle. */
  private def findCycle(
      edges: List[(ProjectName, List[ProjectName])]
  ): Option[List[ProjectName]] =
    val deps = edges.toMap
    def walk(
        name: ProjectName,
        path: List[ProjectName],
        done: Set[ProjectName],
    ): (Option[List[ProjectName]], Set[ProjectName]) =
      if done.contains(name) then (None, done)
      else if path.contains(name) then
        val chain = (name :: path).reverse.dropWhile(_ != name)
        (Some(chain), done)
      else
        val (found, next) = deps
          .getOrElse(name, Nil)
          .foldLeft((Option.empty[List[ProjectName]], done)):
            case ((Some(c), d), _)  => (Some(c), d)
            case ((None, d), child) => walk(child, name :: path, d)
        found match
          case Some(c) => (Some(c), next)
          case None    => (None, next + name)

    edges
      .foldLeft((Option.empty[List[ProjectName]], Set.empty[ProjectName])):
        case ((Some(c), done), _)      => (Some(c), done)
        case ((None, done), (name, _)) => walk(name, Nil, done)
      ._1
  end findCycle

  private def lookup(
      ref: ProjectDef,
      byName: Map[String, Named],
  ): Either[BuildError, Named] =
    byName.get(ref.name) match
      case Some(found) => Right(found)
      case None        => Left(BuildError.MissingProject(ref.name, ref.position))

  private def first[A](
      items: List[Either[BuildError, A]]
  ): Either[BuildError, List[A]] =
    items.foldLeft[Either[BuildError, List[A]]](Right(Nil)): (acc, item) =>
      acc.flatMap(soFar => item.map(soFar :+ _))

  private def duplicate[A](items: List[A]): Option[A] =
    items
      .foldLeft[(List[A], Option[A])]((Nil, None)):
        case ((_, Some(found)), _) => (Nil, Some(found))
        case ((seen, None), item)  =>
          if seen.contains(item) then (seen, Some(item))
          else (item :: seen, None)
      ._2

  private def duplicateResource(
      name: ProjectName,
      module: ModuleBody[?],
  ): Option[BuildError] =
    duplicate(module.resources.map(_.resource)) match
      case Some(resource) => Some(BuildError.DuplicateResource(name, resource, module.position))
      case None           => None

  private def duplicateNote(
      name: ProjectName,
      module: ModuleBody[?],
  ): Option[BuildError] =
    duplicate(module.notes.map(note => (note.plugin, note.key))) match
      case Some((plugin, key)) =>
        Some(BuildError.PluginGraph(PluginGraphFault.DuplicateNote(name, plugin, key)))
      case None => None

  private def registerAll(
      uses: Uses
  ): Either[BuildError, List[RegisteredPlugin]] =
    uses.plugins.foldLeft[Either[BuildError, List[RegisteredPlugin]]](
      Right(Nil)
    ): (acc, plugin) =>
      acc.flatMap(soFar => register(plugin).map(soFar :+ _))

  private def register(
      plugin: HistosPlugin
  ): Either[BuildError, RegisteredPlugin] =
    val contributed =
      try Right(plugin.contribute)
      catch
        case NonFatal(err) =>
          Left(BuildError.PluginGraph(PluginGraphFault.PluginDefect(plugin.id, err.getClass.getName)))
    contributed.map: contribution =>
      RegisteredPlugin(
        plugin.id,
        contribution.copy(
          checks = contribution.checks ++ plugin.checks,
          preflight = contribution.preflight ++ plugin.preflight,
        ),
      )(plugin)

  private def checkPlugins(
      registered: List[RegisteredPlugin]
  ): Either[BuildError, Unit] =
    for
      _ <- uniquePlugins(registered)
      _ <- each(registered)(checkOne)
      _ <- uniqueNames(
        registered.flatMap(_.contribution.commands.map(_.name)),
        name => BuildError.PluginGraph(PluginGraphFault.DuplicateCommand(name)),
      )
    yield ()

  private def uniquePlugins(
      registered: List[RegisteredPlugin]
  ): Either[BuildError, Unit] =
    registered
      .foldLeft[Either[BuildError, List[PluginId]]](Right(Nil)): (acc, plugin) =>
        acc.flatMap: seen =>
          if seen.contains(plugin.id) then Left(BuildError.PluginGraph(PluginGraphFault.DuplicatePlugin(plugin.id)))
          else Right(seen :+ plugin.id)
      .map(_ => ())

  private def each[A](
      items: List[A]
  )(check: A => Either[BuildError, Unit]): Either[BuildError, Unit] =
    items.foldLeft[Either[BuildError, Unit]](Right(())): (acc, item) =>
      acc.flatMap(_ => check(item))

  private def uniqueNames[A](
      names: List[A],
      error: A => BuildError,
  ): Either[BuildError, Unit] =
    duplicate(names) match
      case Some(name) => Left(error(name))
      case None       => Right(())

  private def checkOne(plugin: RegisteredPlugin): Either[BuildError, Unit] =
    val tasks   = plugin.contribution.tasks.map(_.name)
    val missing = plugin.contribution.tasks
      .flatMap(_.dependsOn)
      .collect:
        case TaskDep.Same(name) if !tasks.contains(name) => name
    duplicate(tasks)
      .map(name => BuildError.PluginGraph(PluginGraphFault.DuplicatePluginTask(plugin.id, name)))
      .orElse(
        missing.headOption.map(name => BuildError.PluginGraph(PluginGraphFault.UnknownPluginTask(plugin.id, name)))
      )
      .orElse(commandProblem(plugin, tasks))
      .orElse(jobProblem(plugin, tasks)) match
      case Some(err) => Left(err)
      case None      => Right(())

  private def commandProblem(
      plugin: RegisteredPlugin,
      tasks: List[TaskName],
  ): Option[BuildError] =
    plugin.contribution.commands.collectFirst:
      case spec if spec.name.isReserved =>
        BuildError.PluginGraph(PluginGraphFault.CommandShadow(spec.name))
      case spec if !tasks.contains(spec.task) =>
        BuildError.PluginGraph(PluginGraphFault.UnknownPluginTask(plugin.id, spec.task))

  private def jobProblem(
      plugin: RegisteredPlugin,
      tasks: List[TaskName],
  ): Option[BuildError] =
    plugin.contribution.jobs.flatMap(jobFault(plugin, tasks, _)).headOption

  private def jobFault(
      plugin: RegisteredPlugin,
      tasks: List[TaskName],
      job: histos.plugin.CiJob,
  ): List[BuildError] =
    if job.name.isReserved then List(BuildError.PluginGraph(PluginGraphFault.ReservedJob(job.name)))
    else if !tasks.contains(job.task) then
      List(BuildError.PluginGraph(PluginGraphFault.UnknownPluginTask(plugin.id, job.task)))
    else Nil

  private def bindPlugins(
      registered: List[RegisteredPlugin],
      projects: List[Project],
  ): Either[BuildError, Unit] =
    val modules = projects.collect { case module: Module =>
      module.name -> module
    }.toMap
    val problem = registered.flatMap: plugin =>
      plugin.contribution.tasks.flatMap: task =>
        task.inputs.flatMap(inputOf(plugin, modules, _)) ++ task.dependsOn
          .flatMap(dep => emitOr(plugin, modules, task, dep))
    problem.headOption match
      case Some(err) => Left(err)
      case None      => Right(())

  private def inputOf(
      plugin: RegisteredPlugin,
      modules: Map[ProjectName, Module],
      input: DeclaredInput,
  ): Option[BuildError] =
    input match
      case DeclaredInput.File(_) | DeclaredInput.Directory(_) | DeclaredInput.Text(_, _) | DeclaredInput.Env(_) =>
        None
      case DeclaredInput.Module(name, version, platform) =>
        cellOf(plugin, modules, name, version, platform)
      case DeclaredInput.Note(name, key) =>
        modules.get(name) match
          case None         => Some(BuildError.PluginGraph(PluginGraphFault.PluginMissingModule(plugin.id, name)))
          case Some(module) =>
            val present = module.notes.exists(note => note.plugin == plugin.id && note.key == key)
            if present then None
            else Some(BuildError.PluginGraph(PluginGraphFault.MissingNote(name, plugin.id, key)))

  private def emitOr(
      plugin: RegisteredPlugin,
      modules: Map[ProjectName, Module],
      task: DeclaredTask,
      dep: TaskDep,
  ): Option[BuildError] =
    dep match
      case TaskDep.Emit(name) =>
        val waits = task.dependsOn.exists {
          case TaskDep.Compile(module, _, _) => module == name
          case _                             => false
        }
        if !modules.contains(name) then
          Some(BuildError.PluginGraph(PluginGraphFault.PluginMissingModule(plugin.id, name)))
        else if waits then Some(BuildError.PluginGraph(PluginGraphFault.EmitCycle(plugin.id, task.name, name)))
        else if !task.outputs.exists(_.kind == histos.plugin.OutputKind.Directory) then
          Some(BuildError.PluginGraph(PluginGraphFault.EmitEmpty(plugin.id, task.name)))
        else None
      case other => depOf(plugin, modules, other)

  private def depOf(
      plugin: RegisteredPlugin,
      modules: Map[ProjectName, Module],
      dep: TaskDep,
  ): Option[BuildError] =
    dep match
      case TaskDep.Same(_)                          => None
      case TaskDep.Compile(name, version, platform) =>
        cellOf(plugin, modules, name, version, platform)
      case TaskDep.Link(name, version, _) =>
        cellOf(plugin, modules, name, version, Some(Platform.Js))
      case TaskDep.Generate(name) =>
        if plugin.contribution.tasks.exists(_.name == name) then None
        else Some(BuildError.PluginGraph(PluginGraphFault.UnknownPluginTask(plugin.id, name)))
      case TaskDep.Emit(_)                                   => None
      case TaskDep.CompileScoped(name, version, platform, _) => cellOf(plugin, modules, name, version, platform)
      case TaskDep.EmitScoped(name, _, platforms, _, _)      =>
        platforms match
          case PlatformSelection.All          => cellOf(plugin, modules, name, None, None)
          case PlatformSelection.Only(chosen) =>
            chosen.all.flatMap(platform => cellOf(plugin, modules, name, None, Some(platform))).headOption

  private def cellOf(
      plugin: RegisteredPlugin,
      modules: Map[ProjectName, Module],
      name: ProjectName,
      version: Option[ScalaVersion],
      platform: Option[Platform],
  ): Option[BuildError] =
    modules.get(name) match
      case None         => Some(BuildError.PluginGraph(PluginGraphFault.PluginMissingModule(plugin.id, name)))
      case Some(module) =>
        val versionOk  = version.forall(module.versions.all.contains)
        val platformOk = platform.forall(module.platforms.all.contains)
        if versionOk && platformOk then None
        else
          Some(
            BuildError.PluginGraph(
              PluginGraphFault.PluginMissingCell(
                plugin.id,
                module.name,
                version,
                platform,
              )
            )
          )

  private final case class Named(name: ProjectName, defn: ProjectDef)
end Projects

/** [[Projects]] with an organization, repositories, or both already chosen. */
final class Organized private (settings: Organized.Settings):
  def tools(catalog: ToolCatalog): Organized = Organized(settings.copy(tools = catalog))

  /** Replaces the plugin coordinates. A module must also be passed to [[apply]]. */
  def plugins(first: PluginRef | ShipPlugin, rest: (PluginRef | ShipPlugin)*): Organized =
    Organized(settings.copy(pluginSources = (first :: rest.toList).map(PluginRef.normalize)))

  def organization(value: Organization): Organized = Organized(settings.copy(organization = Some(value)))

  def resolvers(first: Resolver, rest: Resolver*): Organized =
    Organized(settings.copy(resolvers = settings.resolvers ++ (first :: rest.toList)))

  def runnerTools(value: RunnerTools): Organized = Organized(settings.copy(runnerTools = value))

  def promote(value: Promote): Organized = Organized(settings.copy(promote = value))

  /** Plain test logs under `.histos/tests`. Off unless a build asks.
    */
  def testLog: Organized = Organized(settings.copy(testLog = true))

  /** CI runs scaladoc beside the suite and fails on a warning. Off unless a build asks.
    */
  def docCheck: Organized = Organized(settings.copy(docCheck = DocCheck.On))

  /** Appends one task the verify section runs. A second call appends. It does not replace the list. */
  def verify(task: Verification): Organized =
    Organized(settings.copy(verify = settings.verify :+ task))

  /** A full `histos verify` cleans before it compiles. [[VerifyClean.Off]] unless a build asks. */
  def verifyClean(clean: VerifyClean): Organized =
    Organized(settings.copy(verifyClean = clean))

  /** Appends one alias. A second call appends. `histos <name>` runs the steps in order in one JVM. */
  def alias(name: histos.plugin.CommandName)(steps: AliasStep*): Organized =
    Organized(settings.copy(aliases = settings.aliases :+ BuildAlias(name, steps.toList)))

  def projectTask(task: ProjectTask): Organized =
    Organized(settings.copy(projectTasks = settings.projectTasks :+ task))

  def projectTasksIn(projection: TaskProjection): Organized =
    Organized(settings.copy(taskProjection = Some(projection)))

  /** Omits selected built-in checks from `verify`. Other enabled defaults stay in order. */
  def withoutVerify(checks: VerifyCheck*): Organized =
    Organized(settings.copy(excludedVerify = settings.excludedVerify ++ checks))

  /** Pin jars to `dependencies.lock`. Omission resolves from the build.
    */
  def locked: Organized =
    Organized(
      settings.copy(resolution = Resolution.Lock, intent = ResolutionIntent.Select(Resolution.Lock))
    )

  /** `histos fmt` formats with the `.scalafmt.conf` at the repository root, and CI checks it. Off unless a build asks.
    */
  def scalafmt: Organized = Organized(settings.copy(formatting = Formatting.Scalafmt(ScalafmtConf.Root)))

  /** `histos fmt` formats with the scalafmt configuration at `conf`, and CI checks it. */
  def scalafmt(conf: RepoPath): Organized =
    Organized(settings.copy(formatting = Formatting.Scalafmt(ScalafmtConf.At(conf))))

  /** `histos scalafix` runs the `.scalafix.conf` at the repository root. Off unless a build asks. */
  def scalafix: Organized = Organized(settings.copy(scalafix = Scalafix.On(ScalafixConf.Root)))

  /** `histos scalafix` runs the scalafix configuration at `conf`. */
  def scalafix(conf: RepoPath): Organized =
    Organized(settings.copy(scalafix = Scalafix.On(ScalafixConf.At(conf))))

  /** Written once. A second call replaces it. */
  def license(value: License): Organized =
    withFacts(settings.facts.copy(license = Some(value)))

  /** Written once. A second call replaces it. */
  def developer(value: Developer): Organized =
    withFacts(settings.facts.copy(developer = Some(value)))

  /** Written once. A second call replaces it. */
  def scm(value: Scm): Organized =
    withFacts(settings.facts.copy(scm = Some(value)))

  /** The description a ship or module may replace. */
  def description(text: PomText): Organized =
    withFacts(settings.facts.copy(description = Some(text)))

  /** The url a ship may replace. */
  def url(value: MetadataUri): Organized =
    withFacts(settings.facts.copy(url = Some(value)))

  def organizationName(value: PomText): Organized =
    withFacts(settings.facts.copy(organizationName = Some(value)))

  def organizationHomepage(value: MetadataUri): Organized =
    withFacts(settings.facts.copy(organizationHomepage = Some(value)))

  def versionScheme(value: VersionScheme): Organized =
    withFacts(settings.facts.copy(versionScheme = Some(value)))

  private def withFacts(value: OrganizationFacts): Organized = Organized(settings.copy(facts = value))

  /** Pins, advisories, and the weekly bump. A second call replaces the policy. */
  def supplyChain(value: SupplyChain): Organized = Organized(settings.copy(supply = value))

  /** CI runs `histos coverage`. Off unless a build asks. A floor on the ask is a flag on the job. */
  def coverage(floors: CoverageFloors = CoverageFloors()): Organized =
    Organized(settings.copy(coverage = CoverageJob.Ask(floors)))

  /** Classes and files `histos coverage` always excludes. A second call replaces the list. This does not change whether
    * CI runs the job.
    */
  def coverageExcludes(value: CoverageExcludes): Organized = Organized(settings.copy(coverageExcludes = value))

  /** Caps every generated job. Omission writes no `timeout-minutes`. A second call replaces the cap. [[ci]] replaces
    * the whole settings value, including this.
    */
  def jobTimeout(value: JobTimeout): Organized =
    ci(settings.ci.copy(timeout = value))

  /** Caps each resource class at `max`. A second call replaces the ceiling. `max` is at least 1. */
  def parallelism(max: Int): Organized =
    Organized(settings.copy(parallelism = Some(max)))

  /** Runners, action pins, secrets, and graph env. A second call replaces the settings. */
  def ci(value: CiSettings): Organized = Organized(settings.copy(ci = value))

  /** How generated workflows install Histos. A second call replaces the choice. Omission is [[CiSetup.Remote]]. */
  def ciSetup(value: CiSetup): Organized = Organized(settings.copy(ciSetup = value))

  /** Replaces the console theme. A second call replaces it. Omission is [[histos.theme.Theme.standard]]. */
  def theme(value: Theme): Organized = Organized(settings.copy(theme = value))

  def apply(defs: ProjectDef*): Either[BuildError, ProjectGraph] =
    Projects.build(settings, Splits.aggregate, CatalogSpec.empty, defs.toList)

  def apply(
      splits: Splits,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    Projects.build(settings, splits, CatalogSpec.empty, defs.toList)

  def apply(
      catalog: CatalogSpec,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    Projects.build(settings, Splits.aggregate, catalog, defs.toList)

  def apply(
      splits: Splits,
      catalog: CatalogSpec,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    Projects.build(settings, splits, catalog, defs.toList)

  def apply(uses: Uses, defs: ProjectDef*): Either[BuildError, ProjectGraph] =
    Projects.build(settings, Splits.aggregate, CatalogSpec.empty, defs.toList, uses)

  def apply(
      uses: Uses,
      splits: Splits,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    Projects.build(settings, splits, CatalogSpec.empty, defs.toList, uses)

  def apply(
      uses: Uses,
      catalog: CatalogSpec,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    Projects.build(settings, Splits.aggregate, catalog, defs.toList, uses)

  def apply(
      uses: Uses,
      splits: Splits,
      catalog: CatalogSpec,
      defs: ProjectDef*
  ): Either[BuildError, ProjectGraph] =
    Projects.build(settings, splits, catalog, defs.toList, uses)
end Organized

object Organized:
  /** Every build-level choice [[Projects]] carries into the graph. */
  private[histos] final case class Settings(
      organization: Option[Organization] = None,
      resolvers: List[Resolver] = Nil,
      tools: ToolCatalog = ToolCatalog.default,
      runnerTools: RunnerTools = RunnerTools.empty,
      facts: OrganizationFacts = OrganizationFacts.empty,
      promote: Promote = Promote.Rebuild,
      testLog: Boolean = false,
      resolution: Resolution = Resolution.Solve,
      docCheck: DocCheck = DocCheck.Off,
      ci: CiSettings = CiSettings.empty,
      supply: SupplyChain = SupplyChain(),
      coverage: CoverageJob = CoverageJob.Off,
      coverageExcludes: CoverageExcludes = CoverageExcludes(),
      formatting: Formatting = Formatting.Off,
      pluginSources: List[PluginRef] = Nil,
      ciSetup: CiSetup = CiSetup.Remote,
      theme: Theme = Theme.standard,
      intent: ResolutionIntent = ResolutionIntent.Inherit,
      verify: List[Verification] = Nil,
      excludedVerify: Set[VerifyCheck] = Set.empty,
      parallelism: Option[Int] = None,
      projectTasks: List[ProjectTask] = Nil,
      taskProjection: Option[TaskProjection] = None,
      aliases: List[BuildAlias] = Nil,
      verifyClean: VerifyClean = VerifyClean.Off,
      scalafix: Scalafix = Scalafix.Off,
  )

  private[histos] val empty: Organized = new Organized(Settings())

  private def apply(settings: Settings): Organized = new Organized(settings)
end Organized
