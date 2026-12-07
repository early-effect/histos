package histos.supply

import histos.cli.{Appearance, Paint, Part}
import histos.theme.{Role, Theme}
import histos.version.CommitSha
import histos.workflow.{ActionPins, PinScan}
import histos.workspace.{IoFailure, ManagedRoots, Workspace}

import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.time.{Instant, LocalDate, ZoneOffset}

import zio.{Chunk, durationInt, IO, Schedule, UIO, ZIO}

/** A direct dependency plus the published module the Maven index is queried with. */
final case class IndexedDirect(
    coordinate: Coordinate,
    version: String,
    module: String,
    purl: Purl,
    cell: String,
    testOnly: Boolean,
)

final case class ActionChange(
    name: String,
    fromTag: String,
    toTag: String,
    fromSha: String,
    sha: String,
    listed: Boolean,
    published: Date,
)

/** One painted report row. `plain` is the same words with no color. `offer` is a write the person can accept. */
final case class ReportLine(spans: Chunk[Part], plain: String, offer: Option[Offer])

/** A library or action pin `deps update` can write. */
enum Offer:
  case Library(bump: ChosenBump, spans: Chunk[Part])
  case Action(change: ActionChange, spans: Chunk[Part])

  def painted: Chunk[Part] = this match
    case Library(_, spans) => spans
    case Action(_, spans)  => spans
end Offer

/** How `deps update` chooses writes. `--yes` is [[UpdateChoice.ApplyAll]]. A pipe is [[UpdateChoice.DeclineAll]]. */
enum UpdateChoice:
  case ApplyAll
  case DeclineAll
  case Ask(decide: Offer => UIO[Boolean])

final case class Proposal(
    text: String,
    lines: List[ReportLine],
    libraries: BumpPlan,
    actions: List[ActionChange],
)

/** Release indexes and the file edits a plan applies. */
object Plan:
  def directs(lock: String): List[IndexedDirect] =
    val lines = lock.split('\n').toList.map(_.trim).filter(_.nonEmpty)
    lines
      .foldLeft((false, "jvm", List.empty[Wait], List.empty[IndexedDirect])):
        case ((_, _, _, rows), line) if line.startsWith("cell ") =>
          (false, line.split(" ").lift(1).getOrElse("jvm"), Nil, rows)
        case ((_, cell, _, rows), line) if line == "test" || line.startsWith("test ") =>
          (true, line.split(" ").lift(1).getOrElse(cell), Nil, rows)
        case ((testOnly, cell, waiting, rows), line) if line.startsWith("direct ") =>
          val parts = line.split(" ").toList
          parts match
            case _ :: org :: name :: version :: _ =>
              (testOnly, cell, waiting :+ Wait(org, name, version), rows)
            case _ =>
              (testOnly, cell, waiting, rows)
        case ((testOnly, cell, waiting, rows), line) if line.startsWith("artifact ") =>
          val (next, added) = attach(testOnly, cell, waiting, line)
          (testOnly, cell, next, rows ++ added)
        case (state, _) => state
      ._4

  /** A lock direct the graph names as a root `dep"..."` literal. A `.module` member is not one. */
  def roots(lock: String, graph: String): List[IndexedDirect] =
    directs(lock).filter(row => literal(graph, row))

  /** Recent versions of one artifact, newest first. `search.maven.org` accepts the HTTP/1.1 handshake `Client.request`
    * sends and then writes no bytes. Central answers, and `sort=v+desc` is the newest page: the unsorted page is old
    * versions. The batch query does not return this list.
    */
  def mavenUrl(group: String, artifact: String): String =
    val query = URLEncoder.encode(s"""g:"$group" AND a:"$artifact"""", StandardCharsets.UTF_8)
    s"https://central.sonatype.com/solrsearch/select?q=$query&rows=50&wt=json&core=gav&sort=v+desc"

  /** One query for the newest release of each artifact. An `OR` of these clauses returns `latestVersion`, not the
    * version list `mavenUrl` returns.
    */
  def indexUrl(modules: List[(String, String)]): String =
    val clauses = modules.map((group, artifact) => s"""(g:"$group" AND a:"$artifact")""").mkString(" OR ")
    val query   = URLEncoder.encode(clauses, StandardCharsets.UTF_8)
    s"https://central.sonatype.com/solrsearch/select?q=$query&rows=${modules.length}&wt=json"

  def releases(coordinate: Coordinate, body: String, security: Map[String, AdvisoryId]): List[Release] =
    Scan
      .strings(body, "v")
      .zip(Scan.longs(body, "timestamp"))
      .map: (version, stamp) =>
        val day = Instant.ofEpochMilli(stamp).atZone(ZoneOffset.UTC).toLocalDate.toString
        Release(
          coordinate,
          version,
          Date.trusted(day),
          security.get(version),
          version.exists(char => char == '-' || char == '+'),
        )

  def tags(body: String): List[(String, String)] =
    Scan
      .strings(body, "name")
      .zip(Scan.strings(body, "sha"))
      .filter: (name, sha) =>
        semver(name) && sha.length == 40

  def commitDay(body: String): Option[Date] =
    Scan.strings(body, "date").headOption.flatMap(dayOf)

  /** Release days keyed by tag. One releases document, not a commit request per tag. */
  def releaseDays(body: String): Map[String, Date] =
    Scan
      .strings(body, "tag_name")
      .zip(Scan.strings(body, "published_at"))
      .flatMap((tag, raw) => dayOf(raw).map(tag -> _))
      .toMap

  private def dayOf(raw: String): Option[Date] =
    val day = raw.take(10)
    if day.length == 10 && day.charAt(4) == '-' && day.charAt(7) == '-' then Some(Date.trusted(day)) else None

  /** Fixed versions named by an OSV batch body, keyed by the purl they follow. */
  def fixedByPurl(body: String): Map[String, List[(String, String)]] =
    val ids   = Scan.strings(body, "id").filter(_.startsWith("GHSA-"))
    val purls = Scan.strings(body, "purl")
    val fixed = Scan.strings(body, "fixed")
    val id    = ids.headOption.getOrElse("")
    purls.map(purl => purl -> fixed.map(version => (id, version))).toMap

  def propose(
      lock: String,
      graph: String,
      catalog: Map[String, (String, String)],
      policy: SupplyChain,
      today: Date,
      security: Boolean,
      net: Net,
  ): IO[SupplyFault, Proposal] =
    val found = roots(lock, graph)
    for
      _ <- ZIO.fromEither(Bump.guard(found.map(locked)))
      rows = found.distinctBy(_.coordinate.value)
      both <- lookups(rows, policy, today, security, net).zipPar(actionLookups(catalog, policy, today, net))
    yield present(rows.zip(both._1), both._2, policy, today, security)

  /** The plain report. A terminal paints [[show]] from the same lines. */
  def textOf(lines: List[ReportLine]): String =
    ("deps plan" :: lines.map(_.plain)).mkString("\n") + "\n"

  /** The report in `appearance`. Plain ink is [[textOf]]. */
  def show(proposal: Proposal, theme: Theme, appearance: Appearance): String =
    val head = Chunk(Chunk[Part](Part.Plain("deps plan")))
    val body = Chunk.fromIterable(proposal.lines.map(_.spans))
    Paint.paintLines(head ++ body, theme, appearance) + "\n"

  def offers(proposal: Proposal): List[Offer] =
    proposal.lines.flatMap(_.offer)

  /** The accepted offers, in report order. [[UpdateChoice.ApplyAll]] and [[UpdateChoice.DeclineAll]] do not ask. */
  def decide(offers: List[Offer], choice: UpdateChoice): UIO[List[Offer]] =
    choice match
      case UpdateChoice.ApplyAll   => ZIO.succeed(offers)
      case UpdateChoice.DeclineAll => ZIO.succeed(Nil)
      case UpdateChoice.Ask(ask)   => ZIO.filter(offers)(ask)

  /** A proposal whose writes are `taken`. Listed majors stay listed and are not written. */
  def keep(proposal: Proposal, taken: List[Offer]): Proposal =
    val libraries = taken.collect { case Offer.Library(bump, _) => bump.from.coordinate }.toSet
    val actions   = taken.collect { case Offer.Action(change, _) => change.name }.toSet
    proposal.copy(
      libraries = proposal.libraries
        .copy(apply = proposal.libraries.apply.filter(bump => libraries.contains(bump.from.coordinate))),
      actions = proposal.actions.filter(change => change.listed || actions.contains(change.name)),
    )

  def offerName(offer: Offer): String =
    offer match
      case Offer.Library(bump, _)  => bump.from.coordinate.value
      case Offer.Action(change, _) => change.name

  /** Writes `histos.scala`, then each workflow file the plan changes, and names each from `root`. */
  def write(
      root: Path,
      proposal: Proposal,
      histos: String,
      workflows: List[(Path, String)],
  ): IO[IoFailure, List[String]] =
    val edits =
      (root.resolve("histos.scala"), histos, proposal.libraries.apply.foldLeft(histos)(rewriteDep)) ::
        workflows.map((path, text) => (path, text, proposal.actions.filterNot(_.listed).foldLeft(text)(rewriteAction)))
    ZIO.foreach(edits.filter((_, before, after) => before != after)): (path, _, after) =>
      Workspace.writeString(path, after).as(root.relativize(path).toString)

  /** Workflows, composite actions, and the action pin catalog under `root`. */
  def workflowFiles(root: Path): IO[IoFailure, List[Path]] =
    val pins = root.resolve("engine").resolve("src").resolve("histos").resolve("workflow").resolve("ActionPins.scala")
    for
      workflows <- PinScan.files(root)
      managed   <- ManagedRoots.project(root, Set(pins), Set.empty)
      catalog   <- ZIO.fromEither(managed.at(pins))
      present   <- catalog.stat
    yield workflows ++ Option.when(present.exists(_.attributes.isRegularFile))(pins).toList

  def rewriteDep(source: String, bump: ChosenBump): String =
    val parts = bump.from.coordinate.value.split(":", 2)
    parts match
      case Array(group, name) =>
        source
          .replace(s"$group::$name:${bump.from.version}", s"$group::$name:${bump.to.version}")
          .replace(s"$group:$name:${bump.from.version}", s"$group:$name:${bump.to.version}")
      case _ => source

  def rewriteAction(source: String, change: ActionChange): String =
    source
      .replace(s"${change.name}@${change.fromSha}", s"${change.name}@${change.sha}")
      .replace(s"# ${change.fromTag}", s"# ${change.toTag}")
      .replace(s""""${change.fromSha}", "${change.fromTag}"""", s""""${change.sha}", "${change.toTag}"""")

  /** `:::` then `::` then `:`. A shorter revision is not a match for a longer one. */
  private def literal(graph: String, row: IndexedDirect): Boolean =
    val org  = row.coordinate.value.takeWhile(_ != ':')
    val name = row.coordinate.value.drop(org.length + 1)
    List(s"$org:::$name:${row.version}", s"$org::$name:${row.version}", s"$org:$name:${row.version}")
      .exists(spell => occurs(graph, spell))

  private def occurs(graph: String, spell: String): Boolean =
    def loop(from: Int): Boolean =
      val at = graph.indexOf(spell, from)
      if at < 0 then false
      else
        val end = at + spell.length
        if end == graph.length || !revisionContinues(graph.charAt(end)) then true
        else loop(at + 1)
    loop(0)

  private def revisionContinues(char: Char): Boolean =
    char.isLetterOrDigit || char == '.' || char == '-' || char == '+'

  private[histos] enum Fetched:
    case Ready(releases: List[Release])
    case Unread(detail: String)

  private[histos] enum ActionOutcome:
    case Moved(change: ActionChange)
    case Unread(name: String, detail: String)
    case Still

  private final case class Wait(org: String, name: String, version: String)

  private[histos] def present(
      rows: List[(IndexedDirect, Fetched)],
      actions: List[ActionOutcome],
      policy: SupplyChain,
      today: Date,
      security: Boolean,
  ): Proposal =
    val libraries = rows.map: (row, fetched) =>
      val status = fetched match
        case Fetched.Unread(detail)  => LibraryStatus.Unread(row.version, detail)
        case Fetched.Ready(releases) =>
          Bump.regard(locked(row), releases, policy.updates.versions, today, security, policy.transitive)
      (row, status)
    val lines = libraries.map((row, status) => libraryLine(row.coordinate.value, status)) ++
      actions.flatMap(actionLine) :+ tally(libraries.map(_._2), actions)
    val apply   = libraries.collect { case (_, LibraryStatus.Update(_, _, _, bump)) => bump }
    val listed  = libraries.collect { case (_, LibraryStatus.Major(_, _, _, bump)) => bump }
    val changes = actions.collect { case ActionOutcome.Moved(change) => change }
    Proposal(textOf(lines), lines, BumpPlan(apply, listed), changes)

  private def libraryLine(coordinate: String, status: LibraryStatus): ReportLine =
    status match
      case LibraryStatus.Current(version) =>
        marked(s"$coordinate $version ", "current", "", Role.Unchanged, None)
      case LibraryStatus.Update(from, to, published, bump) =>
        val tail = s" published ${published.value}"
        val line = marked(s"$coordinate $from ", s"-> $to", tail, Role.Warn, None)
        line.copy(offer = Some(Offer.Library(bump, line.spans)))
      case LibraryStatus.Major(from, to, published, _) =>
        marked(
          s"$coordinate $from -> $to ",
          "major",
          s" published ${published.value}",
          Role.Pulse,
          None,
        )
      case LibraryStatus.Held(from, to, published, reason) =>
        val why = reason match
          case Hold.Cooldown   => "cooldown"
          case Hold.PreRelease => "pre-release"
        marked(
          s"$coordinate $from -> $to ",
          s"held $why",
          s" published ${published.value}",
          Role.Pulse,
          None,
        )
      case LibraryStatus.Snapshot(version) =>
        marked(s"$coordinate $version ", "snapshot", "", Role.Unmatched, None)
      case LibraryStatus.Unread(version, detail) =>
        marked(s"$coordinate $version ", "unread", s" $detail", Role.Error, None)

  private def actionLine(outcome: ActionOutcome): Option[ReportLine] =
    outcome match
      case ActionOutcome.Still                => None
      case ActionOutcome.Unread(name, detail) =>
        Some(marked(s"$name ", "unread", s" $detail", Role.Error, None))
      case ActionOutcome.Moved(change) if change.listed =>
        Some(
          marked(
            s"${change.name} ${change.fromTag} -> ${change.toTag} ",
            "major",
            s" published ${change.published.value} ${change.sha.take(8)}",
            Role.Pulse,
            None,
          )
        )
      case ActionOutcome.Moved(change) =>
        val line = marked(
          s"${change.name} ${change.fromTag} ",
          s"-> ${change.toTag}",
          s" published ${change.published.value} ${change.sha.take(8)}",
          Role.Warn,
          None,
        )
        Some(line.copy(offer = Some(Offer.Action(change, line.spans))))

  private def tally(libraries: List[LibraryStatus], actions: List[ActionOutcome]): ReportLine =
    val updates = libraries.count {
      case LibraryStatus.Update(_, _, _, _) => true
      case _                                => false
    } + actions.count {
      case ActionOutcome.Moved(change) if !change.listed => true
      case _                                             => false
    }
    val current = libraries.count {
      case LibraryStatus.Current(_) => true
      case _                        => false
    }
    val held = libraries.count {
      case LibraryStatus.Major(_, _, _, _) | LibraryStatus.Held(_, _, _, _) => true
      case _                                                                => false
    } + actions.count {
      case ActionOutcome.Moved(change) if change.listed => true
      case _                                            => false
    }
    val snapshots = libraries.count {
      case LibraryStatus.Snapshot(_) => true
      case _                         => false
    }
    val unread = libraries.count {
      case LibraryStatus.Unread(_, _) => true
      case _                          => false
    } + actions.count {
      case ActionOutcome.Unread(_, _) => true
      case _                          => false
    }
    val text =
      s"${count(updates, "update", "updates")}, $current current, ${count(held, "held", "held")}, ${count(snapshots, "snapshot", "snapshots")}, ${count(unread, "unread", "unread")}"
    if unread > 0 then marked("", text, "", Role.TallyBad, None)
    else if updates == 0 then marked("", text, "", Role.TallyOk, None)
    else
      val head = count(updates, "update", "updates")
      val rest = text.drop(head.length)
      marked("", head, rest, Role.Warn, None)

  private def count(value: Int, one: String, many: String): String =
    if value == 1 then s"$value $one" else s"$value $many"

  private def marked(prefix: String, mark: String, suffix: String, role: Role, offer: Option[Offer]): ReportLine =
    val spans =
      if prefix.isEmpty && suffix.isEmpty then Chunk(Part.Mark(mark, role))
      else if prefix.isEmpty then Chunk(Part.Mark(mark, role), Part.Plain(suffix))
      else Chunk(Part.Plain(prefix), Part.Mark(mark, role), Part.Plain(suffix))
    ReportLine(spans, Part.text(spans), offer)

  private def locked(row: IndexedDirect): LockedDependency =
    LockedDependency(row.coordinate, row.version, row.purl, true, row.testOnly, row.cell)

  private def attach(
      testOnly: Boolean,
      cell: String,
      waiting: List[Wait],
      line: String,
  ): (List[Wait], List[IndexedDirect]) =
    val parts = line.split(" ").toList
    parts match
      case _ :: org :: module :: version :: _ =>
        waiting.zipWithIndex.find { case (wait, _) =>
          wait.org == org && wait.version == version && moduleFits(wait.name, module)
        } match
          case None =>
            (waiting, Nil)
          case Some((wait, index)) =>
            val row = IndexedDirect(
              Coordinate.trusted(s"${wait.org}:${wait.name}"),
              wait.version,
              module,
              Purl.trusted(s"pkg:maven/$org/$module@$version"),
              cell,
              testOnly,
            )
            (waiting.patch(index, Nil, 1), List(row))
      case _ => (waiting, Nil)

  /** The published module is the direct name, or that name plus a Scala binary suffix. */
  private def moduleFits(name: String, module: String): Boolean =
    module == name || module.startsWith(name + "_")

  private def fetchMaven(row: IndexedDirect, security: Boolean, net: Net): UIO[Fetched] =
    val group = row.coordinate.value.takeWhile(_ != ':')
    get(net, mavenUrl(group, row.module)).foldZIO(
      fault => ZIO.succeed(Fetched.Unread(fault.message)),
      reply =>
        if reply.status != 200 then ZIO.succeed(Fetched.Unread(s"answered ${reply.status}"))
        else if !security then ZIO.succeed(Fetched.Ready(releases(row.coordinate, reply.body, Map.empty)))
        else
          advisoryMarks(row, net).fold(
            fault => Fetched.Unread(fault.message),
            marks => Fetched.Ready(releases(row.coordinate, reply.body, marks)),
          ),
    )

  private def advisoryMarks(row: IndexedDirect, net: Net): IO[SupplyFault, Map[String, AdvisoryId]] =
    val payload = s"""{"queries":[{"package":{"purl":"${row.purl.value}"}}]}"""
    get(net, "https://api.osv.dev/v1/querybatch", "POST", payload).flatMap: reply =>
      if reply.status != 200 then ZIO.fail(SupplyFault.Lookup(s"answered ${reply.status}"))
      else
        ZIO.succeed(
          fixedByPurl(reply.body)
            .getOrElse(row.purl.value, Nil)
            .flatMap: (id, version) =>
              if AdvisoryId.from(id).isRight then Some(version -> AdvisoryId.trusted(id)) else None
            .toMap
        )

  private def fetchAction(
      name: String,
      pin: (String, String),
      policy: SupplyChain,
      today: Date,
      net: Net,
  ): UIO[ActionOutcome] =
    val (sha, tag) = pin
    val owner      = name.split("/").take(2).mkString("/")
    val tagsUrl    = s"https://api.github.com/repos/$owner/tags?per_page=30"
    val daysUrl    = s"https://api.github.com/repos/$owner/releases?per_page=30"
    get(net, tagsUrl)
      .zipPar(get(net, daysUrl))
      .foldZIO(
        fault => ZIO.succeed(ActionOutcome.Unread(name, fault.message)),
        (listed, released) =>
          if listed.status != 200 then ZIO.succeed(ActionOutcome.Unread(name, s"answered ${listed.status}"))
          else if released.status != 200 && released.status != 404 then
            ZIO.succeed(ActionOutcome.Unread(name, s"answered ${released.status}"))
          else
            val days  = if released.status == 200 then releaseDays(released.body) else Map.empty
            val dated = tags(listed.body).flatMap: (tagName, tagSha) =>
              CommitSha.from(tagSha).toOption.flatMap(commit => days.get(tagName).map(Dated(tagName, commit, _)))
            ZIO.succeed(chosen(name, tag, sha, dated, policy, today)),
      )

  private final case class Dated(tag: String, sha: CommitSha, published: Date)

  private def chosen(
      name: String,
      tag: String,
      sha: String,
      dated: List[Dated],
      policy: SupplyChain,
      today: Date,
  ): ActionOutcome =
    chooseAction(name, tag, sha, dated, policy, today).filter(change => CommitSha.from(change.sha).isRight) match
      case Some(change) => ActionOutcome.Moved(change)
      case None         => ActionOutcome.Still

  private def chooseAction(
      name: String,
      currentTag: String,
      currentSha: String,
      dated: List[Dated],
      policy: SupplyChain,
      today: Date,
  ): Option[ActionChange] =
    val coordinate = Coordinate.trusted(s"act:${name.replace('/', '-')}")
    val locked     = LockedDependency(
      coordinate,
      strip(currentTag),
      Purl.trusted(s"pkg:github/$name@$currentTag"),
      true,
      false,
      "jvm",
    )
    val releases = dated.map: item =>
      Release(coordinate, strip(item.tag), item.published, None, item.tag.contains("-"))
    Bump
      .choose(List(locked), releases, policy.updates.versions, today, false, TransitiveFix.ParentOnly)
      .toOption
      .flatMap: plan =>
        val chosen =
          plan.apply.headOption.map(bump => (bump, false)).orElse(plan.listed.headOption.map(bump => (bump, true)))
        chosen.map: (bump, listed) =>
          val nextTag = dated.find(item => strip(item.tag) == bump.to.version).fold(currentTag)(_.tag)
          val nextSha = dated.find(_.tag == nextTag).fold(currentSha)(_.sha.value)
          ActionChange(name, currentTag, nextTag, currentSha, nextSha, listed, bump.to.published)

  private def strip(tag: String): String =
    if tag.startsWith("v") then tag.drop(1) else tag

  private def semver(tag: String): Boolean =
    val core = strip(tag).takeWhile(char => char.isDigit || char == '.')
    core.count(_ == '.') >= 1

  /** Three more tries after the first. The waits are 200ms, 400ms, then 800ms. */
  private val lookupRetry =
    Schedule.exponential(200.millis) && Schedule.recurs(3)

  private val lookupParallelism = 8

  /** How many artifacts one index query names. Past this, the query string gets long and the page can drop a row. */
  private val indexPage = 25

  private def lookups(
      rows: List[IndexedDirect],
      policy: SupplyChain,
      today: Date,
      security: Boolean,
      net: Net,
  ): UIO[List[Fetched]] =
    if security then ZIO.foreachPar(rows)(row => fetchMaven(row, security, net)).withParallelism(lookupParallelism)
    else fetchIndexed(rows, policy, today, net)

  /** One page names the newest release of every root. A newest release the policy will not take is the only row that
    * then reads its version list, so an older allowed release is still offered.
    */
  private def fetchIndexed(
      rows: List[IndexedDirect],
      policy: SupplyChain,
      today: Date,
      net: Net,
  ): UIO[List[Fetched]] =
    val live = rows.filterNot(row => row.version.endsWith("-SNAPSHOT"))
    if live.isEmpty then ZIO.succeed(rows.map(_ => Fetched.Ready(Nil)))
    else
      ZIO
        .foreachPar(live.grouped(indexPage).toList)(chunk => fetchChunk(chunk, policy, today, net))
        .withParallelism(lookupParallelism)
        .map(_.flatten)
        .map: fetched =>
          val byModule = live.zip(fetched).map((row, item) => moduleKey(row) -> item).toMap
          rows.map: row =>
            if row.version.endsWith("-SNAPSHOT") then Fetched.Ready(Nil)
            else byModule.getOrElse(moduleKey(row), Fetched.Unread("not in the index"))

  private def fetchChunk(
      rows: List[IndexedDirect],
      policy: SupplyChain,
      today: Date,
      net: Net,
  ): UIO[List[Fetched]] =
    val modules = rows.map(row => (groupOf(row), row.module))
    get(net, indexUrl(modules)).foldZIO(
      fault => ZIO.succeed(rows.map(_ => Fetched.Unread(fault.message))),
      reply =>
        if reply.status != 200 then ZIO.succeed(rows.map(_ => Fetched.Unread(s"answered ${reply.status}")))
        else
          val found = latests(reply.body)
          ZIO
            .foreachPar(rows)(row => fromLatest(row, found.get(moduleKey(row)), policy, today, net))
            .withParallelism(lookupParallelism),
    )

  private def fromLatest(
      row: IndexedDirect,
      latest: Option[Latest],
      policy: SupplyChain,
      today: Date,
      net: Net,
  ): UIO[Fetched] =
    latest match
      case None        => ZIO.succeed(Fetched.Unread("not in the index"))
      case Some(found) =>
        val one  = List(releaseOf(row, found))
        val held = Bump.regard(locked(row), one, policy.updates.versions, today, false, policy.transitive) match
          case LibraryStatus.Held(_, _, _, _) => true
          case _                              => false
        if !held then ZIO.succeed(Fetched.Ready(one))
        else
          get(net, mavenUrl(groupOf(row), row.module)).foldZIO(
            _ => ZIO.succeed(Fetched.Ready(one)),
            reply =>
              if reply.status != 200 then ZIO.succeed(Fetched.Ready(one))
              else
                val parsed = releases(row.coordinate, reply.body, Map.empty)
                ZIO.succeed(Fetched.Ready(if parsed.isEmpty then one else parsed)),
          )

  private def groupOf(row: IndexedDirect): String =
    row.coordinate.value.takeWhile(_ != ':')

  private def moduleKey(row: IndexedDirect): String =
    s"${groupOf(row)}:${row.module}"

  private final case class Latest(version: String, published: Date)

  /** Newest release of each `group:artifact` the batch page named. */
  private def latests(body: String): Map[String, Latest] =
    val groups   = Scan.strings(body, "g")
    val arts     = Scan.strings(body, "a")
    val versions = Scan.strings(body, "latestVersion")
    val stamps   = Scan.longs(body, "timestamp")
    groups
      .zip(arts)
      .zip(versions)
      .zip(stamps)
      .map { case (((group, artifact), version), stamp) =>
        val day = Instant.ofEpochMilli(stamp).atZone(ZoneOffset.UTC).toLocalDate.toString
        s"$group:$artifact" -> Latest(version, Date.trusted(day))
      }
      .toMap

  private def releaseOf(row: IndexedDirect, latest: Latest): Release =
    Release(
      row.coordinate,
      latest.version,
      latest.published,
      None,
      latest.version.exists(char => char == '-' || char == '+'),
    )

  private def actionLookups(
      catalog: Map[String, (String, String)],
      policy: SupplyChain,
      today: Date,
      net: Net,
  ): UIO[List[ActionOutcome]] =
    ZIO
      .foreachPar(catalog.toList): (name, pin) =>
        fetchAction(name, pin, policy, today, net)
      .withParallelism(lookupParallelism)

  private def get(
      net: Net,
      url: String,
      method: String = "GET",
      body: String = "",
  ): IO[SupplyFault, Reply] =
    exchange(net, url, method, body).retry(lookupRetry)

  private def exchange(
      net: Net,
      url: String,
      method: String,
      body: String,
  ): IO[SupplyFault, Reply] =
    net
      .send(method, url, body, Nil)
      .mapError(fault => SupplyFault.Lookup(fault.message))
      .flatMap: reply =>
        if transient(reply.status) then ZIO.fail(SupplyFault.Lookup(s"answered ${reply.status}"))
        else ZIO.succeed(reply)

  /** A timeout, a rate limit, or a server failure. A 404 is the index answering. */
  private def transient(status: Int): Boolean =
    status == 408 || status == 429 || status >= 500

  def catalog(extra: Map[histos.plugin.ActionName, histos.plugin.ActionPin]): Map[String, (String, String)] =
    ActionPins.catalog(extra).map((name, pin) => name -> (pin.sha.value, pin.tag))
end Plan
