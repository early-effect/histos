package histos.client

import histos.server.Call
import histos.testrun.{SuitePattern, TagName, TestFilter, TestMode, TestTerm}
import histos.{PlatformSelection, ProjectName, ScalaSelection, TestSelection, TestTargets, TextList}

import zio.json.*

/** `test` and `preview test` flags. */
private[client] object BatchTest:
  def parse(args: List[String], preview: Boolean): Either[String, Call] =
    split(args).flatMap: parts =>
      for
        names    <- BatchWords.projects(parts.projects)
        patterns <- suitePatterns(parts.patterns.distinct)
        affected <- choice(parts.affected)
        _        <-
          if parts.suite.isDefined && names.nonEmpty then Left("test --suite cannot be combined with named projects")
          else Right(())
        selection = select(names, parts.suite, affected, parts.platforms, parts.versions)
      yield
        if preview then Call.PreviewTest(selection, patterns, parts.mode, parts.filter)
        else Call.Test(selection, patterns, parts.mode, parts.filter)

  private enum Affected:
    case Unset
    case NoneSelected
    case Everything
    case Only(modules: List[ProjectName])

  private final case class Parts(
      projects: List[String],
      affected: Option[String],
      mode: TestMode,
      patterns: List[String],
      filter: TestFilter,
      platforms: PlatformSelection,
      suite: Option[List[ProjectName]],
      versions: ScalaSelection,
  )

  private def split(args: List[String]): Either[String, Parts] =
    def loop(rest: List[String], parts: Parts): Either[String, Parts] = rest match
      case Nil               => Right(parts)
      case "--quick" :: tail =>
        if parts.mode == TestMode.Quick then Left("test --quick is already set")
        else loop(tail, parts.copy(mode = TestMode.Quick))
      case "--scala" :: Nil           => Left("--scala needs a Scala version")
      case "--scala" :: value :: tail =>
        ScalaSelection
          .from(List(value))
          .left
          .map(_.message)
          .flatMap(selected => loop(tail, parts.copy(versions = ScalaSelection.union(parts.versions, selected))))
      case "--platform" :: Nil           => Left("--platform needs a platform")
      case "--platform" :: value :: tail =>
        PlatformSelection
          .from(List(value))
          .left
          .map(_.message)
          .flatMap: selected =>
            val combined = (parts.platforms, selected) match
              case (PlatformSelection.All, chosen)                              => chosen
              case (PlatformSelection.Only(have), PlatformSelection.Only(more)) =>
                PlatformSelection.only(have.first, (have.rest ++ more.all)*)
              case (PlatformSelection.Only(_), PlatformSelection.All) => PlatformSelection.All
            loop(tail, parts.copy(platforms = combined))
      case "--only" :: Nil                                 => Left("test --only needs a pattern")
      case "--only" :: value :: _ if value.startsWith("-") => Left("test --only needs a pattern")
      case "--only" :: value :: tail                       =>
        TextList
          .parse(List(value))
          .left
          .map(error => histos.SelectionError.Text(error).message)
          .flatMap(entries => loop(tail, parts.copy(patterns = (parts.patterns ++ entries).distinct)))
      case "--affected" :: Nil                                 => Left("test --affected needs a JSON list")
      case "--affected" :: value :: _ if value.startsWith("-") => Left("test --affected needs a JSON list")
      case "--affected" :: value :: tail                       =>
        if parts.affected.isDefined then Left("test --affected is already set")
        else loop(tail, parts.copy(affected = Some(value)))
      case "--suite" :: Nil           => Left("test --suite needs a JSON list")
      case "--suite" :: value :: tail =>
        if parts.suite.isDefined then Left("test --suite is already set")
        else
          value
            .fromJson[List[String]]
            .left
            .map(_ => "suite is a JSON list of module names")
            .flatMap(BatchWords.names)
            .flatMap(found => loop(tail, parts.copy(suite = Some(found))))
      case "--test" :: Nil           => Left("test --test needs a term")
      case "--test" :: value :: tail =>
        textValues(value)(TestTerm.from(_).left.map(_.message)).flatMap: entries =>
          loop(tail, parts.copy(filter = parts.filter.copy(tests = (parts.filter.tests ++ entries).distinct)))
      case "--tag" :: Nil           => Left("test --tag needs a name")
      case "--tag" :: value :: tail =>
        textValues(value)(TagName.from(_).left.map(_.message)).flatMap: entries =>
          loop(tail, parts.copy(filter = parts.filter.copy(tags = (parts.filter.tags ++ entries).distinct)))
      case "--ignore-tag" :: Nil           => Left("test --ignore-tag needs a name")
      case "--ignore-tag" :: value :: tail =>
        textValues(value)(TagName.from(_).left.map(_.message)).flatMap: entries =>
          loop(
            tail,
            parts.copy(filter = parts.filter.copy(ignoredTags = (parts.filter.ignoredTags ++ entries).distinct)),
          )
      case flag :: _ if flag.startsWith("-") => Left(s"'$flag' is not a flag this command takes")
      case token :: tail                     => loop(tail, parts.copy(projects = parts.projects :+ token))
    loop(args, Parts(Nil, None, TestMode.Run, Nil, TestFilter.empty, PlatformSelection.All, None, ScalaSelection.All))

  private def textValues[A](value: String)(parse: String => Either[String, A]): Either[String, List[A]] =
    TextList
      .parse(List(value))
      .left
      .map(error => histos.SelectionError.Text(error).message)
      .flatMap: entries =>
        entries.foldLeft[Either[String, List[A]]](Right(Nil)): (acc, raw) =>
          for
            found <- acc
            next  <- parse(raw)
          yield found :+ next

  private def suitePatterns(raw: List[String]): Either[String, List[SuitePattern]] =
    raw.foldLeft[Either[String, List[SuitePattern]]](Right(Nil)): (acc, token) =>
      for
        have <- acc
        next <- SuitePattern.from(token).left.map(_.message)
      yield have :+ next

  private def choice(raw: Option[String]): Either[String, Affected] =
    raw match
      case None       => Right(Affected.Unset)
      case Some(text) =>
        text
          .fromJson[List[String]]
          .left
          .map(_ => "affected is a JSON list of module names")
          .flatMap:
            case Nil                            => Right(Affected.NoneSelected)
            case found if found.contains("all") => Right(Affected.Everything)
            case found                          => BatchWords.names(found).map(Affected.Only(_))

  private def select(
      projects: List[ProjectName],
      suite: Option[List[ProjectName]],
      affected: Affected,
      platforms: PlatformSelection,
      versions: ScalaSelection,
  ): TestSelection =
    val targets = projects match
      case Nil           => TestTargets.All
      case first :: rest => TestTargets.Named(first, rest)
    def applyChoice(base: TestTargets, choice: Affected): TestSelection = choice match
      case Affected.Unset | Affected.Everything => TestSelection(base, platforms, scala = versions)
      case Affected.NoneSelected                => TestSelection(base, platforms, Some(Nil), versions)
      case Affected.Only(modules)               => TestSelection(base, platforms, Some(modules), versions)
    suite match
      case None           => applyChoice(targets, affected)
      case Some(eligible) =>
        targets match
          case TestTargets.All               => applyChoice(TestTargets.Filtered(eligible), affected)
          case TestTargets.Filtered(modules) =>
            applyChoice(TestTargets.Filtered(modules.filter(eligible.contains)), affected)
          case TestTargets.Named(_, _) =>
            val selected = applyChoice(targets, affected)
            selected.copy(affected = Some(eligible.filter(name => selected.affected.forall(_.contains(name)))))
end BatchTest
