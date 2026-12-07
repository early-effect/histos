package histos.supply

import histos.cli.{Appearance, Ink, Depth}
import histos.suite.HistosSpec
import histos.theme.Theme

import java.util.concurrent.TimeUnit

import zio.{Clock, durationInt, IO, Ref, ZIO}
import zio.test.*

object DepsUpdateSpec extends HistosSpec:
  private val today = Date.trusted("2026-12-07")

  def spec = suite("deps update")(
    test("a cell keeps every direct, and a later cell keeps its own") {
      val lock  = """
        cell core 3.10.1 jvm
        direct dev.zio zio 2.1.27 binary
        direct dev.zio zio-streams 2.1.27 binary
        direct dev.zio zio-json 1.1.2 binary
        artifact dev.zio zio_3 2.1.27 aaa central
        artifact dev.zio zio-streams_3 2.1.27 bbb central
        artifact dev.zio zio-json_3 1.1.2 ccc central
        artifact dev.zio zio-internal_3 2.1.27 ddd central
        cell other 3.10.1 jvm
        direct com.example foo 1.0.0 java
        artifact com.example foo 1.0.0 eee central
        cell other 3.10.1 jvm
        direct com.example foo 2.0.0 java
        artifact com.example foo 2.0.0 fff central
      """
      val found = Plan.directs(lock)
      val names = found.map(_.coordinate.value)
      assertTrue(
        names == List(
          "dev.zio:zio",
          "dev.zio:zio-streams",
          "dev.zio:zio-json",
          "com.example:foo",
          "com.example:foo",
        ),
        found.map(_.version) == List("2.1.27", "2.1.27", "1.1.2", "1.0.0", "2.0.0"),
        Bump.guard(found.map(lockOf)).isLeft,
      )
    },
    test("the plain report names each status and a scripted answer writes only that literal") {
      val proposal = sample
      val text     = proposal.text
      val offers   = Plan.offers(proposal)
      for
        all  <- Plan.decide(offers, UpdateChoice.ApplyAll)
        none <- Plan.decide(offers, UpdateChoice.DeclineAll)
        some <- Plan.decide(offers, UpdateChoice.Ask(acceptJson))
      yield
        val kept     = Plan.keep(proposal, some)
        val source   = "dep\"dev.zio::zio-json:1.1.2\"\ndep\"dev.zio::zio:2.1.27\"\n"
        val written  = kept.libraries.apply.foldLeft(source)(Plan.rewriteDep)
        val coloured = Plan.show(proposal, Theme.standard, Appearance(Ink.Colour, Depth.Indexed))
        val plain    = Plan.show(proposal, Theme.standard, Appearance.plain)
        assertTrue(
          text.contains("dev.zio:zio 2.1.27 current"),
          text.contains("dev.zio:zio-json 1.1.2 -> 1.1.3 published 2026-11-01"),
          text.contains("com.example:config 4.0.0 -> 5.0.0 major published 2026-10-01"),
          text.contains("com.example:foo 1.0.0 -> 1.2.0 held cooldown published 2026-12-06"),
          text.contains("com.example:bar 1.0.0 -> 1.1.0-RC1 held pre-release published 2026-11-01"),
          text.contains("rocks.earlyeffect:heddle 0.16.0-SNAPSHOT snapshot"),
          text.contains("com.example:baz 1.0.0 unread answered 503"),
          text.contains("actions/setup-node v7.1.0 -> v7.2.0 published 2026-12-01 bbbbbbbb"),
          text.contains("2 updates, 1 current, 3 held, 1 snapshot, 1 unread"),
          all == offers,
          none.isEmpty,
          some.length == 1,
          written.contains("dev.zio::zio-json:1.1.3"),
          written.contains("dev.zio::zio:2.1.27"),
          !written.contains("zio-json:1.1.2"),
          coloured.contains("\u001b["),
          plain == text,
          !plain.contains("\u001b"),
        )
    },
    test("a dropped lookup is retried with backoff, and a 404 is not") {
      val lock          = """
        cell core 3.10.1 jvm
        direct com.example foo 1.0.0 java
        artifact com.example foo 1.0.0 eee central
      """
      val graph         = "dep\"com.example:foo:1.0.0\""
      def run(net: Net) =
        Plan.propose(lock, graph, Map.empty, SupplyChain(), today, false, net)
      for
        calls     <- Ref.make(0)
        start     <- Clock.currentTime(TimeUnit.MILLISECONDS)
        fiber     <- run(scripted(calls, 2, 200)).fork
        _         <- TestClock.adjust(1.second)
        recovered <- fiber.join
        end       <- Clock.currentTime(TimeUnit.MILLISECONDS)
        n         <- calls.get
        busy      <- Ref.make(0)
        fiber503  <- run(statuses(busy, List(503, 200))).fork
        _         <- TestClock.adjust(1.second)
        after503  <- fiber503.join
        n503      <- busy.get
        missing   <- Ref.make(0)
        fiber404  <- run(statuses(missing, List(404))).fork
        _         <- TestClock.adjust(2.seconds)
        unread    <- fiber404.join
        n404      <- missing.get
        down      <- Ref.make(0)
        fiberDown <- run(statuses(down, List(503, 503, 503, 503))).fork
        _         <- TestClock.adjust(2.seconds)
        exhausted <- fiberDown.join
        nDown     <- down.get
      yield assertTrue(
        n == 3,
        end - start >= 600L,
        recovered.text.contains("com.example:foo 1.0.0 current"),
        n503 == 2,
        after503.text.contains("com.example:foo 1.0.0 current"),
        n404 == 1,
        unread.text.contains("com.example:foo 1.0.0 unread answered 404"),
        nDown == 4,
        exhausted.text.contains("com.example:foo 1.0.0 unread answered 503"),
      )
    },
  )

  private def acceptJson(offer: Offer): ZIO[Any, Nothing, Boolean] =
    offer match
      case Offer.Library(bump, _) => ZIO.succeed(bump.from.coordinate.value == "dev.zio:zio-json")
      case Offer.Action(_, _)     => ZIO.succeed(false)

  private def sample: Proposal =
    val rows = List(
      ready("dev.zio", "zio", "2.1.27", Nil),
      ready("dev.zio", "zio-json", "1.1.2", List(release("dev.zio", "zio-json", "1.1.3", "2026-11-01", false))),
      ready("com.example", "config", "4.0.0", List(release("com.example", "config", "5.0.0", "2026-10-01", false))),
      ready("com.example", "foo", "1.0.0", List(release("com.example", "foo", "1.2.0", "2026-12-06", false))),
      ready("com.example", "bar", "1.0.0", List(release("com.example", "bar", "1.1.0-RC1", "2026-11-01", true))),
      ready("rocks.earlyeffect", "heddle", "0.16.0-SNAPSHOT", Nil),
      (direct("com.example", "baz", "1.0.0"), Plan.Fetched.Unread("answered 503")),
    )
    val action = ActionChange(
      "actions/setup-node",
      "v7.1.0",
      "v7.2.0",
      "a" * 40,
      "b" * 40,
      false,
      Date.trusted("2026-12-01"),
    )
    Plan.present(rows, List(Plan.ActionOutcome.Moved(action)), SupplyChain(), today, false)

  private def ready(
      org: String,
      name: String,
      version: String,
      releases: List[Release],
  ): (IndexedDirect, Plan.Fetched) =
    (direct(org, name, version), Plan.Fetched.Ready(releases))

  private def direct(org: String, name: String, version: String): IndexedDirect =
    IndexedDirect(
      Coordinate.trusted(s"$org:$name"),
      version,
      s"${name}_3",
      Purl.trusted(s"pkg:maven/$org/${name}_3@$version"),
      "core",
      false,
    )

  private def release(org: String, name: String, version: String, day: String, pre: Boolean): Release =
    Release(Coordinate.trusted(s"$org:$name"), version, Date.trusted(day), None, pre)

  private def scripted(calls: Ref[Int], failFirst: Int, status: Int): Net =
    new Net:
      def send(
          method: String,
          url: String,
          request: String,
          headers: List[(String, String)],
      ): IO[SupplyFault, Reply] =
        calls
          .updateAndGet(_ + 1)
          .flatMap: n =>
            if n <= failFirst then ZIO.fail(SupplyFault.Lookup("reset"))
            else ZIO.succeed(Reply(status, ""))

  private def statuses(calls: Ref[Int], codes: List[Int]): Net =
    new Net:
      def send(
          method: String,
          url: String,
          request: String,
          headers: List[(String, String)],
      ): IO[SupplyFault, Reply] =
        calls
          .updateAndGet(_ + 1)
          .flatMap: n =>
            ZIO.succeed(Reply(codes.lift(n - 1).getOrElse(500), ""))

  private def lockOf(row: IndexedDirect): LockedDependency =
    LockedDependency(row.coordinate, row.version, row.purl, true, row.testOnly, row.cell)
end DepsUpdateSpec
