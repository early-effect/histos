package histos.supply

import histos.suite.HistosSpec
import histos.workspace.Workspace
import histos.Resolution

import zio.{IO, System, Trace, UIO, ZIO}
import zio.test.*

object DepsSnapshotSpec extends HistosSpec:
  def spec =
    val checks = suite("deps snapshot")(
      test("submit reads GH_TOKEN from the fiber environment") {
        ZIO.scoped:
          for
            repo    <- Workspace.work("histos-deps-snapshot")
            _       <- Workspace.writeString(repo.resolve("dependencies.lock"), "artifact org.example lib 1.0\n")
            missing <- DepsSurface
              .snapshot(repo, Resolution.Lock, unused, submit = true)
              .provide(GitRead.live)
              .withSystem(CallerEnv(Map.empty))
            found <- DepsSurface
              .snapshot(repo, Resolution.Lock, unused, submit = true)
              .provide(GitRead.live)
              .withSystem(
                CallerEnv(
                  Map(
                    "GH_TOKEN"          -> "step-token",
                    "GITHUB_REPOSITORY" -> "early-effect/histos",
                    "GITHUB_SHA"        -> "0123456789abcdef0123456789abcdef01234567",
                    "GITHUB_REF"        -> "refs/heads/main",
                    "HISTOS_DRY_RUN"    -> "true",
                  )
                )
              )
          yield assertTrue(
            missing.code == 1,
            missing.text == "GITHUB_TOKEN is not set\n",
            found.code == 0,
            found.text.contains("dry-run POST"),
            found.text.contains("early-effect/histos"),
          )
      }
    )
    checks @@ TestAspect.tag("unit")

  private val unused: Net = new Net:
    def send(method: String, url: String, body: String, headers: List[(String, String)]): IO[SupplyFault, Reply] =
      ZIO.fail(SupplyFault.Lookup("unused"))

  /** Replaces the process environment so a daemon started without `GH_TOKEN` can still see the caller's. */
  final class CallerEnv(caller: Map[String, String]) extends System:
    def env(variable: => String)(using Trace): IO[SecurityException, Option[String]] =
      ZIO.succeed(caller.get(variable))

    def envOrElse(variable: => String, default: => String)(using Trace): IO[SecurityException, String] =
      ZIO.succeed(caller.getOrElse(variable, default))

    def envOrOption(variable: => String, default: => Option[String])(using
        Trace
    ): IO[SecurityException, Option[String]] =
      ZIO.succeed(caller.get(variable).orElse(default))

    def envs(using Trace): IO[SecurityException, Map[String, String]] =
      ZIO.succeed(caller)

    def lineSeparator(using Trace): UIO[String] =
      ZIO.succeed(java.lang.System.lineSeparator())

    def properties(using Trace): IO[Throwable, Map[String, String]] =
      System.SystemLive.properties

    def property(prop: => String)(using Trace): IO[Throwable, Option[String]] =
      System.SystemLive.property(prop)

    def propertyOrElse(prop: => String, default: => String)(using Trace): IO[Throwable, String] =
      System.SystemLive.propertyOrElse(prop, default)

    def propertyOrOption(prop: => String, default: => Option[String])(using Trace): IO[Throwable, Option[String]] =
      System.SystemLive.propertyOrOption(prop, default)
  end CallerEnv
end DepsSnapshotSpec
