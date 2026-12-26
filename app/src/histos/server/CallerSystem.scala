package histos.server

import zio.{IO, System, Trace, UIO, ZIO}

/** The invoking client's environment, with this process's properties. Commands that read `GH_TOKEN` or `GITHUB_SHA` see
  * the step that asked, not the process that first started the daemon.
  */
final class CallerSystem(caller: Map[String, String], live: System) extends System:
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
    live.lineSeparator

  def properties(using Trace): IO[Throwable, Map[String, String]] =
    live.properties

  def property(prop: => String)(using Trace): IO[Throwable, Option[String]] =
    live.property(prop)

  def propertyOrElse(prop: => String, default: => String)(using Trace): IO[Throwable, String] =
    live.propertyOrElse(prop, default)

  def propertyOrOption(prop: => String, default: => Option[String])(using Trace): IO[Throwable, Option[String]] =
    live.propertyOrOption(prop, default)
end CallerSystem

object CallerSystem:
  /** An empty map is a client that sent no environment. The daemon keeps its own. */
  def use[R, E, A](env: Map[String, String])(effect: ZIO[R, E, A]): ZIO[R, E, A] =
    if env.isEmpty then effect
    else ZIO.systemWith(live => ZIO.withSystem(CallerSystem(env, live))(effect))
