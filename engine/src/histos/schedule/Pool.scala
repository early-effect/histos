package histos.schedule

import zio.{Semaphore, Tag, UIO, ULayer, URIO, ZIO, ZLayer}
import zio.stream.ZStream

/** One permit pool. Compile, publish, a forked program, and a test group each take a permit. */
trait Pool:
  def width: Int
  def withPermit[R, E, A](effect: ZIO[R, E, A]): ZIO[R, E, A]
  def stream[R, E, A](underlying: ZStream[R, E, A]): ZStream[R, E, A]

object Pool:
  def make(width: Int): UIO[Pool] =
    val permits = width.max(1)
    Semaphore.make(permits).map(live => Live(permits, live))

  def layer(width: Int): ULayer[Pool] =
    ZLayer.fromZIO(make(width))

  def layer(parallelism: Parallelism): ULayer[Pool] =
    layer(parallelism.width)

  val live: ZLayer[Parallelism, Nothing, Pool] =
    ZLayer.fromZIO(ZIO.serviceWithZIO[Parallelism](parallelism => make(parallelism.width)))

  /** The daemon's pool, when this command is already inside it. A miss opens a pool of `parallelism`. */
  def resident(parallelism: Parallelism)(using Tag[Pool]): URIO[Any, Pool] =
    ZIO
      .environment[Any]
      .flatMap: ambient =>
        ambient.getDynamic[Pool] match
          case Some(found) => ZIO.succeed(found)
          case None        => make(parallelism.width)

  def provide[R, E, A](width: Int)(effect: ZIO[R & Pool, E, A]): ZIO[R, E, A] =
    make(width).flatMap(pool => effect.provideSomeLayer(ZLayer.succeed(pool)))

  private final case class Live(width: Int, permits: Semaphore) extends Pool:
    def withPermit[R, E, A](effect: ZIO[R, E, A]): ZIO[R, E, A] =
      permits.withPermit(effect)

    def stream[R, E, A](underlying: ZStream[R, E, A]): ZStream[R, E, A] =
      ZStream.unwrapScoped:
        permits.withPermitScoped.as(underlying)
  end Live
end Pool
