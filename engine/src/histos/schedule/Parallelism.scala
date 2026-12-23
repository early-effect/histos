package histos.schedule

import zio.{ULayer, ZLayer}

/** How many units of work may run at once. */
final case class Parallelism(width: Int)

object Parallelism:
  /** One permit per core, lowered when the build names a ceiling. Compile, publish, a forked program, and a test group
    * share that pool.
    */
  def of(max: Option[histos.ParallelismMax]): Parallelism =
    val processors = java.lang.Runtime.getRuntime.availableProcessors.max(1)
    val width      = max.fold(processors)(cap => processors.min(cap.value))
    Parallelism(width)

  def default: Parallelism = of(None)

  val live: ULayer[Parallelism] = ZLayer.succeed(default)
end Parallelism
