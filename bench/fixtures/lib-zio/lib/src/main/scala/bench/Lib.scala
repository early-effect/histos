package bench

import zio.*

object Lib:
  def value: UIO[Int] = ZIO.succeed(1)
