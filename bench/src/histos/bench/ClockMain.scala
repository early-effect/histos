package histos.bench

import zio.*

object ClockMain extends ZIOAppDefault:
  def run =
    getArgs.flatMap: args =>
      histos.bench.Clock.run(args.toList).mapError(err => RuntimeException(err.message))
