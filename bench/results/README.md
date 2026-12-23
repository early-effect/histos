# Bench results

The North Star is the proof in AGENTS.md: the same graph built with sbt, zipx, and Histos. Histos has to be faster where a change should not rebuild the world. Cold may tie.

Skip honesty is a correctness law. The required `verify` job runs both `./histos test --platform jvm --tag unit` and `./histos test --platform jvm --tag integration` in full mode and fails if either group runs no passing test. The unit gate checks that a warm compile reuses its product without starting a compiler. The integration gate checks that a JVM API edit rebuilds its consumer, leaves unrelated work alone, and reruns only the affected suite in quick mode. The benchmark records rebuilds and elapsed time separately from those gates.

Wall clock is a benchmark. `histos run bench -- --once` records one sample. `histos run bench` records the median of three. `histos run bench -- --sbt` also times raw sbt 2 and sbt 2 with zipx. Process start is included.

Histos is clocked on two separate gates:

- `histos-jar` runs `java -jar` of this checkout's assembled jar.
- `histos-client` runs this checkout's native client, linked from the client module.

The long-term path is the compiled native client for both CI and local use. Fetching a published client artifact is later work. Until then the bench links the client from this checkout. `publish`, `resolve`, and `graph` stay on the jar because the native client does not run those commands.

`latest.json` is the last local run and is not committed. `table.md` is the living table. `baseline.json` is the stored Histos baseline from this machine. `--check` compares each Histos gate to that baseline: cold uses the first sample, every other task uses the median. Wall clock does not fail CI until those baselines are stable on the schedule runner. `--check` is not on the default verify path yet.

sbt 2 keeps a machine disk cache across `clean`. The first cold sample is the honest cold number. Later cold samples in the same run are faster. Histos cold uses `clean --full`. The table prints `first-ms` beside the median, and `rebuilt` lists every sample.

sbt 2 `test` is the quick run and skips unchanged suites. The full sbt clock is `testFull`. Histos `test` is the full run and `test --quick` is the quick run. The table names those rows `test` and `test-quick` for every tool.

Each comment, signature, and plugin-source edit is unique to that run and tool. sbt 2 would otherwise restore a previous bench edit from disk cache and report a skip.

plugin-lab shares `echo` and `app` with sbt. The Histos plugin lives in `plugin` and is clocked only on Histos. sbt has no Histos plugin SPI.

The schedule workflow `.github/workflows/bench.yml` records clocks. It does not fail the job on wall clock.
