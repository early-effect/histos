# Changelog

## 0.16.0-SNAPSHOT

- The daemon reads `GH_TOKEN`, `GITHUB_TOKEN`, and the rest of the environment from the client that asked. A generated job preflight can start the daemon, and `deps snapshot --submit` still sees the later step's token.
- Move the next ship to 0.16.0 because the invocation envelope now carries that environment.

## 0.15.0

- The release workflow builds the Linux and macOS clients before it publishes the ship to Sonatype.
- Dist keeps a small live set: the current shim, the line pointer, one snapshot manifest, content-addressed kits, and the current stable clients. Snapshot publish deletes names that set does not keep.
- The macOS client release job runs on `macos-15`. `macos-latest` was cancelled after GitHub could not assign an arm64 runner.

## 0.14.3

- A generated job installs Node before Histos starts. A preflight that starts the daemon no longer keeps the runner's older Node.

## 0.14.2

- A solve reloads `.histos/resolution` when supply-chain wrote that report after the server opened. Scaladoc no longer fails with a stale resolution.
- Generated jobs install the declared JDK floor. The macOS client release needs that floor because the runner image ships an older Java.

## 0.14.1

- A compile cache hit rebuilds the cell when the recorded class files, NIR, or product digest are no longer on disk.

## 0.14.0

- The native client is the command path. A release publishes `histos-client` for Linux x86_64, Linux aarch64, and macOS aarch64. `histos stop` retires the daemon. `histos clean --full` leaves it up.
- A generated CI job runs its Histos command in the foreground. The runner signals the daemon when the job ends. `SIGTERM` of the native client signals the daemon recorded in `.histos/server.pid`.
- A folded `verify` job for a toolchain ship uses the native client while preserving the required check name.
- In-tree bench clocks the same graph with sbt 2, sbt 2 plus zipx, and this checkout's Histos. `histos-jar` and `histos-client` are separate gates. Skip honesty fails CI when a skip hides a real change or rebuilds unchanged work. Wall clock is recorded and does not fail CI yet.
- A plugin is turned on with `BuildServices.plugin`. A build with only `histos.scala` activates those services. `histos new --plugin` writes an in-repo plugin. `plugin-testkit` runs a declared task, an emit, and a hermetic cache hit.
- Scala 2.13 can name `ScalacFlag.Xsource3`. A Maven resolver can name credential environment variables. A module can name compiler plugins and SemanticDB. `histos scalafix` runs the declared configuration. The ScalaVersion CI axis fans out one row per declared version.
- `histos publish github` publishes to GitHub Packages through the `github` layer. The luminary-lab fixture registers BuildInfo, Docker, and deploy plugins.
- The 1.0 plugin SPI list and the build DSL list are on the Plugins page. `SpiSurfaceSpec` and `DslSurfaceSpec` fail to compile if one of those types is removed.

## 0.13.0

- Skip work whose inputs have not changed. Plugin products are files. Resources stay out of source lists.

## 0.12.0

- Plugin products are files. Resources stay out of source lists.

## 0.11.0

- A JavaScript target receives its Scala.js library jars in the editor. Compiler-coupled artifacts pin to the module's Scala version.

## 0.10.0

- `histos verify` runs build-declared checks in one JVM. Generated CI runs on the pinned Histos.

## 0.9.1

- Generated CI reuses successful pull request verification on a default-branch push when the merge has the same tree. Direct pushes, mismatched trees, and missing evidence run `verify`; deployment and dependency snapshots still proceed after successful or reused verification.

## 0.9.0

- `histos verify` runs build-declared checks in one JVM, reports each by name, and fails if any fail. Generated CI runs the same command and restores the compile store once. Use `withoutVerify(VerifyCheck…)` to omit defaults and `verify(VerifyTask.InProcess(…))` to add tasks. `SupplyChain.checkName` labels the supply-chain check.
- The compatibility check is named `semver-check`; its standalone command remains `histos publish check`. Replace the former individual required status checks and plugin job dependencies with `verify` when regenerating.
- `histos affected` and `histos publish check` infer the comparison base in GitHub Actions. Use `--base all` to force a full check.
- Fixed unexpected macOS privacy prompts for Desktop, Downloads, Documents, and Music. Histos limits directory walks, listings, and watches to roots declared by the build graph and Histos-managed home, cache, and toolchain directories.
