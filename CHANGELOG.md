# Changelog

## 0.9.0

- `histos verify` runs build-declared checks in one JVM, reports each by name, and fails if any fail. Generated CI runs the same command and restores the compile store once. Use `withoutVerify(VerifyCheck…)` to omit defaults and `verify(VerifyTask.InProcess(…))` to add tasks. `SupplyChain.checkName` labels the supply-chain check.
- The compatibility check is named `semver-check`; its standalone command remains `histos publish check`. Replace the former individual required status checks and plugin job dependencies with `verify` when regenerating.
- `histos affected` and `histos publish check` infer the comparison base in GitHub Actions. Use `--base all` to force a full check.
- Fixed unexpected macOS privacy prompts for Desktop, Downloads, Documents, and Music. Histos limits directory walks, listings, and watches to roots declared by the build graph and Histos-managed home, cache, and toolchain directories.
