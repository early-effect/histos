# Changelog

## 0.9.0

- Generated CI runs compatibility, dependency audit, versions, workflow checks, and optional scaladoc as named steps in one `verify` job, with one restore of the compile store. Update required status checks and plugin job dependencies to use `verify` when regenerating. `SupplyChain.checkName` now labels the dependency audit step.
- `histos affected` and `histos publish check` infer the comparison base in GitHub Actions. Use `--base all` to force a full check.
- Fixed unexpected macOS privacy prompts for Desktop, Downloads, Documents, and Music. Histos limits directory walks, listings, and watches to roots declared by the build graph and Histos-managed home, cache, and toolchain directories.
