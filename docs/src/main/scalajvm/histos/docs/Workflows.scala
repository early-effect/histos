package histos.docs

import specular.*

/** Generated workflows, and how this site publishes. */
object Workflows extends DocSpec:

  def doc = page("CI")(
    md"""
Histos writes the GitHub Actions workflows from the build, instead of asking you to keep
a hand-written YAML file in step with the modules. When you add a module, a test, or a
plugin job, you regenerate the workflows and commit them. CI then runs those files. It
does not run the generator again.

`histos workflow --check` fails when the files in the tree differ from what this build
would write. `histos workflow --update` writes them. Neither command publishes artifacts,
and neither changes the Histos version pinned in `build.properties`.
""",
    cite[histos.cli.Help.type](_.render),
    section("Update Histos, then regenerate")(
      md"""
When a project moves to a newer Histos, regenerate its workflows with that Histos and
commit them. The order is update, then generate:

```sh
histos update
histos workflow --update
```

`histos update` installs the newer toolchain. A floating snapshot pin stays a floating
snapshot. A release pin moves to the newest stable. `--freeze` writes the timestamp
Coursier selected. `histos workflow --update` then writes the workflow files that
toolchain would write. The setup action in those files names the commit of the Histos
that wrote them. Commit the files and push.

Do this for a release and for a snapshot. A line pointer can keep the same text in
`build.properties` while the installed jar changes. Regenerate anyway. CI runs
`histos workflow --check` against the Histos the pin resolves to. Files written by an
older Histos fail that check.

Over MCP, call `update` with `{"yes": true, "workflow": true}` to run the same sequence
with the selected toolchain. Use `workflow` with `{"action": "update"}` when the pin is
already correct and only the generated files need refreshing.

Changing Histos itself is the extra case. Publish that snapshot before `histos update`,
so the update installs the jar that contains the workflow change. Every other project
starts at `histos update`.
"""
    ),
    section("Which Histos a job runs")(
      md"""
A generated job installs the Histos named by `histos.version` in `build.properties`.
The setup action reads that pin and runs `toolchain install --client`, so the job
uses `histos-client` when that binary is available. `--no-client` keeps `java -jar`.
CI does not pack this checkout and hand that jar to the next job. There is no
generated `publish` job. A folded `verify` job for a toolchain ship runs with the
native client. BSP stays a JVM process. After `histos update`, reboot the daemon.

The verify job runs `./histos verify` in the foreground. Setup starts the
daemon. When the job ends, the runner signals that process and it exits. The job
restores the compile store
once and prepares tools selected by the checks. A build that sets
`verifyClean(VerifyClean.Full)` forgets that restored store before it compiles.
The command loads the build once and reports each check by name as it finishes.
With separate jobs, `compile` saves the compile store key.

The default checks are `supply-chain` and `workflow`; a catalog with ships adds
`versions` and `semver-check`, and `docCheck` adds `scaladoc`. `SupplyChain.checkName`
sets the name reported for the supply-chain check. Use the verify job named by
`Workflow.requiredJobs` in required status checks and plugin job dependencies that
previously named one of the merged jobs.

Configure the same checks for local runs and CI in `histos.scala`:

```scala
Projects
  .withoutVerify(VerifyCheck.Scaladoc)
  .verify(VerifyTask.InProcess(JobName("host-check"), VerifyRun.BuiltIn(TaskName("host"))))
```

With no prerequisite edges, the retained defaults run first, followed by the
configured tasks in order. `VerifyRun.Plugin` and `VerifyRun.Tests` also work
in-process. Existing `VerifyTask(...)` declarations select named CI lanes when no
explicit projection is set. Their tasks also run during local verification.

`histos publish local` writes to the local Ivy repository on your machine; it does
not upload artifacts that a runner could install.
""",
      cite[histos.workflow.CiInstall.type](_.ActionPath),
      cite[histos.workflow.Workflow.type](_.requiredJobs),
    ),
    section("Reusing verification on the default branch")(
      md"""
On a push to the default branch, `merge-tree` looks for a merged pull request whose
merge commit is the pushed SHA. It compares the Git tree of that commit with the PR
head tree and looks for a successful verify check on the PR head SHA. GitHub attaches
the check to the PR head even when Actions checks out a synthetic merge commit. The
PR job records its checked-out tree in the check, so the gate can confirm that it
actually verified the tree being pushed.

Reuse is automatic. The gate has `contents: read`, `pull-requests: read`, and
`checks: read`. A direct or forced push, a tree mismatch, a missing or unsuccessful
check, or an API error falls back to verification. An admin merge follows the same
rule: review does not change the tree, but a merge that incorporates unverified
base-branch changes runs verification. Pull requests, manual dispatch, and tag pushes run
verification as before. Keep the verify job named by `Workflow.requiredJobs` as the
required PR check.

Main-branch Pages, dependency snapshots, cache seeding when emitted, and default-push
plugin jobs in `ci.yml` accept either successful verification or an explicit tree match
backed by successful PR verification. Snapshot publication still waits for successful
CI in its separate `workflow_run` workflow.
"""
    ),
    section("Project task dependencies and job projection")(
      md"""
Use `ProjectNeed` to declare a prerequisite. By default tasks share the `verify`
job. `TaskProjection.Split` gives each task a `verify-<task-id>` job.
`TaskProjection.Mixed` assigns tasks to named `TaskGroup`s, with any remaining
checks sharing `verify-checks`. `TaskProjection.Together` explicitly groups every
task. Job dependencies follow task dependencies. With split and mixed projections,
`verify` aggregates all projected jobs and fails if any required job fails, is
cancelled, or is skipped. Require `verify` and, when emitted, `test`.

An explicit `Together` projection whose final task is `VerifyRun.Tests(TestSelection())`
can cover both stock jobs. It does so when every module uses the ordinary suite lane,
there are no matrix splits, and cache promotion uses the default `Rebuild` strategy.
`verify` runs `compile --tests` and then the project tasks in one JVM. Supply-chain,
workflow, and versions run together. Semver, Scaladoc, and the suite are the ordinary
commands after that, and they read the compile cache. The
suite runs in full on pull requests. CI runs the format check and saves the compile
store in `verify`; it emits `affected` only for a contributed job that needs it.

Use `VerifyRun.RequiredTests(selection, TagName("unit"))` when a verification
check must run a tag against JVM ZIO Test suites. It runs in full mode and fails
unless at least one test passes the selection. An empty selection remains valid
for the ordinary `histos test` command. With `Together`, required tag checks add
coverage without replacing the stock test job.

Use `TaskProjection.TogetherReplacingStockSuite` when the declared checks are
intended to replace the stock suite, as in Histos's own build. It uses the same
folding requirements as `Together`, but also accepts a final `RequiredTests`
check. The build is responsible for covering every test it intends CI to run.
`VerifyRun.PrepareToolchain(toolchain)` assembles the selected launcher and links
its native client before a subsequent integration check can use the checkout's
artifacts.

For example, when the JVM module `app` depends on `core`:

```scala
val coreClasses = ProjectTaskId.named("core-classes")
val appClasses = ProjectTaskId.named("app-classes")
val version = ScalaVersion("3.10.1")
Projects
  .projectTask(ProjectTask(coreClasses, ProjectAction.Compile(Cell(ProjectName("core"), version, Jvm)),
    product = Some(ProjectProduct.Classes())))
  .projectTask(ProjectTask(appClasses, ProjectAction.Compile(Cell(ProjectName("app"), version, Jvm)),
    needs = List(ProjectNeed(coreClasses, Some(TaskHandoff.Product)))))
  .projectTasksIn(TaskProjection.Split)(core, app)
```

A cross-job edge must name `TaskHandoff.Product` or `TaskHandoff.Receipt`. A receipt
proves a status-only prerequisite completed. JVM main-class products include the
class directory and the metadata the downstream compiler reads. Declare the complete
upstream class closure as product needs; cuts through generated inputs are rejected.

The Actions artifact store stages products for one workflow run, uploads with one-day
retention, and passes the exact artifact ID and manifest SHA-256 to downstream jobs.
Histos verifies the manifest identity, paths, and every file digest before it exposes a
scoped copy to the consumer. Missing, extra, or tampered content fails verification.
Caches such as Coursier, LLVM, and the Histos compile store only speed up work; a cache
hit cannot satisfy a handoff. The OCI digest contract is reserved for a future registry
transport; workflows that request that backend fail generation today.
"""
    ),
    section("Job timeout")(
      md"""
A build that does not call `jobTimeout` writes no `timeout-minutes`. GitHub then
applies its own default, 360 minutes. `jobTimeout` caps generated jobs. The
`merge-tree` gate has a three-minute cap or the configured cap if shorter.

```scala
Projects.jobTimeout(JobTimeout.minutes(90))
```
""",
      cite[histos.Projects.type](_.jobTimeout),
    ),
    section("A plugin can add a job")(
      md"""
The generated file is not only compile and test. A plugin can contribute a job. Histos
knows two shapes. A task job runs one Histos task. A site job publishes one directory,
which is how a documentation site reaches GitHub Pages.

A site job has a publish mode. Automatic deploys when you push the default branch.
Manual writes a workflow you run by hand from the Actions tab. Both does the two. The
default on a Histos site, when a plugin does not choose, is both.
""",
      cite[histos.plugin.SiteJob](_.render),
      cite[histos.plugin.Site](_.dir),
    ),
    section("Histos's own CI")(
      md"""
Histos uses `TogetherReplacingStockSuite` so one native `verify` job runs its
required JVM unit and integration tags in full mode, with checkout toolchain
preparation between them. The job also checks formatting and seeds the compile
cache. Neither tag selection uses affected-module detection.

Its `ci.yml` also declares `merge-tree`, `docs`, `pages`, and
`dependency-snapshot`. Require only `verify` in branch protection.

`docs` builds after verification, including on pull requests and when main reuses verification. On a push to the
default branch, `pages` deploys the built site and `dependency-snapshot` submits the
dependency graph to GitHub. For the first deploy, set GitHub Pages to deploy from
GitHub Actions.
""",
      cite[histos.plugin.SitePublish].signature,
    ),
    section("A toolchain release builds the clients first")(
      md"""
A catalog with a ship gets `histos-release.yml`. You run it from the Actions tab.
A toolchain ship compiles the link kit, then links `histos-client` for Linux x86_64,
Linux aarch64, and macOS aarch64. Sonatype publish runs only after those three
binaries exist. The install job then uploads the kit, the binaries, and the shim
to the `dist` release.
""",
      cite[histos.version.Ship](_.toolchain),
    ),
    section("A library ship publishes snapshots")(
      md"""
A catalog with a ship gets `histos-snapshots.yml`. You run it from the Actions tab.
It publishes the snapshot coordinate of that commit. A library does not have to
package an extra file to get this workflow. A build with no ship does not get the
file, and `histos workflow --update` deletes a stale copy.
""",
      cite[histos.version.Ship](_.release),
    ),
    section("OpenSSL on the native job")(
      md"""
A native module that links `Ssl` or `Crypto` needs the headers and the shared
libraries on the runner. The native test job installs clang, the C++ library,
libgc, libunwind, and libssl. A job that does not link those libraries skips
the install.
""",
      cite[histos.NativeLibrary](_.token),
    ),
    section("Browsers the suite installs")(
      md"""
A test job installs Playwright when the build names a Playwright revision. The
browsers it installs are the ones on `RunnerTools`. Firefox is the default. Name
Chromium or WebKit and those are installed too, including the system libraries they
need. A job that does not run a browser installs none.
""",
      cite[histos.Browser](_.token),
    ),
  )
end Workflows
