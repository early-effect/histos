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

`histos update` installs the newer toolchain. It rewrites `histos.version` when the pin
moves. A release pin moves to the newest release. A snapshot pin follows its line unless
you pass `--freeze`. `histos workflow --update` then writes the workflow files that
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
The setup action reads that pin and runs `toolchain install` with no `--client` flag,
so the job stays on `java -jar`. CI does not pack this checkout and hand that jar to
the next job. There is no generated `publish` job, and Histos does not generate a
`client` job.

The `verify` job runs doctor, the generated workflow check, and the supply-chain audit
as named steps. Catalogs with ships also run versions and `histos publish check`.
Builds that enable `docCheck` run scaladoc. The job restores the compile store once,
uses the setup's Coursier cache, and prepares the required scaladoc tools, including
cached LLVM for Native. The build-facing checks share a warm Histos server on that
runner. Compile is the only one of those jobs that saves the compile store key.

When upgrading from separate checks, use `verify` in required status checks and in
plugin job dependencies that previously named one of the merged jobs.
`SupplyChain.checkName` labels the dependency audit step.

`histos publish local` writes to the local Ivy repository on your machine; it does
not upload artifacts that a runner could install.
""",
      cite[histos.workflow.CiInstall.type](_.ActionPath),
      cite[histos.workflow.Workflow.type](_.requiredJobs),
    ),
    section("Job timeout")(
      md"""
A build that does not call `jobTimeout` writes no `timeout-minutes`. GitHub then
applies its own default, 360 minutes. `jobTimeout` is how a generated job gets a
shorter cap, and that cap is written on every job.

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
    section("How this site is published")(
      md"""
This site asks for automatic publish only. A push to the default branch builds the site
and deploys it. A pull request does not run that job, so a review does not overwrite the
published pages. The first time it deploys, GitHub Pages has to be set to deploy from
GitHub Actions.
""",
      cite[histos.plugin.SitePublish].signature,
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
