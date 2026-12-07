package histos.docs

import specular.*

/** Why an agent uses the same server a person uses. */
object Mcp extends DocSpec:

  def doc = page("MCP")(
    md"""
MCP is the Model Context Protocol. An agent (a coding assistant, a script that drives the
build) uses it to call tools and read structured results. Histos speaks MCP so that agent
asks for the same operations you type at the terminal, and reads the same report.

You do not start a second build tool for the agent. The client's configuration names
`histos` as the program and `mcp` as its argument. The process speaks JSON on standard
input and standard output. There is no port to open.

```json
{
  "mcpServers": {
    "histos": {
      "command": "histos",
      "args": ["mcp"]
    }
  }
}
```
""",
    section("The tools are the commands")(
      md"""
Use `tools/list` for the live tool names and accepted input schemas. The repo operations
are `version`, `graph`, `observe`, `compile`, `run`, `test`, `coverage`, `affected`, `assembly`,
`clean`, `fmt`, `publish`, `bump`, `new`, `init`, `resolve`, `deps`, `setupSupplyChain`, `doctor`,
`explain`, `update`, `workflow`, `reload`, `reboot`, `cancel`, `watch`, and `preview`. Cache
operations are `cachePath`, `cacheList`, `cacheClean`, `cachePromote`, `cacheForget`, and
`cacheVerify`.

| CLI surface | MCP equivalent |
| --- | --- |
| `publish check/local/withdraw/snapshots/release/assets/promote/drop` | `publish` with `place`. `base` scopes only check and local, and a scoping failure refuses the publish. Snapshots and release always compare every published JVM member. `automatic` opts into automatic release; promote and drop take `deployment`. CLI credentials and release-session requirements still apply. Withdraw removes the local revisions and toolchain for HEAD. |
| `deps check/update/audit/pr/alert/snapshot` | `deps` with `operation` (`Check`, `Update`, `Audit`, `Pr`, `Alert`, or `Snapshot`). The tool does not prompt. `yes` writes every offered update; without it, update prints the report and writes nothing. `security` limits update or PR, `report` writes an audit report, `open` opens a PR, and `submit` submits a snapshot. |
| `setup supply-chain` | `setupSupplyChain` previews by default; `fix` writes, `from` takes `zipx` or a relative directory, and `yes` confirms the import. |
| `new`, `init` | `new` takes `name`; both take `bare` and `branch`. Calls are non-interactive and default to a full scaffold. `init` can import from `sbt` or `zipx`. |
| `coverage`, `affected --base`, `bump`, `--explain` | `coverage` accepts JVM projects, Scala versions, floors, and exclude regexes; `affected` takes `base`; `bump` takes `part` and `ships`; `explain` takes a check `id`. These and the project and supply-chain tools return `code`, `out`, and `err`. |
| `run --main`, test `--suite` and `--affected` | `run.main` selects an entry point. `test` accepts `suite` and `affected` as arrays, and `patterns`, `tests`, `tags`, and `ignoreTags` as filters. Omit `affected` for the original selection, use `[]` for none, or `["all"]` for the whole selection. `preview` accepts the corresponding selectors. |
| `~ --restart`, `resolve --refresh --lock=update` | `watch` accepts command `args` and `restart: true`. `resolve` accepts `action: "refresh"`, `selectors`, and `lock: "offer"` or `"update"`. |

Plugin commands are dynamic. Call a plugin task with `run`, using its qualified id and
`texts` or `flags`. `watch` also accepts a contributed CLI command line.
""",
      cite[histos.mcp.HistosMcp.type](_.toolNames),
    ),
    section("Update the launcher and workflows")(
      md"""
Call `update` with `{"yes": true}` to advance the project's `histos.version` using the
installed Histos shim. The result includes `oldPin`, `newPin`, `status`, and the launcher
output. An empty request returns `Confirm` without writing. Use `stable: true` to
accept a stable release from a snapshot, and `pin: "Freeze"` or `pin: "Follow"` to change a
snapshot's pin form. The default, `"Keep"`, preserves the form. The shim can switch the
build daemon to the selected toolchain as part of its normal project update.

For the common two-step upgrade, pass `{"yes": true, "workflow": true}`. The option
keeps launcher selection and regeneration in one call while letting projects that do
not commit workflows update just the pin. Regeneration uses the selected toolchain,
even when a floating pin keeps the same text. In that case, `Unchanged` describes the
pin text; it can still resolve to a newer toolchain. You can also call `workflow` with
`{"action": "update"}` after a standalone `update`. Reconnect MCP before other build
operations so they use the new toolchain.

If the launcher fails, `UpdateFailed` reports the pin on disk and skips regeneration.
If regeneration fails, `WorkflowFailed` keeps the new pin and returns the workflow
output; fix the error and retry `workflow`. Review and commit the changed files together.

`security: true` returns `SecurityUnavailable` and leaves both pins equal. The launcher
has no security-advisory release channel or `--security` flag. Project dependency security
updates are a separate operation: `deps` with `{"operation": "Update", "security": true}`.
That call prints the report. Add `"yes": true` to write the offered rows. The tool does
not prompt.
"""
    ),
    section("Intentional CLI-only forms")(
      md"""
A parity test walks the CLI grammar, covers shim and completion entries, and requires
each command to map to a tool or to have an explicit exclusion:

| CLI form | Reason |
| --- | --- |
| `help`, `--help` | MCP discovery uses `tools/list` and tool schemas. |
| `completion [install] [bash or zsh]`, internal `complete` | Generate, install, or query completions for a terminal shell. |
| `mcp`, `bsp` | Start protocol transports rather than perform build operations. |
| `server`, `stop` | Own or terminate a foreground/shared daemon. MCP retains `reload` and `reboot` to keep it usable. |
| `portal` | Hosts a foreground loopback server for Central rehearsal. |
| `toolchain install/list/client`, `self update` | Machine-wide installation, inventory, native client builds, and shim replacement stay with the launcher. Internal launcher bootstrap switches are also outside the repo tool surface. |

Tool options represent behavior, rather than shell spelling. Coverage always measures
the JVM. `run` returns program output as report text and keeps stdin detached. Terminal
prompts, terminal detection, CLI compile-phase verbosity, and `update --make-default`,
`--client`, and `--no-client` stay with the CLI: they control terminal presentation or the
machine-wide toolchain. MCP updates skip native client installation. MCP color-capable
tools accept `color` and `truecolor` instead of terminal color flags.
"""
    ),
    section("The agent is not sitting at a keyboard")(
      md"""
Some Histos commands ask a question, for example whether to accept a default. A person at
a terminal can answer. An MCP client has no keyboard unless it has negotiated a way to ask.
When it has not, Histos returns the question as a diagnosis instead of waiting forever.
The agent can then decide, or tell you.
""",
      cite[histos.mcp.McpConsent.type](_.unnegotiated),
    ),
    section("A failed compile is still a result")(
      md"""
If the compile or the test actually ran, the tool returns the report, including a report
that says the build failed. That is a result the agent can read. If the request was
refused before it started, because the arguments were not a real command, the tool call
itself fails. The agent can tell those apart: one means "I ran it, and it failed", the
other means "I did not run it".
""",
      cite[histos.cli.Help.type](_.render),
    ),
  )
end Mcp
