package histos.docs

import specular.*

/** How a person installs Histos, then how a project pins it. */
object Install extends DocSpec:

  def doc = page("Install")(
    md"""
Histos is one program you install once, then point a project at the version you want it to
use. It runs on macOS and Linux. On Windows, use WSL. It needs a JDK 25 or newer, and it
does not install that JDK for you. On macOS, `brew install --cask temurin@25` is enough. On
Linux, install Temurin 25.
""",
    section("Run the install script")(
      md"""
The installer and the `histos` command are the same POSIX script. From any directory:

```sh
curl -fsSL https://github.com/early-effect/histos/releases/download/dist/shim | sh
```

That downloads the script and runs it with no arguments. It does five things.

It fetches the script and a sha256 from the Histos release. The default place is
`https://github.com/early-effect/histos/releases/download/dist`. `HISTOS_DIST` can name
another place. That URL has to be `https`, or `http` on this machine's loopback. Anything
else is refused.

It checks the downloaded file against the sha256. A mismatch stops the install.

It writes the script to `~/.histos/bin/histos` and marks it executable. Set `HISTOS_HOME` if
that directory should live somewhere else. The script does not edit your shell startup
files.

If `~/.histos/default` is missing or empty, it records a default toolchain. It uses a
published channel file when the release has one. Otherwise it takes the newest stable
release listed there. If there is no release, it takes the newest snapshot line. If it
cannot find either, it stops and tells you to run `histos toolchain install <version>`.

It then prints one line and exits:

```sh
export PATH="$$HOME/.histos/bin:$$PATH"
```

Add that directory to your `PATH` for this shell. Add the same line to your shell startup
file if you want `histos` next time you open a terminal. Then run `histos version`. That
prints the toolchain this command is using. The first command that needs the jar downloads
it under `~/.histos/toolchains`. On Linux x86_64, Linux aarch64, and macOS aarch64,
`toolchain install` also fetches the matching `histos-client`.
"""
    ),
    section("A project can choose a different Histos")(
      md"""
The default under `~/.histos` is what you get outside a project. Inside a project,
`build.properties` can name the Histos that project runs. The key is `histos.version`. That
pin wins over the default. A teammate who clones the repo gets the same Histos you pinned,
once they have the `histos` command on their `PATH`.
""",
      cite[histos.publish.LauncherPin.type](_.Key),
      cite[histos.publish.LauncherPin.type](_.read),
    ),
    section("Four ways to write the pin")(
      md"""
A release pin is a ship number. The shim runs that release.

A line pointer is `<ship>-SNAPSHOT`. The shim reads
`channel-<ship>-SNAPSHOT` and runs the timestamp that file names now. `publish snapshots`
moves that file.

A commit coordinate is `<ship>-<12 hex>-SNAPSHOT`. The shim reads the channel file for
that coordinate and runs the timestamp stored for that commit. Publishing the coordinate
does not move the line pointer.

A revision is a timestamp, `<ship>-yyyyMMdd.HHmmss-<n>`. The shim runs that build. It does
not read a channel file. A commit is not a revision.

`histos update` asks Coursier and then launches that toolchain. A floating
`<ship>-SNAPSHOT` pin is left as written. Coursier still resolves that pointer when the
command runs. `--follow` writes the newest snapshot line Coursier lists, which is still
`<line>-SNAPSHOT`. `--freeze` writes the timestamp Coursier selected for the current
line. A release pin moves to the newest stable Coursier lists. A timestamp pin is
resolved again. `--follow` and `--freeze` are opposites.

After that update, regenerate the project's workflows and commit them:

```sh
histos update
histos workflow --update
```

The second command writes the workflow files for the Histos you just installed. Do this
when the pin moved to a release and when it followed a snapshot. The CI page says what
those files contain. A line pointer can keep the same text while the installed jar
changes, and the workflows still need regenerating.
""",
      cite[histos.publish.LauncherPin.type](_.from),
      cite[histos.publish.LauncherChoice].signature,
      cite[histos.version.Revision.type](_.parse),
      cite[histos.publish.LauncherPin.type](_.update),
    ),
    section("One command, one toolchain")(
      md"""
`HISTOS_PIN` selects the toolchain for this process only. The value is a single directory
name under `~/.histos/toolchains`. It does not rewrite `build.properties`. Use it when you
want to try a different installed Histos without changing the project. `histos version`
prints which one this command is actually running, and, if a server is already up, that
server's version too.
""",
      cite[histos.cli.Cli.type](_.versionText),
      cite[histos.cli.Help.Entry](_.name),
    ),
    section("The native client")(
      md"""
The native client is the default command path. A release publishes `histos-client` for
Linux x86_64, Linux aarch64, and macOS aarch64. `histos toolchain install` and
`histos update` fetch the matching binary. `--no-client` skips it. Other machines keep
the jar, or link from `client-kit.zip` with `histos toolchain client` when clang 21 is
on `PATH`. The install script does not install clang or the Coursier `cs` tool.
Passing `--client` and `--no-client` together fails. After `histos update`, run
`histos reboot` so the daemon matches the new toolchain.

`histos bsp`, `histos mcp`, `histos server`, and `histos portal` stay JVM processes.
The native client execs `java -jar` for those four.
""",
      cite[histos.cli.Command].signature.elided(16),
    ),
    section("Commands the shim handles itself")(
      md"""
`toolchain install`, `toolchain list`, `update`, and `self update` run in the script, before
a project is loaded. `toolchain install <version>` downloads one toolchain. `toolchain list`
prints the ones you have. `self update` replaces the script when the published hash differs.
The help catalog lists them with the rest of the commands.
""",
      cite[histos.cli.Help.type](_.entries),
    ),
  )
end Install
