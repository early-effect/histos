package histos.cli

import histos.doctor.Suggest

/** Why `histos help` could not render a topic. */
enum HelpError:
  case Unknown(token: String)

  def message: String = this match
    case Unknown(token) => Help.unknown(token, Help.names)
end HelpError

/** Grouped help, and one command. Shim commands are listed even though the installed script runs them. */
object Help:
  final case class Entry(name: String, group: String, usage: String, about: String)

  val entries: List[Entry] = List(
    Entry(
      "version",
      "info",
      "histos version",
      "Print the toolchain this command runs and, with a server up, that server's version.",
    ),
    Entry("help", "info", "histos help [command]", "List commands, or show one command."),
    Entry(
      "completion",
      "info",
      "histos completion [install] [zsh|bash]",
      "Print the completion script for this shell. zsh or bash names the shell. install writes it under ~/.histos/completions and prints the rc line. Project, module, and plugin names are offered only while a server is already listening.",
    ),
    Entry("--explain", "info", "histos --explain <check-id>", "Print one check."),
    Entry(
      "--color",
      "info",
      "histos [--color | --no-color] [--truecolor | --no-truecolor] <command>",
      "Color is on when stdout is a terminal and NO_COLOR is unset or empty. --color forces it on. --no-color forces it off. The last flag wins. --truecolor sends 24-bit color. --no-truecolor stops at the 256-color cube. --truecolor does not turn color on. A pipe stays plain unless --color is set.",
    ),
    Entry(
      "--verbose",
      "info",
      "histos [--verbose] <command>",
      "A compile prints one line when a source finishes. --verbose prints each compiler phase instead. histos doctor --verbose lists every check.",
    ),
    Entry("graph", "info", "histos graph", "Print each module, platform, and Scala version."),
    Entry("observe", "info", "histos observe", "Print the stored compile tally."),
    Entry(
      "compile",
      "build",
      "histos compile [project ...] [--platform <jvm,js,native>] [--scala <2.13|3|version>] [--tests]",
      "Compile the named projects, or every module. Repeat --platform or --scala, or use a comma list. --scala takes a series (2.13 or 3) or a full version. Named modules refuse a token that matches nothing and a series that matches two versions. Whole-build selection keeps every matching cell. Omission is every declared version. --tests also compiles test sources and does not run suites or link. A source prints when it finishes. --verbose prints each compiler phase. --color, --no-color, --truecolor, and --no-truecolor apply.",
    ),
    Entry(
      "run",
      "build",
      "histos run <name> [--platform <jvm|js|native>] [--scala <2.13|3|version>] [--main <class>] [-- arg ...]",
      "Run a module main, inspect, versions, or doc. The command starts one process: one platform and one Scala version. --platform selects exactly one supported platform; otherwise the module default, then its sole platform, wins. --scala selects one series or one full version; omission uses the module's only version, and two declared versions require the flag. A series that matches two versions, or a comma list, is refused before anything starts. Built-in names and plugin tasks do not take --platform or --scala. Positional platforms were removed. --main selects one of multiple mains. Tokens after -- are the program's arguments. The program sees the caller's environment and working directory. Standard input is copied as a pipe, and Ctrl-C is delivered to the program. Program stdout stays byte-for-byte stdout; build and status diagnostics use stderr.",
    ),
    Entry(
      "clean",
      "build",
      "histos clean [project ...] [--full]",
      "Delete the named projects' outputs. --full also forgets this repo in the content store and takes no project. The daemon stays up. histos stop retires it.",
    ),
    Entry(
      "assembly",
      "build",
      "histos assembly <module> ...",
      "Write each assembly module to its asset path, or to a build output path, and print the path.",
    ),
    Entry(
      "fmt",
      "build",
      "histos fmt [--check] [project ... | --file <path> ...]",
      "Format with the locked scalafmt the build declares. No project is every module and histos.scala. --check writes no source and rewrites .histos/format/ledger.",
    ),
    Entry(
      "scalafix",
      "build",
      "histos scalafix [--check]",
      "Run the locked scalafix the build declares. --check writes no source.",
    ),
    Entry(
      "test",
      "test",
      "histos test [project ...] [--platform <jvm,js,native>] [--scala <2.13|3|version>] [--suite <json>] [--affected <json>] [--quick] [--only <patterns>] [--test <terms>] [--tag <names>] [--ignore-tag <names>]",
      "Run the selected suites, not their compilation dependencies. --platform, --scala, --only, --test, --tag, and --ignore-tag accept repeated flags and comma lists. --scala takes a series (2.13 or 3) or a full version. Named modules refuse a token that matches nothing and a series that matches two versions. Whole-build selection keeps every matching cell. Omission is every declared version. When a run covers more than one full version, the tally prints one line per version before the combined line. Escape literal commas and backslashes with a backslash; empty entries are rejected. Each flag consumes one value and may appear before or after projects. --affected remains a JSON list and intersects the original selection. Whole-suite filters exclude Verify and unsupported platforms; explicitly named invalid platforms still fail even under an empty affected filter. --suite is a JSON eligibility list for whole-suite CI rows, cannot combine with named projects, and never changes a singleton into a focused named request. --only runs suites that match. --test is a substring of a test label; any term keeps the test. --tag is exact; any listed tag keeps a test that has it. --ignore-tag is exact; a test that has one is dropped. --quick skips a suite whose stamp still matches, and a filter does not change that. --color, --no-color, --truecolor, and --no-truecolor apply.",
    ),
    Entry(
      "coverage",
      "test",
      "histos coverage [--scala <2.13|3|version>] [--platform jvm] [--min-stmt <n>] [--min-branch <n>] [--min-stmt-file <n>] [--min-branch-file <n>] [--min-stmt-package <n>] [--min-branch-package <n>] [--exclude-class <regex>] [--exclude-file <regex>] [project ...]",
      "Instrument Scala 3 and Scala 2.13 on the JVM, run the suites, and write the report. --scala selects versions the same way test does. --platform must be jvm; omission stays on the JVM.",
    ),
    Entry(
      "affected",
      "test",
      "histos affected [--base <sha|all>]",
      "Print modules that differ from the selected base.",
    ),
    Entry("~", "test", "histos ~ <command>", "Re-run a command when a source file is saved."),
    Entry(
      "new",
      "project",
      "histos new [--bare] [--yes] [--plugin] [--branch <name>] <name>",
      "Write a new project in a new directory. --bare writes the build file and the sources only. --plugin writes an in-repo plugin module, a catalog, and a consumer module.",
    ),
    Entry(
      "init",
      "project",
      "histos init [--bare] [--yes] [--from sbt|zipx] [--branch <name>]",
      "Write a project in the current directory. --from drafts histos.scala from sbt or zipx.",
    ),
    Entry(
      "publish check",
      "publish",
      "histos publish check [--base <sha|all>] [token ...]",
      "Compile the published JVM members the diff selects and compare them. Writes no Ivy files and moves no snapshot pointer. No base, --base all, a build file, or a failed diff compares every member. A member that was not selected is named and is not reported as compatible.",
    ),
    Entry(
      "publish local",
      "publish",
      "histos publish local [--base <sha|all>] [token ...]",
      "Publish to the local Ivy repository. The comparison follows the same selection as publish check. The three writing publish commands link the client.",
    ),
    Entry(
      "publish withdraw",
      "publish",
      "histos publish withdraw",
      "Remove the local ivy revisions and toolchain directory for HEAD. The pin in build.properties stays.",
    ),
    Entry(
      "publish",
      "publish",
      "histos publish snapshots [token ...]",
      "Publish the snapshot coordinate at HEAD. Every published JVM member is compared before upload. --base is accepted and does not narrow that comparison. A snapshot or pull-request session already set is kept. The pointer moves from any checkout.",
    ),
    Entry(
      "publish github",
      "publish",
      "histos publish github [token ...]",
      "Publish the snapshot coordinate at HEAD to GitHub Packages. Needs GITHUB_ACTOR, GITHUB_TOKEN, and GITHUB_REPOSITORY.",
    ),
    Entry(
      "publish release",
      "publish",
      "histos publish release [token ...] [--automatic]",
      "Publish the ship number. Every published JVM member is compared before upload. --base is accepted and does not narrow that comparison. Requires HISTOS_SESSION=release. --automatic closes the portal deployment.",
    ),
    Entry(
      "publish assets",
      "publish",
      "histos publish assets [token ...]",
      "Upload a packaged file when the deployment is validated and the GitHub release exists.",
    ),
    Entry("publish promote", "publish", "histos publish promote <deployment>", "Promote a held deployment."),
    Entry("publish drop", "publish", "histos publish drop <deployment>", "Drop a held deployment."),
    Entry(
      "bump",
      "publish",
      "histos bump [--major | --minor | --patch] [ship ...]",
      "Refresh published version metadata each time. Move .next past the newest stable only when it has caught .next; keep an ahead catalog. The default is the next patch. A maven repository wins over ivy2 local. A remote answer requires a successful metadata refresh. Does not change histos.version.",
    ),
    Entry("portal", "publish", "histos portal", "Rehearse the Central portal on loopback."),
    Entry(
      "resolve",
      "dependencies",
      "histos resolve [--update | --check | --refresh [module ...]] [--lock=offer|update|local|frozen]",
      "Check the lock, or write it. --refresh revalidates retained snapshot locators: offer by default, --lock=update commits, no selector means every retained locator, no fetch, and a dependency lock is not rewritten.",
    ),
    Entry(
      "deps",
      "dependencies",
      "histos deps <check | update [--yes] [--security] | audit [--report] | pr [--security] [--open] | alert | snapshot [--submit]>",
      "One status line per root library, and per action pin that moved or could not be read. update asks on a terminal before each offered write. --yes writes every offer and does not ask. With no terminal and no --yes, update prints the report and writes nothing. --security offers advisory fixes, skips the cooldown, and can write a major. A locked build that was written still needs histos resolve --update.",
    ),
    Entry(
      "verify",
      "ci",
      "histos verify [--job <name>]",
      "Run the build's project tasks or one projected CI job in one process.",
    ),
    Entry(
      "workflow",
      "ci",
      "histos workflow [--check | --update]",
      "Check generated workflows, or write them. CI honors Module and Platform axes while keeping Native groups indivisible. ScalaVersion axes are refused with a typed error until test selection supports version filtering.",
    ),
    Entry(
      "doctor",
      "ci",
      "histos doctor [project ...] [--area <area>] [--json] [--preflight <job>] [--verbose] [--fix] [--yes]",
      "Run the repository checks. The text lists errors and warnings. --verbose lists every check. Named projects are the modules that launch. With no --json and no --preflight, the whole doctor and --area toolchain also print the JDK, Node, and clang lines. --json stays plain. --color, --no-color, --truecolor, and --no-truecolor apply to the text.",
    ),
    Entry("setup", "ci", "histos setup supply-chain [--from zipx] [--fix] [--yes]", "Write the supply-chain files."),
    Entry("cache", "cache", "histos cache path", "Print, list, clean, promote, forget, or verify the cache."),
    Entry(
      "toolchain install",
      "toolchain",
      "histos toolchain install <version>",
      "Download one toolchain. The installed shim runs this.",
    ),
    Entry(
      "toolchain list",
      "toolchain",
      "histos toolchain list",
      "Print installed toolchains. The installed shim runs this.",
    ),
    Entry(
      "update",
      "toolchain",
      "histos update [--stable] [--freeze | --follow] [--make-default] [--client | --no-client]",
      "Move the selected Histos version. The shim launches the jar, and the jar asks Coursier. A floating snapshot pin is left as written. --follow writes the newest snapshot line. --freeze writes the timestamp Coursier selected. Inside a project it then runs version on that pin. HISTOS_PIN is ignored.",
    ),
    Entry("self", "toolchain", "histos self update", "Replace the shim when the published hash differs."),
    Entry("bsp", "server", "histos bsp", "Speak the build server protocol."),
    Entry("mcp", "server", "histos mcp", "Speak the MCP server."),
    Entry("reload", "server", "histos reload", "Reload the build file."),
    Entry(
      "reboot",
      "server",
      "histos reboot",
      "Stop the running server and start one on this command's toolchain, or start one, and return when it is listening.",
    ),
    Entry(
      "stop",
      "server",
      "histos stop",
      "Retire the running server and start none. This is the command for an old or unwanted daemon. clean --full does not stop it.",
    ),
    Entry("cancel", "server", "histos cancel <id>", "Cancel one run."),
    Entry("preview", "preview", "histos preview compile [project ...]", "Show the plan. Nothing is compiled."),
  )

  /** Tokens a typo is compared with. Shim commands are included. */
  val names: List[String] = List(
    "version",
    "help",
    "completion",
    "--explain",
    "graph",
    "observe",
    "compile",
    "run",
    "clean",
    "assembly",
    "fmt",
    "scalafix",
    "test",
    "coverage",
    "affected",
    "new",
    "init",
    "publish",
    "bump",
    "portal",
    "resolve",
    "deps",
    "verify",
    "workflow",
    "doctor",
    "setup",
    "cache",
    "toolchain",
    "update",
    "self",
    "bsp",
    "mcp",
    "reload",
    "reboot",
    "stop",
    "cancel",
    "preview",
  )

  val flags: List[String] = List(
    "affected",
    "area",
    "automatic",
    "bare",
    "base",
    "branch",
    "check",
    "color",
    "dry-run",
    "fix",
    "from",
    "explain",
    "full",
    "ignore-tag",
    "json",
    "major",
    "make-default",
    "minor",
    "plugin",
    "no-color",
    "no-truecolor",
    "only",
    "open",
    "patch",
    "preflight",
    "report",
    "quick",
    "security",
    "submit",
    "tag",
    "test",
    "to",
    "truecolor",
    "update",
    "verbose",
    "yes",
  )

  private val groups: List[String] = List(
    "info",
    "build",
    "test",
    "project",
    "publish",
    "dependencies",
    "ci",
    "cache",
    "toolchain",
    "server",
    "preview",
  )

  def grouped: String =
    val blocks = groups.map: group =>
      val lines = entries.filter(_.group == group).map(entry => s"  ${entry.usage}")
      (group :: lines).mkString("\n")
    ("histos help" :: "histos help <command>" :: "" :: blocks).mkString("\n")

  def render(words: List[String]): Either[HelpError, String] =
    val key = words.map(_.trim).filter(_.nonEmpty).mkString(" ")
    if key.isEmpty then Right(grouped)
    else
      family(key) match
        case Some(text) => Right(text)
        case None       => Left(HelpError.Unknown(key))

  def unknown(token: String, known: List[String]): String =
    val typed = if token.isEmpty then "command" else token
    val near  = if token.isEmpty then Nil else Suggest.near(token, known)
    val guess = near match
      case Nil        => s"unknown command '$typed'"
      case one :: Nil => s"unknown command '$typed'\ndid you mean $one?"
      case many       => s"unknown command '$typed'\ndid you mean ${many.mkString(" or ")}?"
    val pointer = near.headOption match
      case Some(name) => s"histos help\nhistos help $name"
      case None       => "histos help\nhistos help <command>"
    s"$guess\n$pointer"

  def flag(command: String, raw: String): String =
    val name = raw.dropWhile(_ == '-')
    Suggest.closest(name, flags) match
      case Some(near) => s"$command does not take $raw\ndid you mean --$near?"
      case None       => s"$command does not take $raw\nhistos help $command"

  private def family(key: String): Option[String] =
    val hits = entries.filter(entry => entry.name == key || entry.name.startsWith(s"$key "))
    hits match
      case Nil => None
      case one => Some(one.map(entry => s"${entry.usage}\n${entry.about}").mkString("\n\n"))
end Help
