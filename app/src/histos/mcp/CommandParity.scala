package histos.mcp

import heddle.mcp.protocol.ToolName

/** CLI leaves whose MCP name differs, or whose subcommand is an input to a single tool. */
private[histos] object CommandParity:
  import HistosMcp.Names

  private val aliases: Map[String, ToolName] = Map(
    "--explain"                 -> ToolName(Names.explain),
    "~"                         -> ToolName(Names.watch),
    "cache path"                -> ToolName(Names.cachePath),
    "cache list"                -> ToolName(Names.cacheList),
    "cache clean"               -> ToolName(Names.cacheClean),
    "cache promote"             -> ToolName(Names.cachePromote),
    "cache forget"              -> ToolName(Names.cacheForget),
    "cache verify"              -> ToolName(Names.cacheVerify),
    "deps check"                -> ToolName(Names.deps),
    "deps update"               -> ToolName(Names.deps),
    "deps audit"                -> ToolName(Names.deps),
    "deps pr"                   -> ToolName(Names.deps),
    "deps alert"                -> ToolName(Names.deps),
    "deps snapshot"             -> ToolName(Names.deps),
    "preview compile"           -> ToolName(Names.preview),
    "preview test"              -> ToolName(Names.preview),
    "preview clean"             -> ToolName(Names.preview),
    "preview run"               -> ToolName(Names.preview),
    "preview publish local"     -> ToolName(Names.preview),
    "preview publish snapshots" -> ToolName(Names.preview),
    "publish check"             -> ToolName(Names.publish),
    "publish local"             -> ToolName(Names.publish),
    "publish withdraw"          -> ToolName(Names.publish),
    "publish snapshots"         -> ToolName(Names.publish),
    "publish github"            -> ToolName(Names.publish),
    "publish release"           -> ToolName(Names.publish),
    "publish assets"            -> ToolName(Names.publish),
    "publish promote"           -> ToolName(Names.publish),
    "publish drop"              -> ToolName(Names.publish),
    "setup supply-chain"        -> ToolName(Names.setupSupplyChain),
  )

  val exclusions: Map[String, String] = Map(
    "help"                    -> "MCP clients discover commands and input schemas through tools/list.",
    "completion"              -> "Generates a shell completion script.",
    "completion bash"         -> "Generates a Bash completion script.",
    "completion zsh"          -> "Generates a Zsh completion script.",
    "completion install"      -> "Installs completion in the caller's shell environment.",
    "completion install bash" -> "Installs completion for Bash on the host.",
    "completion install zsh"  -> "Installs completion for Zsh on the host.",
    "complete"                -> "Internal dynamic shell-completion query.",
    "mcp"                     -> "Starts the transport that already hosts these tools.",
    "bsp"                     -> "Starts the build server protocol transport for an editor.",
    "server"                  -> "Runs the daemon in the foreground and owns its lifetime.",
    "stop"                    -> "Shuts down a shared daemon; MCP's reboot keeps a daemon available.",
    "portal"                  -> "Hosts the foreground loopback Central rehearsal server.",
    "verify"                  -> "Runs the graph's checks in the foreground CLI process and streams their results.",
    "toolchain install"       -> "Installs a machine-wide toolchain outside the project.",
    "toolchain list"          -> "Lists machine-wide toolchains outside the project.",
    "toolchain client"        -> "Builds the host's optional native CLI client.",
    "self update"             -> "Replaces the machine-wide launcher executable.",
  )

  def toolFor(command: String): Option[ToolName] =
    aliases.get(command).orElse(Names.all.find(_.value == command))

  def aliasPaths: Set[String] = aliases.keySet
end CommandParity
