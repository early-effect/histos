package histos.cli

import zio.cli.{Args, Command as CliCommand}

/** zio-cli completion tree. The catalog and the shell scripts live in [[CompletionSurface]]. */
object CompletionCommand:
  val command: CliCommand[Unit] = commandOf(CompletionSurface.tree)

  /** Flags are sibling commands. zio-cli's completion derivative desugars optional options into a permutation. */
  private def commandOf(node: CompletionSurface.Node): CliCommand[Unit] =
    val self  = leaf(node)
    val kids  = node.children.map(commandOf) ++ node.flags.map(flagCommand)
    val built =
      if kids.isEmpty then self
      else self.subcommands(kids.reduceLeft(_ | _)).as(())
    built.withHelp(node.about)

  private def leaf(node: CompletionSurface.Node): CliCommand[Unit] =
    if node.args.isEmpty then CliCommand(node.token)
    else CliCommand(node.token, arguments(node.args)).as(())

  private def flagCommand(flag: CompletionSurface.Flag): CliCommand[Unit] =
    val args = flag.value match
      case Some(slot) => List(CompletionSurface.Pos(slot, many = flag.many))
      case None       => Nil
    val children = flag.narrow.fold(List.empty[CompletionSurface.Node])(_.children)
    commandOf(CompletionSurface.Node(flag.token, flag.about, args = args, children = children))

  private def arguments(slots: List[CompletionSurface.Pos]): Args[Unit] =
    slots match
      case Nil          => Args.Empty
      case head :: tail =>
        tail.foldLeft(argument(head)): (acc, pos) =>
          (acc ++ argument(pos)).map(_ => ())

  private def argument(pos: CompletionSurface.Pos): Args[Unit] =
    pos.slot match
      case CompletionSurface.Slot.Words(items, None) if items.nonEmpty =>
        val pairs      = items.map(word => word.token -> word.token)
        val enumerated = Args.enumeration(pos.name)(pairs*)
        if pos.many then enumerated.*.map(_ => ())
        else if pos.required then enumerated.map(_ => ())
        else enumerated.atMost(1).map(_ => ())
      case _ =>
        val text = Args.text(pos.name)
        if pos.many then text.*.map(_ => ())
        else if pos.required then text.map(_ => ())
        else text.atMost(1).map(_ => ())
end CompletionCommand
