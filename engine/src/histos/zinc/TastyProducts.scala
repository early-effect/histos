package histos.zinc

import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import histos.workspace.ManagedRoots.Origin
import java.nio.file.{Files, LinkOption, Path}
import scala.util.control.NonFatal

/** TASTy without its defining class is not an owned compile product. */
private[zinc] object TastyProducts:
  def orphans(root: Path): Either[CompileError, List[Path]] =
    try
      if !Files.isDirectory(root) then Right(Nil)
      else
        ManagedRoots
          .directory(Origin.BuildProducts, root)
          .flatMap(_.walkEntries())
          .left
          .map(CompileError.Io(_))
          .map: entries =>
            entries.collect:
              case entry if entry.attributes.isRegularFile && orphan(entry.path) => entry.path
    catch case NonFatal(_) => Left(CompileError.Io(IoFailure(root, IoFault.Walk)))

  private def orphan(path: Path): Boolean =
    Option(path.getFileName).exists: file =>
      val name = file.toString
      val stem = name.stripSuffix(".tasty")
      name.endsWith(".tasty") &&
      !Files.isRegularFile(path.resolveSibling(stem + ".class"), LinkOption.NOFOLLOW_LINKS) &&
      !Files.isRegularFile(path.resolveSibling(stem + "$.class"), LinkOption.NOFOLLOW_LINKS)

  def prune(root: Path): Either[CompileError, Unit] =
    orphans(root).flatMap { paths =>
      try
        paths.foreach(Files.deleteIfExists(_))
        Right(())
      catch case NonFatal(_) => Left(CompileError.Io(IoFailure(root, IoFault.Delete)))
    }
end TastyProducts
