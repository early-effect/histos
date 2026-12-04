package histos.publish

import histos.jdk.Machine
import histos.version.{CommitSha, Ship, SnapshotCoordinate}
import histos.workspace.ManagedRoots
import histos.ProjectGraph

import java.nio.file.Path

import zio.{IO, ZIO}

/** Remove the ivy revisions and toolchain directory `publish local` wrote for HEAD. The pin is left alone: the same
  * coordinate may already be on Central.
  */
object LocalWithdraw:
  def revisions(ships: List[Ship], sha: CommitSha): List[String] =
    ships.map(ship => SnapshotCoordinate(ship.release, sha.abbreviate).render)

  def run(
      repo: Path,
      graph: ProjectGraph,
      machine: Machine,
  ): ZIO[IvyRoot, LocalPublishError, PublishRun.Report] =
    for
      sha <- histos.SnapshotId.head(repo).someOrFail(LocalPublishError.NoCommit)
      names = revisions(graph.catalog.ships, sha)
      root <- ZIO.service[IvyRoot]
      ivy  <- ZIO.foreach(names)(name =>
        IvyLocal.removeRevision(root, name).mapError(error => LocalPublishError.Stock(error.message))
      )
      tools <- ZIO
        .when(names.nonEmpty) {
          machine.managedRoots
            .mapError(error => LocalPublishError.Io(error.message))
            .flatMap: roots =>
              ZIO.foreach(names)(toolchain(machine.toolchains, roots, _))
        }
        .map(_.toList.flatten)
      gone  = ivy.flatten ++ tools.flatten
      lines =
        if gone.isEmpty then List("nothing local to withdraw")
        else gone.map(path => s"withdrew $path")
    yield PublishRun.Report(lines)

  /** The installed launcher for one snapshot id. A missing directory is nothing to remove. */
  private def toolchain(directory: Path, roots: ManagedRoots, id: String): IO[LocalPublishError, Option[Path]] =
    if id.isEmpty || id.contains('/') || id.contains('\\') || id == "." || id == ".." then
      ZIO.fail(LocalPublishError.Stock(s"'$id' is not a toolchain id"))
    else
      val dir = directory.resolve(id)
      (for
        path    <- ZIO.fromEither(roots.at(dir))
        entry   <- path.stat
        removed <- ZIO.when(entry.exists(_.attributes.isDirectory))(path.deleteTree.as(dir))
      yield removed).mapError(error => LocalPublishError.Io(error.message))
end LocalWithdraw
