package histos.load

import histos.workspace.ManagedRoots

import java.nio.file.Path

import zio.IO

private[load] object ReservedPackage:
  def binary(name: String): Boolean =
    name == "histos" || name.startsWith("histos.") ||
      name == "zio" || name.startsWith("zio.") ||
      name == "scala" || name.startsWith("scala.")

  def path(name: String): Boolean =
    name.startsWith("histos/") || name.startsWith("zio/") || name.startsWith(
      "scala/"
    )

  /** A `.class` file under `histos`, `zio`, or `scala`. */
  def engineClass(root: Path): IO[LoadError, Option[String]] =
    ManagedRoots
      .directoryIO(ManagedRoots.Origin.BuildProducts, root)
      .flatMap: directory =>
        directory
          .walk()
          .map: entries =>
            entries.iterator
              .filter(_.attributes.isRegularFile)
              .map: entry =>
                directory.path.relativize(entry.path).toString.replace('\\', '/')
              .collectFirst:
                case name if name.endsWith(".class") && path(name) => name.stripSuffix(".class").replace('/', '.')
      .mapError(LoadError.Io(_))

end ReservedPackage
