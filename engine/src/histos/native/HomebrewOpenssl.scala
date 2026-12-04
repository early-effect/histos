package histos.native

import histos.workspace.ManagedRoots
import histos.workspace.ManagedRoots.Origin

import java.nio.file.{Files, Path}

import zio.{IO, ZIO}

/** Homebrew opt prefixes, not Cellar revisions. Versioned fallbacks have a stable order, not a latest-version policy.
  */
object HomebrewOpenssl:
  def discover(os: String, opt: Path = Path.of("/opt/homebrew/opt")): IO[NativeError, Option[Path]] =
    if !NativeFlags.mac(os) then ZIO.none
    else
      val read = ManagedRoots
        .directoryIO(Origin.Toolchain, opt)
        .flatMap: managed =>
          managed.list.flatMap: entries =>
            ZIO.attemptBlocking:
              // Homebrew exposes the installed formulae as opt symlinks.
              val installed = entries.collect:
                case entry if Option(entry.path.getFileName).exists(name => formula(name.toString)) => entry.path
              select(installed.filter: prefix =>
                Files.isDirectory(prefix.resolve("include")) && Files.isDirectory(prefix.resolve("lib")))
                .map(path => opt.resolve(managed.path.relativize(path)))
      ZIO
        .ifZIO(ZIO.attemptBlocking(Files.isDirectory(opt)))(read, ZIO.none)
        .mapError(_ => NativeError.Link(LinkError.Linker(s"could not discover Homebrew OpenSSL in $opt")))

  private[native] def select(installed: List[Path]): Option[Path] =
    installed
      .flatMap(prefix => Option(prefix.getFileName).map(name => (prefix, name.toString)))
      .filter((_, name) => formula(name))
      .sortBy: (_, name) =>
        val rank = if name == "openssl@3" then 0 else if name == "openssl" then 1 else 2
        (rank, name)
      .headOption
      .map(_._1)

  private def formula(name: String): Boolean =
    name == "openssl" || name.matches("openssl@[0-9]+(?:\\.[0-9]+)*")
end HomebrewOpenssl
