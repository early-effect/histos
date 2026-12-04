package histos.load

import histos.jdk.{Sha256, Sha256Digest}
import histos.pack.{ClassJar, JarError}
import histos.workspace.{IoFailure, IoFault, ManagedRoots}

import java.nio.charset.StandardCharsets
import java.nio.file.{AtomicMoveNotSupportedException, Files, Path, StandardCopyOption}
import java.security.MessageDigest
import java.util.zip.{ZipException, ZipFile}

import scala.jdk.CollectionConverters.*

import zio.{Chunk, IO, ZIO}

/** The classpath `histos.scala` compiles against.
  *
  * An assembly carries `bootstrap/histos-api.jar`, extracted into `cache/api/<sha256>`. A classes directory is packed
  * into that same cache. The loader hashes one jar, and a directory is not one. The digest is the class names and
  * bytes, not the zip: entry times would miss the cache on every call. A recompiled tree is a new jar. An unchanged
  * tree is left in place. Any other path is already the classpath.
  */
object BuildClasspath:
  val Entry: String   = "bootstrap/histos-api.jar"
  private val Program = "histos/cli/Main.class"

  /** A distribution jar carries the program and the nested api jar. A classes directory is not one. */
  def distribution(path: Path): IO[LoadError, Boolean] =
    ZIO
      .attemptBlocking(kind(path) == Kind.Assembly)
      .mapError(_ => LoadError.Io(IoFailure(path, IoFault.Stat)))

  def apply(codeSource: Path, cache: Path): IO[LoadError, Path] =
    ZIO
      .attemptBlocking(kind(codeSource))
      .mapError(_ => LoadError.Io(IoFailure(codeSource, IoFault.Stat)))
      .flatMap:
        case Kind.Assembly => extract(codeSource, cache)
        case Kind.Classes  => pack(codeSource, cache)
        case Kind.Plain    => ZIO.succeed(codeSource)

  private enum Kind:
    case Plain, Assembly, Classes

  private def kind(path: Path): Kind =
    if Files.isDirectory(path) then Kind.Classes
    else if !Files.isRegularFile(path) then Kind.Plain
    else
      try
        val zip = new ZipFile(path.toFile)
        try
          val program = zip.getEntry(Program) != null
          val api     = zip.getEntry(Entry) != null
          if program && api then Kind.Assembly else Kind.Plain
        finally zip.close()
      catch case _: ZipException => Kind.Plain

  private def extract(assembly: Path, cache: Path): IO[LoadError, Path] =
    ZIO
      .attemptBlocking {
        val zip = new ZipFile(assembly.toFile)
        try
          Option(zip.getEntry(Entry)) match
            case None        => Left(LoadError.MissingApi(assembly))
            case Some(entry) =>
              val input = zip.getInputStream(entry)
              val bytes =
                try input.readAllBytes()
                finally input.close()
              Right(bytes)
        finally zip.close()
      }
      .mapError(_ => LoadError.Io(IoFailure(assembly, IoFault.Read)))
      .flatMap(ZIO.fromEither)
      .flatMap(bytes => place(cache, bytes))

  private def place(cache: Path, bytes: Array[Byte]): IO[LoadError, Path] =
    val sha         = Sha256Digest.of(Chunk.fromArray(bytes)).value
    val destination = cache.resolve("api").resolve(sha).resolve("histos-api.jar")
    ZIO
      .attemptBlocking {
        if !Files.isRegularFile(destination) then
          val parent = Option(destination.getParent).getOrElse(destination)
          Files.createDirectories(parent)
          val temp = parent.resolve("histos-api.jar.tmp")
          Files.write(temp, bytes)
          try Files.move(temp, destination, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
          catch
            case _: AtomicMoveNotSupportedException =>
              Files.move(temp, destination, StandardCopyOption.REPLACE_EXISTING)
        destination
      }
      .mapError(_ => LoadError.Io(IoFailure(destination, IoFault.Write)))

  private def pack(classes: Path, cache: Path): IO[LoadError, Path] =
    fingerprint(classes).flatMap:
      case Left(error) => ZIO.fail(LoadError.Jar(error))
      case Right(sha)  =>
        val destination = cache.resolve("api").resolve(sha.value).resolve("histos-api.jar")
        ZIO
          .attemptBlocking(Files.isRegularFile(destination))
          .mapError(_ => LoadError.Io(IoFailure(destination, IoFault.Stat)))
          .flatMap: present =>
            if present then ZIO.succeed(destination)
            else ClassJar.write(classes, destination).mapBoth(LoadError.Jar(_), _.path)

  /** Names and bytes, in path order. Zip bytes are not the identity: a zip entry's time changes on every write. */
  private def fingerprint(classes: Path): IO[LoadError, Either[JarError, Sha256]] =
    ManagedRoots
      .directoryIO(ManagedRoots.Origin.Classpath, classes)
      .mapError(LoadError.Io(_))
      .flatMap: directory =>
        directory.stat
          .mapError(LoadError.Io(_))
          .flatMap:
            case Some(entry) if entry.attributes.isDirectory =>
              directory
                .walk()
                .mapError(LoadError.Io(_))
                .flatMap: entries =>
                  val named = entries.collect:
                    case file if file.attributes.isRegularFile =>
                      val name = directory.path.relativize(file.path).iterator.asScala.map(_.toString).mkString("/")
                      (name, file.path)
                  if named.isEmpty then ZIO.succeed(Left(JarError.Empty(classes)))
                  else
                    ZIO
                      .attemptBlocking:
                        val digest = MessageDigest.getInstance("SHA-256")
                        digest.update(domain)
                        named
                          .sortBy(_._1)
                          .foreach: (name, file) =>
                            digest.update(name.getBytes(StandardCharsets.UTF_8))
                            digest.update(0.toByte)
                            digest.update(Files.readAllBytes(file))
                            digest.update(0.toByte)
                        Right(Sha256.fromDigest(digest.digest()))
                      .mapError(_ => LoadError.Io(IoFailure(classes, IoFault.Read)))
            case _ => ZIO.succeed(Left(JarError.NotADirectory(classes)))

  private val domain: Array[Byte] = "classes".getBytes(StandardCharsets.UTF_8)
end BuildClasspath
