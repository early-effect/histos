package histos.server

import histos.workspace.ManagedRoots

import java.nio.file.Path
import java.util

import zio.{Scope, ZIO}

/** Points nested daemons at the host Coursier Maven Central tree. Snapshots is an empty file repository so a written
  * lock can record it. Lock urls are `https:` or `file:`.
  */
object MavenStub:
  final case class Running(central: String, snapshots: String):
    def isolate(env: util.Map[String, String], cache: Path): Unit =
      val _ = env.put("XDG_CACHE_HOME", cache.toString)
      val _ = env.put("HISTOS_MAVEN_CENTRAL", central)
      val _ = env.put("HISTOS_MAVEN_SNAPSHOTS", snapshots)
      val _ = env.remove("HISTOS_CACHE_URI")
      ()

  def open: ZIO[Scope, Throwable, Running] =
    ZIO
      .acquireRelease(ManagedRoots.temporaryDirectory("histos-maven-snapshots-"))(_.deleteTree.ignore)
      .mapError(error => new java.io.IOException(error.message))
      .map: snapshots =>
        Running(url(mavenRoot), url(snapshots.path))

  private def mavenRoot: Path =
    coursier.cache.CacheDefaults.location.toPath.resolve("https/repo1.maven.org/maven2")

  private def url(path: Path): String =
    path.toAbsolutePath.normalize.toUri.toASCIIString.stripSuffix("/")
end MavenStub
