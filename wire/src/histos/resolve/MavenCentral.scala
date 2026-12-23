package histos.resolve

/** Maven Central's published root. Tests point [[root]] and [[snapshots]] at a local stub. */
object MavenCentral:
  val published: String = "https://repo1.maven.org/maven2"

  val publishedSnapshots: String = "https://central.sonatype.com/repository/maven-snapshots/"

  def root: String =
    env("HISTOS_MAVEN_CENTRAL").getOrElse(published)

  def snapshots: String =
    env("HISTOS_MAVEN_SNAPSHOTS").getOrElse(publishedSnapshots)

  private def env(name: String): Option[String] =
    Option(java.lang.System.getenv(name)).map(_.trim).filter(_.nonEmpty)
end MavenCentral
