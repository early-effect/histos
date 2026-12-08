package histos.resolve

import histos.plugin.ScalaReleaseDep
import histos.{Platform, ProjectGraph}

/** Compiler-coupled coordinates declared by plugins. A JVM resolve forces each one to the module's Scala version and
  * does not add an artifact the graph did not request. A locked revision that disagrees is drift.
  */
object ScalaRelease:
  def of(graph: ProjectGraph): List[ScalaReleaseDep] =
    graph.plugins.flatMap(_.contribution.scalaRelease).distinctBy(key)

  /** JVM cells carry the union. Any other platform drops a declaration, including one already on the cell. */
  def attach(cell: ResolveCell, extra: List[ScalaReleaseDep]): ResolveCell =
    if cell.platform != Platform.Jvm then if cell.scalaRelease.isEmpty then cell else cell.copy(scalaRelease = Nil)
    else
      val merged = (cell.scalaRelease ++ extra).distinctBy(key)
      if merged == cell.scalaRelease then cell else cell.copy(scalaRelease = merged)

  def forPlatform(release: List[ScalaReleaseDep], platform: Platform): List[ScalaReleaseDep] =
    if platform == Platform.Jvm then release else Nil

  /** A locked artifact of this coordinate whose revision is not the module's Scala version. */
  def stale(artifacts: List[LockedArtifact], cell: ResolveCell): Boolean =
    moves(artifacts, cell).nonEmpty

  def moves(artifacts: List[LockedArtifact], cell: ResolveCell): List[String] =
    cell.scalaRelease.flatMap: dep =>
      val name = ArtifactName.published(dep.artifact.value, cell.scalaVersion, Platform.Jvm)
      artifacts.collect:
        case artifact
            if artifact.organization == dep.organization.value && artifact.name == name &&
              artifact.revision != cell.scalaVersion.value =>
          s"$name ${artifact.revision} -> ${cell.scalaVersion.value}"

  private def key(dep: ScalaReleaseDep): (String, String) =
    (dep.organization.value, dep.artifact.value)
end ScalaRelease
