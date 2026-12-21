package histos

/** A workflow fan-out axis. The empty set is not a value of this enum. */
enum Axis:
  case Platform, ScalaVersion, Module

/** The empty set is one aggregate job. Module, Platform, and ScalaVersion axes partition indivisible test groups;
  * Native groups may coalesce overlapping module rows. A ScalaVersion row passes `--scala` with that version.
  */
final case class Splits private (axes: Set[Axis])

object Splits:
  val aggregate: Splits = new Splits(Set.empty)

  def of(axis: Axis, axes: Axis*): Splits =
    new Splits((axis :: axes.toList).toSet)
end Splits
