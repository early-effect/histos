package histos.bench

import scala.util.matching.Regex

/** Which modules a compile log says actually rebuilt. */
object Rebuilt:
  def parse(out: String): List[String] =
    val skipNames = out.linesIterator.flatMap(skipped).toSet
    val histos    = out.linesIterator.flatMap(compiled).filterNot(skipNames.contains).toList
    val fromSbt   = out.linesIterator.flatMap(sbtCompiled).toList
    (histos ++ fromSbt).distinct

  private def skipped(line: String): Option[String] =
    capture(line, """^(\S+)\s+\S+\s+(?:jvm|js|native)\s+skipped unchanged""".r)

  private def compiled(line: String): Option[String] =
    """^(\S+)\s+\S+\s+(?:jvm|js|native)\s+.*classes:\s+([1-9]\d*)""".r
      .findFirstMatchIn(line)
      .flatMap: matched =>
        matched.subgroups match
          case name :: _ => Option(name)
          case Nil       => None

  private def sbtCompiled(line: String): Option[String] =
    capture(line, """\[info\] \[(\S+)\] compiling """.r)

  private def capture(line: String, pattern: Regex): Option[String] =
    pattern
      .findFirstMatchIn(line)
      .flatMap: matched =>
        matched.subgroups match
          case name :: _ => Option(name)
          case Nil       => None
end Rebuilt
