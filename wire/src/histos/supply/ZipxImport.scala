package histos.supply

/** Rows read from a zipx versions file. A pin is recorded and is not mapped. */
object ZipxImport:
  final case class Row(kind: String, text: String, mapped: Boolean)

  final case class Report(rows: List[Row], gate: Option[String], secrets: List[String], todos: List[String]):
    def mappedCount(kind: String): Int = rows.count(row => row.kind == kind && row.mapped)
    def unmapped: List[Row]            = rows.filterNot(_.mapped)

  def read(versions: String, workflows: String, dependabot: String): Report =
    val lines = versions.split('\n').toList.map(_.trim).filter(_.nonEmpty)
    val rows  = lines.flatMap(classify)
    val gate  =
      if workflows.contains("Introduced") then Some("Introduced")
      else if workflows.contains("All") then Some("All")
      else None
    val secrets = List("ZIPX_APP_ID", "ZIPX_APP_PRIVATE_KEY").filter(workflows.contains)
    val todos   = rows.filterNot(_.mapped).map(row => s"// TODO ${row.kind} ${row.text}")
    val eco     = List("npm", "docker", "github-actions", "maven").filter(dependabot.contains)
    Report(rows, gate, secrets ++ eco.map(name => s"dependabot:$name"), todos)

  private def classify(line: String): Option[Row] =
    def take(kind: String): Option[Row] =
      val start = line.indexOf(kind + "(")
      if start < 0 then None
      else
        val body   = line.drop(start + kind.length + 1).takeWhile(_ != ')')
        val mapped = kind match
          case "Pin" => false
          case _     => true
        Some(Row(kind, body, mapped))
    take("Lib").orElse(take("Plugin")).orElse(take("Action")).orElse(take("Pin"))
end ZipxImport
