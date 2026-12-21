package histos.server

import histos.publish.ProofScope
import histos.{CoverageFloors, ProjectName, ScalaSelection}
import histos.plugin.JobName
import histos.version.{BumpPart, ShipName}

import zio.json.*
import histos.report.WireJson.given JsonCodec[ProjectName]
import histos.report.WireJson.given JsonCodec[ScalaSelection]
import histos.report.WireJson.given JsonCodec[JobName]

/** How `publish check` and `publish local` choose the members they compare. JVM and MCP send a sealed scope. The native
  * client names the base, and the daemon resolves it.
  */
enum ProofAsk derives JsonCodec:
  case Scope(scope: ProofScope)
  case Base(base: Option[String])

object ProofAsk:
  val all: ProofAsk = ProofAsk.Scope(ProofScope.All)

/** Coverage flags the daemon applies after it loads the graph. */
final case class CoverageAsk(
    projects: List[ProjectName],
    floors: CoverageFloors,
    classlikes: List[String],
    files: List[String],
    scala: ScalaSelection = ScalaSelection.All,
) derives JsonCodec

/** Doctor flags. `area` is the token the CLI already parsed. */
final case class DoctorAsk(
    area: Option[String],
    json: Boolean,
    preflight: Option[JobName],
    fix: Boolean,
    yes: Boolean,
    verbose: Boolean,
    projects: List[ProjectName],
) derives JsonCodec

enum DepsAsk derives JsonCodec:
  case Check
  case Update(yes: Boolean, security: Boolean)
  case Audit(report: Boolean)
  case Pr(security: Boolean, open: Boolean)
  case Alert
  case Snapshot(submit: Boolean)

final case class SetupAsk(
    from: Option[String],
    write: Boolean,
    confirmDelete: Boolean,
) derives JsonCodec

final case class BumpAsk(
    part: BumpPart,
    ships: List[ShipName],
) derives JsonCodec

given JsonCodec[CoverageFloors] = DeriveJsonCodec.gen
given JsonCodec[BumpPart]       = DeriveJsonCodec.gen
given JsonCodec[ShipName]       = JsonCodec.string.transformOrFail(
  raw => ShipName.from(raw).left.map(_.message),
  _.value,
)
