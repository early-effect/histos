package histos.publish

import histos.jdk.Sha256Digest

import zio.Chunk

/** Flat names on the dist base the shim fetches. A channel file is one resolved version. */
object DistLayout:
  val Shim: String    = "shim"
  val ShimSha: String = "shim.sha256"

  /** `shim-<sha256>`. The bytes at this name do not move. */
  def pinnedShim(sha: String): String = s"shim-$sha"

  /** `dist/client-kit.zip` in the checkout. Publish compiles it and does not link it. */
  val BuiltKit: String = "dist/client-kit.zip"

  val KitFile: String = "client-kit.zip"

  def channel(name: String): String = s"channel-$name"

  def manifest(version: String): String = s"$version-manifest.json"

  def jar(version: String): String = s"$version-histos.jar"

  /** Content-addressed link kit. The same bytes keep the same name. */
  def kit(sha: String): String = s"kit-$sha.zip"

  def client(host: ClientHost): String = s"histos-client-${host.token}"

  /** Hosts a release links and uploads. Other machines keep the jar, or link from the kit. */
  enum ClientHost:
    case LinuxX86_64, LinuxAarch64, MacosAarch64

    def token: String = this match
      case LinuxX86_64  => "linux-x86_64"
      case LinuxAarch64 => "linux-aarch64"
      case MacosAarch64 => "macos-aarch64"

    def fileKey: String = this match
      case LinuxX86_64  => "clientLinuxX86_64"
      case LinuxAarch64 => "clientLinuxAarch64"
      case MacosAarch64 => "clientMacosAarch64"

    def shaKey: String = this match
      case LinuxX86_64  => "clientLinuxX86_64Sha256"
      case LinuxAarch64 => "clientLinuxAarch64Sha256"
      case MacosAarch64 => "clientMacosAarch64Sha256"
  end ClientHost

  /** One prebuilt `histos-client` named on the version manifest. */
  final case class ClientAsset(host: ClientHost, name: String, sha256: String)

  /** The published module the installing machine resolves. The toolchain jar is built there, not uploaded. */
  final case class MavenPin(group: String, artifact: String, revision: String)

  final case class IvyPin(organisation: String, module: String, revision: String)

  /** `kit` is the asset name and its sha. `clients` are the prebuilt binaries. `ivy` is only on the manifest
    * `publish local` writes for a local installer.
    */
  def manifestJson(
      version: String,
      pin: MavenPin,
      kit: Option[(String, String)],
      ivy: Option[IvyPin] = None,
      clients: List[ClientAsset] = Nil,
  ): String =
    val kitLines = kit match
      case None              => ""
      case Some((name, sha)) =>
        s""",
           |  "clientKit": "$name",
           |  "clientKitSha256": "$sha"""".stripMargin
    val clientLines = clients.foldLeft(""): (seen, asset) =>
      seen + s""",
           |  "${asset.host.fileKey}": "${asset.name}",
           |  "${asset.host.shaKey}": "${asset.sha256}"""".stripMargin
    val ivyLines = ivy match
      case None        => ""
      case Some(local) =>
        s""",
           |  "ivyOrganisation": "${local.organisation}",
           |  "ivyModule": "${local.module}",
           |  "ivyRevision": "${local.revision}"""".stripMargin
    s"""{
       |  "version": "$version",
       |  "group": "${pin.group}",
       |  "artifact": "${pin.artifact}",
       |  "revision": "${pin.revision}"$kitLines$clientLines$ivyLines
       |}
       |""".stripMargin

  def sha256(bytes: Array[Byte]): String = Sha256Digest.of(Chunk.fromArray(bytes)).value
end DistLayout
