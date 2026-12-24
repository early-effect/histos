package histos.workflow

import histos.version.CommitSha
import histos.CiSetup
import histos.ProjectGraph

/** The commit of the ship that is rendering the workflow. Tests supply it. A command reads it from the launcher jar. */
opaque type RenderingShip = CommitSha

object RenderingShip:
  def apply(commit: CommitSha): RenderingShip = commit

  /** A commit that is not 40 hex is the same absence as a jar with no toolchain identity. */
  def from(raw: String): Either[CiError, RenderingShip] =
    CommitSha.from(raw).left.map(_ => CiError.NoShip)

  extension (ship: RenderingShip) def commit: CommitSha = ship
end RenderingShip

/** The install steps a job runs before `./histos`. Remote names the rendering ship's action. Wrapper caches, then the
  * job's own `./histos` command.
  */
object CiInstall:
  val Repository: String = "early-effect/histos"
  val ActionPath: String = ".github/actions/setup"

  /** `early-effect/histos/.github/actions/setup@<commit> # <commit>`. The pin scan requires a comment. This action has
    * no release tag, so the comment is the same commit.
    */
  def remote(ship: RenderingShip): String =
    val commit = ship.commit.value
    s"$Repository/$ActionPath@$commit # $commit"

  /** After a full checkout, before a step that renders a workflow. A fetch does not write this ref. */
  val originHead: List[String] =
    List("      - run: git remote set-head origin --auto")

  /** Whether the setup action fetches the native client. */
  enum ClientSetup:
    case Wanted
    case Skip

  /** The first job installs the toolchain and saves both caches. */
  def prepare(graph: ProjectGraph)(using ship: RenderingShip): List[String] =
    jdk(graph.runnerTools.jdk) ++ caches(graph, save = true, ClientSetup.Wanted)

  /** A later job restores what [[prepare]] saved and installs only on a miss. */
  def restore(graph: ProjectGraph)(using ship: RenderingShip): List[String] =
    caches(graph, save = false, ClientSetup.Wanted)

  def steps(graph: ProjectGraph)(using ship: RenderingShip): List[String] =
    jdk(graph.runnerTools.jdk) ++ restore(graph)

  /** The jar dogfood path. Setup leaves `java -jar` in place. */
  def jarSteps(graph: ProjectGraph)(using ship: RenderingShip): List[String] =
    jdk(graph.runnerTools.jdk) ++ caches(graph, save = false, ClientSetup.Skip)

  def jdk(floor: Option[histos.JdkFloor]): List[String] =
    floor.toList.flatMap: version =>
      List(
        s"      - uses: ${ActionPins.cache.line}",
        "        with:",
        "          path: ${{ runner.temp }}/jdk",
        s"          key: temurin-${version.value}-$TemurinVersion-$${{ runner.os }}-$${{ runner.arch }}",
        "      - run: |",
        "          set -eu",
        "          dir=\"${{ runner.temp }}/jdk\"",
        "          os=$(uname -s)",
        "          arch=$(uname -m)",
        "          case \"$os-$arch\" in",
        "            Linux-x86_64|Linux-amd64)",
        s"              archive=$TemurinLinuxX64",
        s"              expected=$TemurinLinuxX64Sha",
        "              ;;",
        "            Linux-aarch64|Linux-arm64)",
        s"              archive=$TemurinLinuxAarch64",
        s"              expected=$TemurinLinuxAarch64Sha",
        "              ;;",
        "            Darwin-arm64|Darwin-aarch64)",
        s"              archive=$TemurinMacAarch64",
        s"              expected=$TemurinMacAarch64Sha",
        "              ;;",
        "            *)",
        "              echo \"histos: no Temurin JDK archive for $os-$arch\" >&2",
        "              exit 1",
        "              ;;",
        "          esac",
        "          if [ ! -x \"$dir/bin/java\" ] && [ ! -x \"$dir/Contents/Home/bin/java\" ]; then",
        "            mkdir -p \"$dir\"",
        s"            curl -fsSL $TemurinBase/$TemurinTag/$$archive -o $$dir/jdk.tar.gz",
        "            got=$(openssl dgst -sha256 \"$dir/jdk.tar.gz\" | awk '{print $NF}')",
        "            [ \"$got\" = \"$expected\" ] || { echo \"temurin checksum mismatch\" >&2; exit 1; }",
        "            tar -xzf \"$dir/jdk.tar.gz\" -C \"$dir\" --strip-components=1",
        "            rm \"$dir/jdk.tar.gz\"",
        "          fi",
        "          if [ -x \"$dir/Contents/Home/bin/java\" ]; then",
        "            home=\"$dir/Contents/Home\"",
        "          else",
        "            home=\"$dir\"",
        "          fi",
        "          test -x \"$home/bin/java\"",
        "          echo \"JAVA_HOME=$home\" >> \"$GITHUB_ENV\"",
        "          echo \"$home/bin\" >> \"$GITHUB_PATH\"",
        "          \"$home/bin/java\" -version",
      )

  private val TemurinVersion: String      = "25.0.5.1"
  private val TemurinTag: String          = "jdk-25.0.5.1%2B2"
  private val TemurinBase: String         = "https://github.com/adoptium/temurin25-binaries/releases/download"
  private val TemurinLinuxX64: String     = "OpenJDK25U-jdk_x64_linux_hotspot_25.0.5.1_2.tar.gz"
  private val TemurinLinuxAarch64: String = "OpenJDK25U-jdk_aarch64_linux_hotspot_25.0.5.1_2.tar.gz"
  private val TemurinMacAarch64: String   = "OpenJDK25U-jdk_aarch64_mac_hotspot_25.0.5.1_2.tar.gz"
  private val TemurinLinuxX64Sha: String  =
    "760f91b22c3efc9bd1b64ff950598231be82928cc807e30691a0e7a2995a62c0"
  private val TemurinLinuxAarch64Sha: String =
    "c37879e0d08eeb1baa69fcbb7758cd455b7b1c0ceab1e2a136ccb1713c530984"
  private val TemurinMacAarch64Sha: String =
    "248353ea41be39d5d2c1c67c7ce0ae4d1668966aacd0c5308464bc1be42f677b"

  private def caches(graph: ProjectGraph, save: Boolean, client: ClientSetup)(using
      ship: RenderingShip
  ): List[String] =
    graph.ciSetup match
      case CiSetup.Remote =>
        client match
          case ClientSetup.Wanted => List(s"      - uses: ${remote(ship)}")
          case ClientSetup.Skip   =>
            List(
              s"      - uses: ${remote(ship)}",
              "        with:",
              "          client: \"false\"",
            )
      case CiSetup.Wrapper =>
        cache(Toolchains, ToolchainKey, save) ++ cache(Coursier, CoursierKey, save)

  private val Toolchains: String = "~/.histos/toolchains"
  private val Coursier: String   = "~/.cache/coursier/v1"

  private val ToolchainKey: String =
    "histos-toolchains-${{ hashFiles('build.properties') }}-${{ runner.os }}-${{ runner.arch }}"

  private val CoursierKey: String =
    "coursier-${{ hashFiles('dependencies.lock', 'histos.scala') }}-${{ runner.os }}-${{ runner.arch }}"

  private def cache(path: String, key: String, save: Boolean): List[String] =
    val action = if save then ActionPins.cache.line else ActionPins.cacheRestore.line
    List(
      s"      - uses: $action",
      "        with:",
      s"          path: ${quote(path)}",
      s"          key: ${quote(key)}",
    )

  private def quote(text: String): String =
    "\"" + text.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
end CiInstall
