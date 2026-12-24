package histos.publish

import histos.suite.HistosSpec

import zio.Chunk
import zio.test.*

object DistChannelSpec extends HistosSpec:
  def spec =
    val checks = suite("dist channel")(
      test("a snapshot publish names the kit by its sha and replaces the line manifest") {
        val kit   = Chunk.fromArray("kit-bytes".getBytes("UTF-8"))
        val sha   = DistLayout.sha256(kit.toArray)
        val files = DistChannel.files(
          "histos-SNAPSHOT",
          "histos-20261224.133241-1",
          DistLayout.MavenPin("rocks.earlyeffect", "histos", "histos-20261224.133241-1"),
          Some(kit),
        )
        val names = files.map(_._1)
        assertTrue(
          names == List(
            DistLayout.kit(sha),
            "histos-SNAPSHOT-manifest.json",
            "channel-histos-SNAPSHOT",
          ),
          files.exists((name, bytes) => name == DistLayout.kit(sha) && bytes == kit),
        )
      },
      test("dist keeps the current upload, the current shim, and the newest stable ship") {
        val existing = List(
          "0.14.2-manifest.json",
          "0.14.3-manifest.json",
          "0.14.3-client-kit.zip",
          "0.14.3-histos-client-macos-aarch64",
          "0.14.3-20261224.050829-4-client-kit.zip",
          "channel-0.14.3-97dc97b07b0f-SNAPSHOT",
          "shim-old",
          "kit-abc.zip",
        )
        val uploaded = Set(
          "kit-def.zip",
          "histos-SNAPSHOT-manifest.json",
          "channel-histos-SNAPSHOT",
          "shim",
          "shim.sha256",
          "shim-current",
        )
        val kept  = DistChannel.keep(uploaded, existing, "current")
        val stale = DistChannel.stale(existing, kept)
        assertTrue(
          kept.contains("0.14.3-manifest.json"),
          kept.contains("0.14.3-client-kit.zip"),
          kept.contains("kit-def.zip"),
          !kept.contains("0.14.2-manifest.json"),
          stale.contains("0.14.3-20261224.050829-4-client-kit.zip"),
          stale.contains("channel-0.14.3-97dc97b07b0f-SNAPSHOT"),
          stale.contains("kit-abc.zip"),
        )
      },
    )
    checks
