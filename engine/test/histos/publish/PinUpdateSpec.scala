package histos.publish

import histos.suite.HistosSpec
import histos.version.{ShipNumber, SnapshotPointer}
import histos.workspace.Workspace

import java.nio.file.Files

import zio.ZIO
import zio.test.*

object PinUpdateSpec extends HistosSpec:
  private val line    = ShipNumber("0.9.2")
  private val later   = ShipNumber("0.9.3")
  private val release = ShipNumber("0.9.2")

  def spec = suite("launcher pin update")(
    test("a floating snapshot is left, including when a newer line and a release exist") {
      assertTrue(
        step("0.9.2-SNAPSHOT", PinForm.Keep, false, Some(release), Some(SnapshotPointer(later))) == decided(
          PinUpdate.Step.Leave
        )
      )
    },
    test("freeze asks Coursier for the timestamp and does not write the pointer") {
      assertTrue(
        step("0.9.2-SNAPSHOT", PinForm.Freeze, false, None, None) ==
          decided(PinUpdate.Step.Freeze(LauncherChannel.Line(SnapshotPointer(line))))
      )
    },
    test("follow writes a snapshot line and not a timestamp") {
      assertTrue(
        step("0.9.2-fc1e52e1540e-SNAPSHOT", PinForm.Follow, false, None, Some(SnapshotPointer(later))) ==
          decided(PinUpdate.Step.Write("0.9.3-SNAPSHOT"))
      )
    },
    test("follow of the current line does not rewrite it") {
      assertTrue(
        step("0.9.2-SNAPSHOT", PinForm.Follow, false, None, Some(SnapshotPointer(line))) ==
          decided(PinUpdate.Step.Leave)
      )
    },
    test("stable takes a release at the pin's line") {
      assertTrue(
        step("0.9.2-SNAPSHOT", PinForm.Keep, true, Some(release), None) == decided(PinUpdate.Step.Write("0.9.2"))
      )
    },
    test("keep does not rewrite a floating snapshot file") {
      ZIO.scoped {
        for
          root <- Workspace.work("histos-pin-update").orDieWith(error => new java.io.IOException(error.message))
          file = root.resolve("build.properties")
          _ <- ZIO.attemptBlocking(Files.writeString(file, "histos.version=0.9.2-SNAPSHOT\n")).orDie
          _ <- LauncherPin.update(root, PinForm.Keep, false).orDieWith(error => new java.io.IOException(error.message))
          text <- ZIO.attemptBlocking(Files.readString(file)).orDie
        yield assertTrue(text == "histos.version=0.9.2-SNAPSHOT\n")
      }
    },
  )

  private def step(
      raw: String,
      form: PinForm,
      stable: Boolean,
      newestRelease: Option[ShipNumber],
      newestPointer: Option[SnapshotPointer],
  ): Either[LauncherError, PinUpdate.Step] =
    LauncherPin.from(raw).map(pin => PinUpdate.decide(pin, form, stable, newestRelease, newestPointer))

  private def decided(step: PinUpdate.Step): Either[LauncherError, PinUpdate.Step] =
    Right(step)
end PinUpdateSpec
