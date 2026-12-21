package histos

import histos.plugin.*
import histos.suite.HistosSpec

import zio.test.*

/** The 1.0 plugin SPI. A removed type fails this suite at compile time. */
object SpiSurfaceSpec extends HistosSpec:
  def spec = suite("1.0 SPI")(
    test("the plugin SPI types a published author compiles against are present") {
      val plugin: PluginId = PluginId("spi")
      val task: TaskName   = TaskName("run")
      val names            = List(
        classOf[HistosPlugin].getName,
        classOf[Contribution].getName,
        classOf[DeclaredTask].getName,
        classOf[CommandSpec].getName,
        classOf[RunRequest].getName,
        classOf[Seal].getName,
        classOf[Need].getName,
        classOf[TaskDep].getName,
        classOf[DeclaredInput].getName,
        classOf[DeclaredOutput].getName,
        classOf[BuildServices].getName,
        classOf[PluginOutput].getName,
        classOf[Publishing].getName,
        classOf[LocalPublish].getName,
        classOf[SonaPublish].getName,
        classOf[GithubPublish].getName,
      )
      assertTrue(
        plugin.value == "spi",
        task.value == "run",
        names == List(
          "histos.plugin.HistosPlugin",
          "histos.plugin.Contribution",
          "histos.plugin.DeclaredTask",
          "histos.plugin.CommandSpec",
          "histos.plugin.RunRequest",
          "histos.plugin.Seal",
          "histos.plugin.Need",
          "histos.plugin.TaskDep",
          "histos.plugin.DeclaredInput",
          "histos.plugin.DeclaredOutput",
          "histos.plugin.BuildServices",
          "histos.plugin.PluginOutput",
          "histos.Publishing",
          "histos.LocalPublish",
          "histos.SonaPublish",
          "histos.GithubPublish",
        ),
      )
    }
  )
