package histos.zinc

import histos.resolve.{ClasspathScope, LockedTools, ResolveCell, ResolvedArtifact}
import histos.{Module, Platform, ScalaVersion}

import java.nio.file.Path

import zio.{IO, ZIO}

/** Resolves the compiler-plugin jars a module named. An empty list is a module that named none. */
object CompilerPlugins:
  def resolve(
      tools: LockedTools,
      module: Module,
      version: ScalaVersion,
      platform: Platform,
  ): IO[CompileError, List[ResolvedArtifact]] =
    if module.compilerPlugins.isEmpty then ZIO.succeed(Nil)
    else
      tools
        .module(
          ResolveCell(
            module.name,
            module.compilerPlugins,
            version,
            platform,
            tools.repositories,
            ClasspathScope.Compile,
          )
        )
        .mapError(CompileError.Resolved(_))
        .map(_.artifacts)

  def argv(artifacts: List[ResolvedArtifact]): List[String] =
    artifacts.map(artifact => s"-Xplugin:${artifact.path.toAbsolutePath.normalize}")

  def paths(artifacts: List[ResolvedArtifact]): List[Path] =
    artifacts.map(_.path)
end CompilerPlugins
