package histos.zinc

import java.nio.file.{Files, Path}

import sbt.internal.inc.{HashUtil, MappedFileConverter}

/** Explicit inputs stamp logical identities and read current physical files. Scala and Java inputs use
  * checkout-relative names. Java stays path-based so javac can read the file. An external file retains a
  * `MappedFileConverter` path.
  */
object SourceRef:
  def file(checkout: Path, path: Path): xsbti.VirtualFile =
    val root     = checkout.toAbsolutePath.normalize
    val absolute = path.toAbsolutePath.normalize
    val name     = Option(absolute.getFileName).map(_.toString).getOrElse("")
    if absolute.startsWith(root) && (name.endsWith(".scala") || name.endsWith(".java")) then
      val relative = root.relativize(absolute).toString.replace('\\', '/')
      if name.endsWith(".java") then Physical(relative, absolute) else Relative(relative, absolute)
    else MappedFileConverter.empty.toVirtualFile(absolute)

  def file(source: CompileSource): xsbti.VirtualFile =
    val absolute = source.path.toAbsolutePath.normalize
    val id       = source.identity.id
    if id.endsWith(".scala") then Relative(id, absolute) else Physical(id, absolute)

  def files(request: CompileRequest): List[xsbti.VirtualFile] =
    if request.sourceInputs.isEmpty then request.sources.map(file(request.checkout, _))
    else request.sourceInputs.map(file)

  /** Not path-based, so the bridge reads `rel` as the source path. `contentHash` is the farm hash Zinc stamps. */
  private class Relative(rel: String, absolute: Path) extends xsbti.BasicVirtualFileRef(rel) with xsbti.VirtualFile:
    override lazy val contentHash: Long =
      HashUtil.farmHash(absolute)

    override def sizeBytes(): Long =
      Files.size(absolute)

    override lazy val contentHashStr: String =
      HashUtil.sha256HashStr(input())

    def input(): java.io.InputStream =
      Files.newInputStream(absolute)
  end Relative

  private final class Physical(id: String, absolute: Path) extends Relative(id, absolute) with xsbti.PathBasedFile:
    def toPath: Path = absolute
end SourceRef
