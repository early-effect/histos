package histos.program

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.Try

import org.objectweb.asm.{ClassReader, Opcodes}
import org.objectweb.asm.tree.{ClassNode, MethodNode}

import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import histos.workspace.ManagedRoots.Origin

import zio.ZIO

/** Classes in a directory that declare `public static void main(String[])`. */
object EntryPoints:
  def mains(root: Path): zio.IO[IoFailure, List[String]] =
    ZIO
      .attemptBlocking {
        if !Files.isDirectory(root) then Right(Nil)
        else
          ManagedRoots
            .directory(Origin.BuildProducts, root)
            .flatMap: managed =>
              managed
                .walkEntries()
                .map: entries =>
                  entries
                    .filter(_.attributes.isRegularFile)
                    .flatMap(entry => mainOf(managed.path, entry.path))
                    .distinct
                    .sorted
      }
      .mapError(_ => IoFailure(root, IoFault.Walk))
      .flatMap(ZIO.fromEither)

  private def mainOf(root: Path, path: Path): Option[String] =
    Option(path.getFileName).map(_.toString) match
      case Some(name) if name.endsWith(".class") =>
        val binary = root.relativize(path).toString.replace('\\', '/').stripSuffix(".class").replace('/', '.')
        if binary.isEmpty || binary.contains("$$") then None
        else if hasMain(path) then Some(shown(binary))
        else None
      case _ => None

  private def shown(name: String): String =
    if name.endsWith("$") && !name.endsWith("$$") then name.dropRight(1) else name

  /** A class file ASM cannot read declares no main. */
  private def hasMain(path: Path): Boolean =
    Try(methods(Files.readAllBytes(path)))
      .getOrElse(Nil)
      .exists: method =>
        method.name == "main" && method.desc == "([Ljava/lang/String;)V" && publicStatic(method.access)

  private def methods(bytes: Array[Byte]): List[MethodNode] =
    val node = ClassNode()
    ClassReader(bytes).accept(node, ClassReader.SKIP_DEBUG | ClassReader.SKIP_CODE | ClassReader.SKIP_FRAMES)
    node.methods.asScala.toList

  private def publicStatic(access: Int): Boolean =
    (access & Opcodes.ACC_PUBLIC) != 0 && (access & Opcodes.ACC_STATIC) != 0
end EntryPoints
