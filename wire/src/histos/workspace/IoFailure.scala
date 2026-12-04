package histos.workspace

import java.nio.file.Path

/** Why a filesystem call failed. The path stays on `IoFailure`. */
enum IoFault:
  case Read, Write, Stat, Delete, Create, Walk, List, Temp, Refused, Link

  def word: String = this match
    case Read    => "read"
    case Write   => "write"
    case Stat    => "stat"
    case Delete  => "delete"
    case Create  => "create"
    case Walk    => "walk"
    case Temp    => "create"
    case List    => "list"
    case Refused => "access"
    case Link    => "follow"
end IoFault

final case class IoFailure(path: Path, fault: IoFault, detail: Option[String] = None):
  def message: String =
    val summary = fault match
      case IoFault.Refused => s"path is outside Histos managed roots: $path"
      case IoFault.Link    => s"symbolic link in a Histos managed path: $path"
      case _               => s"could not ${fault.word} $path"
    detail.fold(summary)(reason => s"$summary: $reason")

object IoFailure:
  private[histos] def causedBy(path: Path, fault: IoFault)(error: Throwable): IoFailure =
    IoFailure(path, fault, Some(error.toString))
