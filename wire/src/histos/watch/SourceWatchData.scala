package histos.watch

import histos.workspace.IoFailure

import java.nio.file.Path

enum WatchError:
  case Read(path: Path)
  case Link(path: Path)
  case Refused(failure: IoFailure)

  def message: String = this match
    case Read(path)       => s"could not read sources under $path"
    case Link(path)       => s"symbolic link in watched inputs at $path"
    case Refused(failure) => failure.message
end WatchError
