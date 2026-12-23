package histos.bench

import java.nio.file.Path

enum BenchError:
  case MissingFixture(path: Path)
  case MissingRepo(path: Path)
  case Io(path: Path, detail: String)
  case Process(command: String, code: Int, detail: String)
  case Json(detail: String)
  case Usage(detail: String)

  def message: String = this match
    case MissingFixture(path)           => s"fixture is missing: $path"
    case MissingRepo(path)              => s"histos checkout is missing: $path"
    case Io(path, detail)               => s"$path: $detail"
    case Process(command, code, detail) =>
      s"$command exited $code${if detail.isEmpty then "" else s": $detail"}"
    case Json(detail)  => detail
    case Usage(detail) => detail
end BenchError
