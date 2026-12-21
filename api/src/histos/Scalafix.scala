package histos

import histos.plugin.RepoPath

/** Where the scalafix configuration lives. `Root` is `.scalafix.conf`. */
enum ScalafixConf:
  case Root
  case At(path: RepoPath)

  def relative: String = this match
    case Root     => ".scalafix.conf"
    case At(path) => path.value
end ScalafixConf

/** Whether this build runs scalafix. `On` locks the tool and turns on `histos scalafix`. */
enum Scalafix:
  case Off
  case On(conf: ScalafixConf)
