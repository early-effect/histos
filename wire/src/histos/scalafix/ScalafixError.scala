package histos.scalafix

import histos.doctor.{Diagnostic, Noted}
import histos.resolve.ResolveError
import histos.workspace.IoFailure

enum ScalafixError:
  case NotDeclared
  case Resolved(error: ResolveError)
  case MissingCli
  case Failed(code: Int)
  case Io(failure: IoFailure)

  def message: String = this match
    case NotDeclared     => "this build does not run scalafix. Add .scalafix to the Projects settings in histos.scala"
    case Resolved(error) => error.message
    case MissingCli      => "the locked scalafix classpath has no scalafix-cli jar"
    case Failed(code)    => s"scalafix exited $code"
    case Io(failure)     => failure.message

  def diagnose: Diagnostic = this match
    case NotDeclared =>
      Noted.error(
        "scalafix.undeclared",
        message,
        "The graph has no scalafix fact, so the command does not fetch the tool.",
        Noted.steps("Add .scalafix to the Projects settings in histos.scala.", "Write .scalafix.conf."),
      )
    case other =>
      Noted.carry("scalafix.failed", other.message, other.message, "histos help scalafix")
end ScalafixError
