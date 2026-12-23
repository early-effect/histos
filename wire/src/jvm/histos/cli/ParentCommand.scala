package histos.cli

import scala.jdk.OptionConverters.*
import scala.util.control.NonFatal

/** The parent process command. Scala Native has no `ProcessHandle`. */
object ParentCommand:
  def current: Option[String] =
    try ProcessHandle.current().parent().toScala.flatMap(_.info().command().toScala)
    catch case NonFatal(_) => None
