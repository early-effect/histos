package histos.process

import java.lang.foreign.{FunctionDescriptor, Linker, ValueLayout}
import java.lang.invoke.MethodHandle

import scala.jdk.OptionConverters.*
import scala.util.control.NonFatal

/** End this process without the JVM native-thread wait. Halt still waits up to 300ms for pollers blocked in kqueue. */
private[histos] object ImmediateExit:
  def now(code: Int): Unit =
    posix(code)
    java.lang.Runtime.getRuntime.halt(code)

  private def posix(code: Int): Unit =
    handle.foreach: method =>
      try method.invokeWithArguments(Integer.valueOf(code))
      catch case NonFatal(_) => ()

  private val handle: Option[MethodHandle] =
    Linker
      .nativeLinker()
      .defaultLookup()
      .find("_exit")
      .toScala
      .map: symbol =>
        Linker.nativeLinker().downcallHandle(symbol, FunctionDescriptor.ofVoid(ValueLayout.JAVA_INT))
end ImmediateExit
