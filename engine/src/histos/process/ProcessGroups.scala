package histos.process

import scala.jdk.CollectionConverters.*

/** Leaders this JVM put in their own process group. `setpgid(0, 0)` makes the child pid the group id, so signaling that
  * group still reaches a member after its parent has been reparented.
  */
private[histos] object ProcessGroups:
  private val leaders = java.util.concurrent.ConcurrentHashMap.newKeySet[java.lang.Long]

  def own(pid: Long): Unit =
    if pid > 1 then leaders.add(pid)
    ()

  def release(pid: Long): Unit =
    leaders.remove(pid)
    ()

  /** The group first, then any descendant still attached. A descendant walk that kills as it goes loses the members
    * reparented out from under it.
    */
  def reap(): Unit =
    val attached = ProcessHandle.current().descendants().iterator().asScala.toList
    leaders
      .iterator()
      .asScala
      .foreach: pid =>
        if pid > 1 && pid <= Int.MaxValue then
          val _ = Posix.killGroup(pid.toInt)
    attached.foreach: handle =>
      handle.destroyForcibly()
      ()
end ProcessGroups
