package histos.publish

import histos.version.{ShipNumber, SnapshotPointer}

/** How `histos update` treats the pin already written. Coursier names a release or a snapshot line when a step needs
  * one. A floating pointer is left as written.
  */
enum PinForm:
  case Keep, Follow, Freeze

object PinUpdate:
  enum Step:
    /** The file stays. */
    case Leave

    /** Replace the pin text. This is a release or a `<ship>-SNAPSHOT` line, never a timestamp. */
    case Write(version: String)

    /** Ask Coursier for the timestamp this channel names now, and write that. */
    case Freeze(channel: LauncherChannel)
  end Step

  /** `stable` takes a release at or above the pin's line when Coursier listed one. Otherwise the form decides. Keep on
    * a pointer does not move, even when a newer line or release was listed.
    */
  def decide(
      pin: LauncherPin,
      form: PinForm,
      stable: Boolean,
      newestRelease: Option[ShipNumber],
      newestPointer: Option[SnapshotPointer],
  ): Step =
    val switched =
      if stable then atLeast(newestRelease, pin.choice.line).filter(_.render != pin.version)
      else None
    switched match
      case Some(number) => Step.Write(number.render)
      case None         => formed(pin, form, newestRelease, newestPointer)

  private def formed(
      pin: LauncherPin,
      form: PinForm,
      newestRelease: Option[ShipNumber],
      newestPointer: Option[SnapshotPointer],
  ): Step =
    (pin.choice, form) match
      case (LauncherChoice.Pointer(_), PinForm.Keep)                            => Step.Leave
      case (LauncherChoice.Pointer(channel), PinForm.Freeze)                    => Step.Freeze(channel)
      case (LauncherChoice.Pointer(_), PinForm.Follow)                          => line(pin, newestPointer)
      case (LauncherChoice.Revision(channel, _), PinForm.Keep | PinForm.Freeze) =>
        Step.Freeze(channel)
      case (LauncherChoice.Revision(_, _), PinForm.Follow) => line(pin, newestPointer)
      case (LauncherChoice.Release(number), _)             =>
        newer(newestRelease, number) match
          case Some(found) => Step.Write(found.render)
          case None        => Step.Leave

  /** The newest listed line at or above this pin, or this pin's own line. Unchanged text is not a write. */
  private def line(pin: LauncherPin, newestPointer: Option[SnapshotPointer]): Step =
    val chosen = atLeast(newestPointer.map(_.ship), pin.choice.line)
      .map(ship => SnapshotPointer(ship).render)
      .getOrElse(SnapshotPointer(pin.choice.line).render)
    if chosen == pin.version then Step.Leave else Step.Write(chosen)

  private def atLeast(newest: Option[ShipNumber], floor: ShipNumber): Option[ShipNumber] =
    newest.filter(number => Ordering[ShipNumber].gteq(number, floor))

  private def newer(newest: Option[ShipNumber], current: ShipNumber): Option[ShipNumber] =
    newest.filter(number => Ordering[ShipNumber].gt(number, current))
end PinUpdate
