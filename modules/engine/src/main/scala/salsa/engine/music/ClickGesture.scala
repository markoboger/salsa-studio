package salsa.engine.music

/** Telling a single click from a double click on the instrument buttons, without the double click also toggling.
  *
  * A click is held back for WindowMs. A second click on the same button within the window makes it a double click
  * (Solo) and the held single click is dropped. A click on another button flushes the held one (its Toggle fires at
  * once) and is held itself. When the window runs out (tick), the held click fires as Toggle. Times in ms.
  */
object ClickGesture:
  val WindowMs: Double = 250

  enum Action:
    case Toggle(instrument: Instrument)
    case Solo(instrument: Instrument)

  final case class Pending(instrument: Instrument, at: Double)

  final case class State(pending: Option[Pending] = None):
    def click(i: Instrument, now: Double): (State, Vector[Action]) = pending match
      case Some(p) if p.instrument == i && now - p.at <= WindowMs => (State(None), Vector(Action.Solo(i)))
      case Some(p) => (State(Some(Pending(i, now))), Vector(Action.Toggle(p.instrument)))
      case None    => (State(Some(Pending(i, now))), Vector.empty)

    /** Time passes: a held click older than the window fires as a single click. */
    def tick(now: Double): (State, Vector[Action]) = pending match
      case Some(p) if now - p.at > WindowMs => (State(None), Vector(Action.Toggle(p.instrument)))
      case _                                => (this, Vector.empty)

  def applyTo(mixer: Mixer, actions: Vector[Action]): Mixer =
    actions.foldLeft(mixer) {
      case (m, Action.Toggle(i)) => m.toggle(i)
      case (m, Action.Solo(i))   => m.toggleSolo(i)
    }
