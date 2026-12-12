package salsa.engine

import salsa.dsl.{CoordinationTravel, HandHold, Position, Timing}

/** What the dropdowns that change the dancing show: timing (On1 / On2), the step (figure), the position and the hand
  * hold. Visibility (Both / Leader / Follower), tempo and the sound switches are not part of it: they never change the
  * figure, so they always apply at once.
  */
final case class Selection(timing: Timing, figure: String, position: Option[Position], handHold: HandHold, travel: CoordinationTravel = CoordinationTravel.InPlace, variant: FigureVariant = FigureVariant.NoFigure)

/** Deferred apply of the figure/posture dropdowns: while the dance plays, a change does not take effect at once. It is
  * kept as the pending selection and applied exactly at the bar boundary, after count 8 and before the next count 1.
  * Several changes within one bar: the last one wins (it replaces the pending selection; choosing the applied selection
  * again cancels it). While not playing, a change applies immediately, as before.
  *
  * The bar boundary is the beat that is a multiple of BarBeats (8): beat 8k is the pose of count 1 and the click of
  * count 1, whatever the timing. On2 shifts the steps inside the 8-count, not the count grid (the click, the voice and
  * the counter still run 1 to 8), so the boundary is the same for On1 and On2: after the 8th count of the pattern.
  *
  * Pure: tick is fed the beat on screen (the transport's visual beat). It never touches the clock, so the beat, the
  * music and the count voice go on without a break; the animation just reads the new selection from then on.
  *
  * @param applied  the selection the dance runs with now
  * @param pending  the selection chosen during this bar, to be applied at the next boundary
  * @param lastBeat the beat of the previous tick (None before the first tick of a Play)
  */
final case class BarSwitch(applied: Selection, pending: Option[Selection] = None, lastBeat: Option[Double] = None):

  /** The selection the dropdowns show: the pending one if there is one, else the applied one. */
  def shown: Selection = pending.getOrElse(applied)

  /** The applied selection as the app sees it now (it changes through paths other than the dropdowns, e.g. Stop). */
  def withApplied(s: Selection): BarSwitch = copy(applied = s)

  /** The user chose a selection (the dropdowns show all four values). While playing it becomes the pending selection
    * (last one wins; equal to the applied one: nothing pending). While not playing it is the new applied selection and
    * the caller applies it at once.
    */
  def choose(chosen: Selection, playing: Boolean): BarSwitch =
    if !playing then BarSwitch(chosen)
    else copy(pending = Option.when(chosen != applied)(chosen))

  /** A new Play: the bar is counted from the first beat on. */
  def started: BarSwitch = copy(lastBeat = None)

  /** Pause or Stop: the pending selection is applied at once (returned) and nothing stays pending. */
  def paused: (BarSwitch, Option[Selection]) = (BarSwitch(shown), pending)

  /** The beat on screen has reached beat. When a bar boundary lies between the previous tick and this one, the pending
    * selection (if any) becomes the applied one and is returned so the caller switches the dance at exactly this beat.
    * A beat that does not move forward (or NaN) changes nothing.
    */
  def tick(beat: Double): (BarSwitch, Option[Selection]) =
    if beat.isNaN then (this, None)
    else
      val crossed = lastBeat.exists(l => BarSwitch.bar(beat) > BarSwitch.bar(l))
      pending match
        case Some(p) if crossed => (BarSwitch(p, None, Some(beat)), Some(p))
        case _                  => (copy(lastBeat = Some(beat)), None)

object BarSwitch:
  /** Counts per bar: the boundary is after count 8, before the next count 1. */
  val BarBeats: Int = 8

  /** The bar a beat lies in: beat 0 to 8 (excluded) is bar 0, the lead-in before beat 0 is bar -1. */
  def bar(beat: Double): Long = math.floor(beat / BarBeats).toLong

  /** The first bar boundary after beat (a multiple of BarBeats; a beat exactly on a boundary is on it, not before it). */
  def nextBoundary(beat: Double): Double = (bar(beat) + 1).toDouble * BarBeats
