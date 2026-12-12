package salsa.engine

import salsa.dsl.*

/** The heels of Koordination (Marko, 18:52): on the in-place weight shifts (counts 1, 2, 3 and 5, 6, 7) the UNWEIGHTED
  * foot lifts its heel, the weighted foot stays flat; on the pauses (4 and 8) both feet are flat. Which foot is up on a
  * count is decided by the figure itself (Koordination.heelUp).
  *
  * Timing: each heel glides from its state on the previous count to its state on the next count over the whole count, with
  * a smoothstep (zero slope at both ends), so the rise and the lowering are smooth within each count and there is no jump
  * at a count. Before count 1 (after count 8, the pause) both heels are flat, so the loop is closed and the lead-in from
  * the closed stance rises into count 1 like any other count.
  *
  * Used by HeelPlan for timelines of the Koordination figure only; every other figure keeps its own heel plan.
  */
object KoordinationHeels:
  def appliesTo(timeline: Timeline): Boolean = Koordination.isKoordination(timeline.figureName)

  /** The heel angle (radians, 0 = flat, FootModel.RaiseAngleRad = fully raised) that a foot has ON a landed frame. */
  def landedAngle(timeline: Timeline, frame: Int, dancer: Dancer, foot: Foot): Double =
    val f = timeline.frame(frame)
    val d = f.dancer(dancer)
    val slot: Slot = d.step.map(s => s: Slot).getOrElse(Pause)
    if Koordination.heelUp(slot, d.weight, foot) then FootModel.RaiseAngleRad else 0.0

  /** The heel angle of a foot at a beat of the running dance (the timeline loops). */
  def angle(timeline: Timeline, beat: Double, dancer: Dancer, foot: Foot): Double =
    val n = timeline.beats.toDouble
    val b = ((beat % n) + n) % n
    val k = math.floor(b).toInt
    val t = Interpolation.smoothstep(b - k)
    Interpolation.lerp(landedAngle(timeline, k, dancer, foot), landedAngle(timeline, k + 1, dancer, foot), t)

  /** The heel angle during the lead-in (from the closed start, progress 0, to frame 0 = count 1, progress 1). */
  def leadInAngle(timeline: Timeline, progress: Double, dancer: Dancer, foot: Foot): Double =
    landedAngle(timeline, 0, dancer, foot) * Interpolation.smoothstep(progress)
