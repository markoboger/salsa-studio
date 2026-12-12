package salsa.engine

import salsa.dsl.*

/** Why the foot shows a wave: it lands on a new spot (Step), or the weight moves onto it where it already stands
  * (WeightChange, the rock steps of the BasicStep).
  */
enum WaveSource:
  case Step, WeightChange

/** One wave: the dancer's foot that takes the weight on a count. Every wave is a single wave (one ripple).
  *
  * @param landingBeat the beat (frame index in the timeline) on which the foot lands or takes the weight; count n is beat n-1
  * @param count       the FIGURE count of the step (1-8), the number in the figure's own table. With On2 the step
  *                    lands one beat later, but it is still the figure's count 1.
  */
final case class WaveEvent(dancer: Dancer, foot: Foot, landingBeat: Int, count: Int, source: WaveSource)

/** A wave in progress at some beat.
  *
  * @param landedAt the beat of the landing, as an unwrapped beat (the same scale as the beat asked for)
  * @param progress 0 at the landing (the peak) to just below 1 at the end of the ripple
  */
final case class ActiveWave(event: WaveEvent, landedAt: Double, progress: Double):
  /** The beat on which the wave PEAKS: its first moment, full strength: exactly the landing beat (count n = beat n-1 of
    * the timeline = slider n).
    */
  def peakBeat: Double = landedAt

  /** The wave's strength now (the opacity of its ring). */
  def intensity: Double = Ripple.opacity(progress, event.source)

/** The foot wave (in the spirit of Salsa 360's rings and light under the shoe): when a foot takes the weight on count
  * 1, 2, 3, 5, 6 or 7 a single ripple runs out from it, strongest exactly on the count's beat. The weight-change counts
  * (the rock steps) get the same wave from the foot that stays in place. There are no double waves.
  *
  * Pure function of the beat (no clock, no state): playing, paused on a beat, a beat button and scrubbing all show
  * the state the wave has at that beat, and the wave follows the tempo because all times are in beats
  * (durationSeconds converts). Paused on a beat the picture is that beat's wave (on the exact count: the new ripple
  * at its start and strongest).
  *
  * Which counts are steps and which weight changes comes from the compiled timeline (the slot is a Step with
  * Move.Rock or Move.Replace: a weight change), not from a count list; the count list only decides which slots wave at
  * all (WaveCounts). A slot holds one step per dancer, so a rock step and a regular step never land on the same
  * count and foot: there is one single wave per dancer and count, never two.
  */
object FootWave:
  /** Figure counts whose step shows a wave (4 and 8 are the pauses of the basic step). */
  val WaveCounts: Set[Int] = Set(1, 2, 3, 5, 6, 7)

  /** Length of the ripple, in beats. */
  val RippleBeats: Double = 1.0

  def durationBeats: Double = RippleBeats

  def durationSeconds(bpm: Double): Double = durationBeats * 60.0 / bpm

  /** The beat on which the wave of a landing on landingBeat peaks (full strength, smallest ring): the landing
    * itself, the beat the foot arrives (the player shows frame k exactly on beat k). Count n lands on beat n-1.
    */
  def peakBeat(landingBeat: Int): Double = landingBeat.toDouble

  /** The wave of this dancer's foot on the frame at beat k (wraps around the timeline); None on pauses and on counts without a wave. */
  def eventAt(timeline: Timeline, k: Int, dancer: Dancer): Option[WaveEvent] =
    val frame = timeline.frame(k)
    val count = Math.floorMod(frame.count - 1 - timeline.timing.offset, 8) + 1 // the figure's own count
    frame.dancer(dancer).step.filter(_ => WaveCounts.contains(count)).map { step =>
      val source = step.move match
        case Move.Rock | Move.Replace => WaveSource.WeightChange
        case _                        => WaveSource.Step
      WaveEvent(dancer, step.foot, Math.floorMod(k, timeline.beats), count, source)
    }

  /** Every wave of one pass through the timeline, in beat order (leader first on a beat). */
  def events(timeline: Timeline): Vector[WaveEvent] =
    for
      k <- Vector.range(0, timeline.beats)
      d <- Vector(Dancer.Leader, Dancer.Follower)
      e <- eventAt(timeline, k, d)
    yield e

  /** A beat within this of a whole beat counts as that beat: a clock that reads 1.9999999999999982 on count 3 must show
    * the count-3 wave starting, not the count-2 wave ending.
    */
  val SnapBeats: Double = 1e-6

  private def snap(beat: Double): Double =
    val r = math.rint(beat)
    if math.abs(beat - r) < SnapBeats then r else beat

  /** The waves running at a beat (any real beat, also beyond the 8-count or negative: the timeline repeats).
    * Only landings with from <= landing beat < until count: the dance that starts at beat 0 after its lead-in passes
    * from = 0, one that is ending passes until = the beat the closing step begins.
    * Per foot at most one wave (the latest) is returned.
    */
  def active(
      timeline: Timeline,
      beat: Double,
      from: Double = Double.NegativeInfinity,
      until: Double = Double.PositiveInfinity
  ): Vector[ActiveWave] =
    val b      = snap(beat)
    val newest = math.floor(b).toInt
    val oldest = math.floor(b - durationBeats).toInt
    val found =
      for
        k <- Vector.range(oldest, newest + 1)
        if k.toDouble >= from && k.toDouble < until
        age = b - k
        d <- Vector(Dancer.Leader, Dancer.Follower)
        e <- eventAt(timeline, k, d)
        if age >= 0.0 && age < durationBeats
      yield ActiveWave(e, k.toDouble, age / durationBeats)
    found.groupBy(w => (w.event.dancer, w.event.foot)).values.map(_.maxBy(_.landedAt)).toVector
      .sortBy(w => (w.event.dancer.ordinal, w.event.foot.ordinal))

/** How the ripple looks at a progress 0 (just started, the peak) to 1 (gone): a ring on the floor that grows and fades,
  * and a soft light disc under the foot that is strongest at the landing. Lengths in metres; subtle by design (thin low
  * ring, at most about half opaque).
  */
object Ripple:
  val StartRadius: Double = 0.06
  val EndRadius: Double   = 0.20
  val MaxOpacity: Double  = 0.55
  /** The weight-change (rock) wave is a little fainter than a landing. */
  val WeightChangeShare: Double = 0.75

  /** The soft light disc under the foot (the "light beneath the shoe"): strongest at the landing, gone after 60% of the ripple. */
  val GlowMax: Double = 0.30
  val GlowEnd: Double = 0.6

  private def clamp(p: Double) = math.max(0.0, math.min(1.0, p))
  private def share(source: WaveSource) = if source == WaveSource.WeightChange then WeightChangeShare else 1.0

  /** Ease-out growth from StartRadius to EndRadius. */
  def radius(progress: Double): Double =
    val p = clamp(progress)
    StartRadius + (EndRadius - StartRadius) * (1 - (1 - p) * (1 - p))

  /** Fades from MaxOpacity (times the source's share) to 0 at the end. */
  def opacity(progress: Double, source: WaveSource = WaveSource.Step): Double =
    MaxOpacity * share(source) * math.pow(1 - clamp(progress), 1.5)

  def glow(progress: Double, source: WaveSource = WaveSource.Step): Double =
    val left = math.max(0.0, 1 - clamp(progress) / GlowEnd)
    GlowMax * share(source) * left * left
