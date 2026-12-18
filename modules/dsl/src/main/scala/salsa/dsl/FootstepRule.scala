package salsa.dsl

/** One footstep of a dancer in a figure: the footstep's sequence number in its 8-count (1 = the first footstep of the
  * bar), the count it is on (1..8), the beat, the foot, and whether it is marked as an exception (Step.exception).
  */
final case class FigureFootstep(dancer: Dancer, number: Int, count: Int, beat: Int, foot: Foot, exception: Boolean)

/** A footstep of a figure that does not follow the default footstep rule and is not marked as an exception. */
final case class FootstepViolation(step: FigureFootstep, expected: Foot):
  def message: String =
    s"${step.dancer} footstep ${step.number} (count ${step.count}): ${step.foot} foot, the rule expects ${expected}"

/** The default salsa footstep labeling rule (Marko, 2026-12-18), for every figure unless a footstep is marked as an
  * exception:
  *  - odd-numbered footsteps (1, 3, 5, ...) are Leader = left foot, Follower = right foot;
  *  - even-numbered footsteps (2, 4, 6, ...) are reversed: Leader = right foot, Follower = left foot.
  *
  * The number is the FOOTSTEP's sequence number within its 8-count, not the beat count: salsa steps on counts
  * 1, 2, 3, 5, 6, 7 (pauses on 4 and 8), so footstep 4 is on count 5 and footstep 6 on count 7. Every count with a step
  * of the dancer counts, also a rock (weight change in place). BasicStep, Koordination, Cucaracha and Guapea follow it.
  */
object FootstepRule:
  /** The foot the rule expects for a dancer on footstep `number` (1-based). */
  def expectedFoot(dancer: Dancer, number: Int): Foot =
    require(number >= 1, s"footstep numbers start at 1, got ${number}")
    val leader = if number % 2 == 1 then Foot.Left else Foot.Right
    if dancer == Dancer.Leader then leader else leader.other

  /** Does this foot follow the rule for the dancer on footstep `number`? */
  def matches(dancer: Dancer, number: Int, foot: Foot): Boolean = expectedFoot(dancer, number) == foot

  /** The salsa footstep sequence number of a count 1..8 within its bar, for motion without a DSL step list (video
    * captures): counts 1, 2, 3 -> 1, 2, 3; counts 5, 6, 7 -> 4, 5, 6; the pauses 4 and 8 have none.
    */
  def numberOfCount(count: Int): Option[Int] =
    val c = Math.floorMod(count - 1, 8) + 1
    if c == 4 || c == 8 then None else if c < 4 then Some(c) else Some(c - 1)

  /** The footstep number of a count by its position in the bar only: counts 1..4 -> 1..4, counts 5..8 -> 5..8. Used for
    * a mark on a pause count (4 or 8), which is no salsa footstep and is flagged for review.
    */
  def positionNumberOfCount(count: Int): Int =
    val c = Math.floorMod(count - 1, 8) + 1
    if c <= 4 then c else c - 1

  /** The index of the figure's own slot shown on timeline beat `beat` (On2 shifts the slots by one count). */
  def slotIndex(timeline: Timeline, beat: Int): Int =
    Math.floorMod(beat - timeline.timing.offset, timeline.beats)

  /** The footstep of a dancer on timeline beat `beat`, numbered within its 8-count of the figure; None on a pause. */
  def footstepAt(timeline: Timeline, beat: Int, dancer: Dancer): Option[FigureFootstep] =
    val i = slotIndex(timeline, beat)
    timeline.frame(beat).dancer(dancer).step.map { step =>
      val start  = (i / 8) * 8
      val number = (start to i).count(j => timeline.frame(j + timeline.timing.offset).dancer(dancer).step.isDefined)
      FigureFootstep(dancer, number, i % 8 + 1, beat, step.foot, step.exception)
    }

  /** All footsteps of both dancers of a figure, in timeline order (one cycle). */
  def footsteps(timeline: Timeline): Vector[FigureFootstep] =
    (0 until timeline.beats).toVector.flatMap(k => Dancer.values.toVector.flatMap(d => footstepAt(timeline, k, d)))

  /** The footsteps of a figure that break the rule without being marked as exceptions (empty: the figure follows it). */
  def violations(timeline: Timeline): Vector[FootstepViolation] =
    footsteps(timeline).filterNot(s => s.exception || matches(s.dancer, s.number, s.foot))
      .map(s => FootstepViolation(s, expectedFoot(s.dancer, s.number)))
