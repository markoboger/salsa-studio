package salsa.engine

import salsa.dsl.*

/** What happens to one foot's heel in the transit that lands on a frame. */
enum HeelEvent:
  /** The heel starts to rise in the second half of this step (the other foot steps forward or backward). */
  case Rise
  /** The heel comes down in the second half of this step (the other foot makes the half step back to base, or this foot itself steps). */
  case Fall
  /** Nothing starts or ends here: the heel stays as it was (flat, or raised and held). */
  case Hold

/** The heel plan of a figure (Marko, 18:40/18:41): which foot's heel is up, and when, derived from the steps of the timeline.
  *
  *  - FORWARD step by one foot: the other foot (the back foot) stays planted; its heel stays flat for the first half of the
  *    step and then rises smoothly (FootModel.heelRaiseAngle), reaching the full 22 degrees exactly when the step lands.
  *  - BACKWARD step by one foot: the same for the other foot (the front foot, which stays planted).
  *  - The raised heel STAYS up through the following weight change (rocks, pauses) until the dancer has made the half step
  *    back to base: the next step of the same stepping foot in the opposite direction (the return), or until the planted
  *    foot itself steps. During the SECOND half of that return step the heel comes down smoothly
  *    (FootModel.heelLowerAngle) and is flat exactly when the return step lands.
  *
  * A step transit lands on frame c: it covers beats (c-1, c], progress p = beat - (c - 1). Pure functions of the timeline.
  */
final class HeelPlan(timeline: Timeline):
  private val n = timeline.beats

  private enum Dir:
    case Forward, Backward, Other

  private def dirOf(m: Move): Dir = m match
    case Move.Back     => Dir.Backward
    case Move.Cells(c) if c < 0 => Dir.Backward
    case other if other.isForward => Dir.Forward
    case _             => Dir.Other

  private def opposite(d: Dir): Dir = d match
    case Dir.Forward  => Dir.Backward
    case Dir.Backward => Dir.Forward
    case Dir.Other    => Dir.Other

  /** For one foot of one dancer, for every landing frame: is the heel raised when the transit starts, and what happens in it. */
  private def build(dancer: Dancer, foot: Foot): Vector[(Boolean, HeelEvent)] =
    var raised = false
    var held   = Dir.Other
    val out    = Array.fill(n)((false, HeelEvent.Hold))
    // two passes around the loop: the second one starts from the steady state of the first
    for pass <- 0 until 2; c <- 0 until n do
      val before = raised
      val ev = timeline.frame(c).dancer(dancer).step match
        case Some(Step(sf, mv)) if sf == foot =>
          // this foot itself moves (a rock, a weight change onto it, is not a move): its heel has to come down
          if raised && dirOf(mv) != Dir.Other then { raised = false; held = Dir.Other; HeelEvent.Fall } else HeelEvent.Hold
        case Some(Step(sf, mv)) =>
          val d = dirOf(mv)
          if d == Dir.Other then HeelEvent.Hold
          else if !raised then { raised = true; held = d; HeelEvent.Rise }
          else if d == opposite(held) then { raised = false; held = Dir.Other; HeelEvent.Fall }
          else HeelEvent.Hold
        case None => HeelEvent.Hold
      if pass == 1 then out(c) = (before, ev)
    out.toVector

  private val plans: Map[(Dancer, Foot), Vector[(Boolean, HeelEvent)]] =
    (for d <- Dancer.values.toList; f <- List(Foot.Left, Foot.Right) yield (d, f) -> build(d, f)).toMap

  /** The event of the transit that lands on frame c (wrapped). */
  def event(dancer: Dancer, foot: Foot, landingFrame: Int): HeelEvent = plans((dancer, foot))(Math.floorMod(landingFrame, n))._2

  /** Is the heel raised (held) when the transit that lands on frame c starts? */
  def raisedBefore(dancer: Dancer, foot: Foot, landingFrame: Int): Boolean = plans((dancer, foot))(Math.floorMod(landingFrame, n))._1

  private def angleIn(dancer: Dancer, foot: Foot, c: Int, p: Double): Double =
    val (before, ev) = plans((dancer, foot))(Math.floorMod(c, n))
    ev match
      case HeelEvent.Rise => FootModel.heelRaiseAngle(p)
      case HeelEvent.Fall => FootModel.heelLowerAngle(p)
      case HeelEvent.Hold => if before then FootModel.RaiseAngleRad else 0.0

  /** The heel angle of the figure's own plan (before the pause rule), radians. */
  private def plannedAngle(beat: Double, dancer: Dancer, foot: Foot): Double =
    if KoordinationHeels.appliesTo(timeline) then KoordinationHeels.angle(timeline, beat, dancer, foot)
    else
      val n0 = n.toDouble
      val b  = ((beat % n0) + n0) % n0
      val c  = math.ceil(b - 1e-9).toInt // the frame this transit lands on (beat on a count: that count, landed)
      val p  = b - (c - 1)               // progress of the transit, 1.0 when landed
      angleIn(dancer, foot, c, p)

  /** PAUSES (Marko, 19:41): on a pause (counts 4 and 8) the weight stays on the foot that took it on the count before
    * (3 or 7). That weighted foot stays flat, exactly as on 3 or 7; the other (free) foot stays raised, heel up and ball
    * on the floor (full RaiseAngleRad, 22 degrees), through the whole pause, and does not come down. This holds for every
    * figure, Koordination included (where both feet used to be flat on 4 and 8).
    *
    * Into the pause the heel moves from its planned angle on the count before to the pause angle in the second half of that
    * transit; out of the pause it moves from the pause angle to the planned angle of the next count in the second half of
    * the next transit (as every heel rise and fall does), so it holds through the first half after the pause. Between two pauses it
    * holds the pause angle. Outside these transits the planned angle is unchanged.
    */
  private def isPause(frame: Int): Boolean = timeline.frame(Math.floorMod(frame, n)).leader.step.isEmpty

  private def pauseAngle(frame: Int, dancer: Dancer, foot: Foot): Double =
    val w = timeline.frame(Math.floorMod(frame, n)).dancer(dancer).weight
    if foot == w then 0.0 else FootModel.RaiseAngleRad

  private def withPauses(beat: Double, dancer: Dancer, foot: Foot): Double =
    val n0 = n.toDouble
    val b  = ((beat % n0) + n0) % n0
    val k  = math.floor(b + 1e-9).toInt // the frame landed at or before b
    val t  = b - k
    if t < 1e-9 then
      if isPause(k) then pauseAngle(k, dancer, foot) else plannedAngle(beat, dancer, foot)
    else if isPause(k) || isPause(k + 1) then
      val from = if isPause(k) then pauseAngle(k, dancer, foot) else plannedAngle(k.toDouble, dancer, foot)
      val to   = if isPause(k + 1) then pauseAngle(k + 1, dancer, foot) else plannedAngle((k + 1).toDouble, dancer, foot)
      // the change happens in the SECOND half of the transit, like every heel rise and fall (flat first half)
      from + (to - from) * Interpolation.smoothstep(math.max(0.0, (t - 0.5) / 0.5))
    else plannedAngle(beat, dancer, foot)

  /** The heel angle (radians) of a foot at a beat in the running dance (the timeline loops). */
  def angle(beat: Double, dancer: Dancer, foot: Foot): Double = withPauses(beat, dancer, foot)

  /** The heel angle during the lead-in step (from the closed start to frame 0): only the rise of the first step counts,
    * nothing was held before.
    */
  def leadInAngle(progress: Double, dancer: Dancer, foot: Foot): Double =
    if isPause(0) then
      // On2: the lead-in ends on the rest frame, which is the pause of count 8: glide into the pause angle in the second half
      pauseAngle(0, dancer, foot) * Interpolation.smoothstep(math.max(0.0, (progress - 0.5) / 0.5))
    else if KoordinationHeels.appliesTo(timeline) then KoordinationHeels.leadInAngle(timeline, progress, dancer, foot)
    else
      plans((dancer, foot))(0)._2 match
        case HeelEvent.Rise => FootModel.heelRaiseAngle(progress)
        case _              => 0.0

