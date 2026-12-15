package salsa.engine

import salsa.dsl.*
import scala.util.chaining.*

final case class ScenePose(beat: Double, count: Int, frame: Frame, leader: DancerPose, follower: DancerPose)

/** The static pose a dance starts from: the feet of both dancers before the first step. */
final case class LeadIn(leader: FootPose, follower: FootPose):
  def dancer(d: Dancer): FootPose = if d == Dancer.Leader then leader else follower

/** Evaluates a timeline at any (fractional) beat. Frame k is the pose exactly on beat k; between two beats
  * the feet travel with an ease-in/out so the stepping foot lands on the beat, lifted a little in between.
  *
  * With a lead-in (a static start pose) the beats in [-1, 0) lead from that pose to frame 0, the pose after
  * count 1: beat -1 shows the start pose exactly (heels as given), beat 0 the first landed step. Later beats
  * wrap around the timeline as usual. The heel state is carried unchanged through the whole dance.
  *
  * Torso: while dancing, the torso, shoulders, head and arm anchors are held still sideways, in rotation and in
  * height; they only travel forward and back with the hips (DancerPose.pelvis = the standing pelvis plus the
  * forward/back hip offset). The hips move over the weight foot (HipMotion).
  *
  * Heels: the chosen heel states are the base. On a forward step (a step with Move.isForward, including the opening
  * half step of the lead-in) the BACK foot stays planted and its heel is Raised, the dancer standing on its ball
  * (HeelState.Raised, FootModel.RaiseAngleDeg): from just after the previous beat, while the stepping foot travels,
  * until the next beat. The foot does not move. Still open (left as is): whether the heel comes down when the weight
  * returns on the next count (now: it is back to the chosen state as soon as the step's count is over), and whether a
  * backward step lifts the front foot's heel (now: it does not). The closing step of an ending uses the chosen states.
  *
  * The ending: with a lead-in, poseAt(beat, endAt) leads from the rest frame at beat endAt (see endBeatAfter) back to
  * the static start pose over EndBeats, the closing step back to the closed stance (the mirror of the lead-in).
  * With a figure stance of half a cell that closing step is the same 12 cm half step as the opening one.
  */
final class TimelinePlayer(
    val timeline: Timeline,
    solver: BodySolver = SimpleBodySolver(),
    val leadIn: Option[LeadIn] = None,
    val heels: CoupleHeels = CoupleHeels.Flat,
    /** The beat (a multiple of the timeline length) from which a travelling figure counts its bars: the couple is at its
      * start spot on this bar and one loopShift further on every following bar. 0 for a fresh dance; the bar of a figure
      * switch (Main.applyAtBar), so a travel starts where the switch happens.
      */
    val origin: Double = 0.0,
    /** The edit-mode footprint edits (FootprintEdits): those of this figure, timing and footprintVariant move and turn the
      * feet the dance steps onto (see withFootprintEdits). Empty: the figure as written.
      */
    val footprintEdits: FootprintEdits = FootprintEdits.Empty,
    /** The figure variant of the footprint keys ("" for none, "LadyRightTurn" for the Damenrechtsdrehung). */
    val footprintVariant: String = ""
):
  /** The same player counting the travel from another bar (see origin). */
  def withOrigin(o: Double): TimelinePlayer = TimelinePlayer(timeline, solver, leadIn, heels, o, footprintEdits, footprintVariant)

  /** The same player dancing the footprint edits: a moved or turned footprint is where the foot really lands. The edit of
    * the step on beat j (FootprintKey) holds for that foot from beat j until its next step; between the beats the edited
    * feet interpolate like every step (and fade in over the lead-in and out over the ending), so the leg IK, the hips and
    * the weight transfer follow the edited spots. Applied per dancer on the solved foot targets (after the follower's
    * footwork is derived), so it holds for both dancers, travelling figures and the Damenrechtsdrehung.
    * The contact (Step, Tap, Tipp) stays a display annotation: the weight transfer does not change with it.
    */
  def withFootprintEdits(edits: FootprintEdits, variant: String): TimelinePlayer =
    TimelinePlayer(timeline, solver, leadIn, heels, origin, edits, variant)

  /** Per dancer and foot, the footprint edit in force on each beat of the cycle (the edit of that foot's latest step);
    * empty when this figure has no edits.
    */
  private val footTrack: Map[(Dancer, Foot), Vector[FootprintEdit]] =
    val mine = footprintEdits.byKey.filter((k, _) => k.figure == timeline.figureName && k.timing == timeline.timing && k.variant == footprintVariant)
    if mine.isEmpty then Map.empty
    else
      val n = timeline.beats
      (for d <- Dancer.values.toVector; f <- Foot.values.toVector yield
        (d, f) -> Vector.tabulate(n) { i =>
          (0 until n).iterator.map(back => Math.floorMod(i - back, n))
            .find(j => timeline.frame(j).dancer(d).step.exists(_.foot == f))
            .flatMap(j => mine.get(FootprintKey(timeline.figureName, timeline.timing, d, j, footprintVariant)))
            .getOrElse(FootprintEdit())
        }).toMap

  /** Does this player dance any footprint edits? */
  def hasFootEdits: Boolean = footTrack.nonEmpty

  /** The footprint edit (offset of the footprint centre, dancer-local, and turn) in force for a foot at a beat, interpolated
    * between the beats; faded in over the lead-in and out over the ending.
    */
  def footEditAt(beat: Double, dancer: Dancer, foot: Foot, endAt: Option[Double] = None): FootprintEdit =
    footTrack.get((dancer, foot)).fold(FootprintEdit()) { track =>
      def at(i: Int) = track(Math.floorMod(i, track.size))
      def mix(a: FootprintEdit, b: FootprintEdit, t: Double) =
        FootprintEdit(a.offset.lerp(b.offset, t), Interpolation.lerp(a.yaw, b.yaw, t))
      def dance(b: Double) =
        val k = math.floor(b).toInt
        mix(at(k), at(k + 1), Interpolation.smoothstep(b - k))
      leadIn match
        case Some(_) if endAt.exists(beat >= _) =>
          mix(dance(endAt.get), FootprintEdit(), Interpolation.smoothstep(math.min(1.0, (beat - endAt.get) / EndBeats)))
        case Some(_) if beat >= -LeadInBeats && beat < 0.0 =>
          mix(FootprintEdit(), at(0), Interpolation.smoothstep(beat + LeadInBeats))
        case Some(_) if beat < -LeadInBeats => FootprintEdit()
        case _ => dance(beat)
    }

  /** The feet with the footprint edits: each ankle shifted so that the footprint centre (Footprints.CentreAhead ahead of the
    * ankle along the foot) moves by the edit's offset and the foot turns by its yaw about that centre; pivot is the foot's
    * own turn (yaw relative to the body) before the edit.
    */
  private def withFootEdits(feet: FootPose, beat: Double, dancer: Dancer, endAt: Option[Double], pivotL: Double = 0.0, pivotR: Double = 0.0): FootPose =
    if footTrack.isEmpty then feet
    else
      def shift(f: Foot, pivot: Double): Vec3 =
        val e = footEditAt(beat, dancer, f, endAt)
        val c = Vec2(0, Footprints.CentreAhead)
        val d = e.offset + c.rotated(pivot) - c.rotated(pivot + e.yaw)
        Vec3(d.x, 0.0, d.z)
      feet.copy(left = feet.left + shift(Foot.Left, pivotL), right = feet.right + shift(Foot.Right, pivotR))

  /** A solved pose with the feet turned by the footprint edits. */
  private def withFootYaws(p: DancerPose, beat: Double, dancer: Dancer, endAt: Option[Double]): DancerPose =
    if footTrack.isEmpty then p
    else p.copy(leftFootYaw = p.leftFootYaw + footEditAt(beat, dancer, Foot.Left, endAt).yaw,
      rightFootYaw = p.rightFootYaw + footEditAt(beat, dancer, Foot.Right, endAt).yaw)

  /** How far a dancer's feet have moved (dancer-local) after one loop of the timeline. Zero for every figure that closes;
    * only a figure written in relative steps (Move.Cells and rocks, e.g. Koordination Adelante / Atras) can travel: then it
    * is the sum of its steps per foot (both feet travel the same; the left foot's sum is used).
    */
  val loopShift: Map[Dancer, Vec2] = Dancer.values.map { d =>
    val steps    = timeline.frames.flatMap(_.dancer(d).step)
    val relative = steps.forall(s => s.move match
      case Move.Cells(_) | Move.Rock | Move.Replace => true
      case _                                        => false)
    def sum(f: Foot) = steps.filter(_.foot == f).map(_.move).collect { case Move.Cells(n) => n }.sum * Timeline.CellSize
    d -> (if relative && math.abs(sum(Foot.Left) - sum(Foot.Right)) < 1e-9 then Vec2(0, sum(Foot.Left)) else Vec2(0, 0))
  }.toMap

  /** Does this timeline travel (a non-zero loopShift)? */
  def travels: Boolean = loopShift.values.exists(_.length > 1e-12)

  /** The dancer-local offset of frame index k (unwrapped beat index): one loopShift per completed loop since origin. The
    * loop seam is between the frame after count 8 and the frame of count 1 (with On2 inside the timeline).
    */
  def loopOffset(k: Int, dancer: Dancer): Vec2 =
    val n   = timeline.beats
    val off = timing0
    loopShift(dancer) * math.floor((k - off - origin) / n).toDouble

  private def timing0: Int = timeline.timing.offset % timeline.beats

  /** The dancer-local glide of a travelling figure at a beat: the loop shift spread evenly over the bars since origin. */
  def travelProgress(beat: Double, dancer: Dancer): Vec2 =
    loopShift(dancer) * ((beat - timing0 - origin) / timeline.beats)

  /** Where the couple's travel has got to at a beat (world, smooth: the loop shift spread evenly over the bar), for a
    * camera that follows the couple. Zero for figures that do not travel; frozen from endAt on (the ending).
    */
  def travelAt(beat: Double, endAt: Option[Double] = None): Vec2 =
    if !travels then Vec2(0, 0)
    else
      val b   = endAt.fold(beat)(e => math.min(beat, e))
      val yaw = timeline.frame(0).leader.placement.yaw
      loopShift(Dancer.Leader).rotated(yaw) * ((b - timing0 - origin) / timeline.beats)

  val FootLift: Double = 0.07
  /** Length of the lead-in from the static start pose to the first step, in beats. */
  val LeadInBeats: Double = 1.0

  /** Length of the closing step from the rest stance back to the static pose, in beats. */
  val EndBeats: Double = 1.0

  /** The first beat at or after beat on which the figure is at rest (the frame after count 8): where Stop finishes
    * the 8-count before the closing step begins.
    */
  def endBeatAfter(beat: Double): Double =
    val n    = timeline.beats.toDouble
    val rest = timeline.restFrame.toDouble
    rest + math.ceil((beat - rest) / n - 1e-9) * n

  def wrap(beat: Double): Double =
    val n = timeline.beats.toDouble
    ((beat % n) + n) % n

  def footPoseAt(beat: Double, dancer: Dancer): FootPose =
    val k    = math.floor(beat).toInt // unwrapped: a travelling figure adds its loop offset per bar
    val t    = Interpolation.smoothstep(beat - k)
    val from = timeline.frame(k).dancer(dancer)
    val to   = timeline.frame(k + 1).dancer(dancer)
    val offA = loopOffset(k, dancer)
    val offZ = loopOffset(k + 1, dancer)
    // a travelling figure: the body (placement) glides on evenly by the loop shift per bar, the feet land exactly on their
    // travelled spots (their dancer-local positions are taken back by the same glide)
    val glide = travelProgress(beat, dancer)
    def foot(f: Foot): Vec3 =
      val a    = from.foot(f) + offA
      val z    = to.foot(f) + offZ
      val lift = if (z - a).length > 1e-9 then FootLift * math.sin(math.Pi * t) else 0.0
      Vec3.floor(a.lerp(z, t) - glide, lift)
    def w(fr: DancerFrame) = if fr.weight == Foot.Right then 1.0 else 0.0
    val placement0 = Placement(
      from.placement.anchor.lerp(to.placement.anchor, t),
      Interpolation.lerpAngle(from.placement.yaw, to.placement.yaw, t)
    )
    val placement = placement0.copy(anchor = placement0.anchor + glide.rotated(placement0.yaw))
    val frame0 = timeline.frame(k)
    FootPose(
      placement, foot(Foot.Left), foot(Foot.Right), Interpolation.lerp(w(from), w(to), t),
      frame0.position.footOffset(dancer).x,
      frame0.position.torsoShift(dancer)
    )

  /** The feet between the start pose (beat -1) and frame 0 (beat 0). */
  private def leadInFootPose(beat: Double, from: LeadIn, dancer: Dancer): FootPose =
    val t    = Interpolation.smoothstep(beat + LeadInBeats)
    val a    = from.dancer(dancer)
    val z    = footPoseAt(0.0, dancer)
    def foot(x: Vec3, y: Vec3): Vec3 =
      val lift = if (y - x).length > 1e-9 then FootLift * math.sin(math.Pi * t) else 0.0
      val p = x.lerp(y, t)
      p.copy(y = p.y + lift)
    FootPose(
      Placement(a.placement.anchor.lerp(z.placement.anchor, t), Interpolation.lerpAngle(a.placement.yaw, z.placement.yaw, t)),
      foot(a.left, z.left), foot(a.right, z.right),
      Interpolation.lerp(a.weightOnRight, z.weightOnRight, t),
      z.stanceOffset, z.torsoShift
    )

  /** The feet between the rest frame at beat endAt and the static start pose (the closing step). */
  private def endFootPose(beat: Double, endAt: Double, to: LeadIn, dancer: Dancer): FootPose =
    val t = Interpolation.smoothstep(math.min(1.0, (beat - endAt) / EndBeats))
    val a = footPoseAt(endAt, dancer)
    // a travelling dance closes where it has got to (the start pose moved by the travel), not back at the start spot
    val o = loopOffset(math.round(endAt).toInt, dancer)
    val z0 = to.dancer(dancer)
    val z = z0.copy(placement = z0.placement.copy(anchor = z0.placement.anchor + o.rotated(z0.placement.yaw)))
    def foot(x: Vec3, y: Vec3): Vec3 =
      val lift = if (y - x).length > 1e-9 then FootLift * math.sin(math.Pi * t) else 0.0
      val p    = x.lerp(y, t)
      p.copy(y = p.y + lift)
    FootPose(
      Placement(a.placement.anchor.lerp(z.placement.anchor, t), Interpolation.lerpAngle(a.placement.yaw, z.placement.yaw, t)),
      foot(a.left, z.left), foot(a.right, z.right),
      Interpolation.lerp(a.weightOnRight, z.weightOnRight, t),
      z.stanceOffset, z.torsoShift
    )

  private def feetAt(beat: Double, dancer: Dancer, endAt: Option[Double]): FootPose = leadIn match
    case Some(li) if endAt.exists(beat >= _)            => endFootPose(beat, endAt.get, li, dancer)
    case Some(li) if beat >= -LeadInBeats && beat < 0.0 => leadInFootPose(beat, li, dancer)
    case _                                              => footPoseAt(beat, dancer)

  /** The foot that stays planted on its ball while the other steps forward at this beat: the back foot of a forward
    * step in progress or just landed (the step that lands on ceil(beat)); None otherwise. Not at the start pose (beat -1 and
    * before with a lead-in) and not in the ending.
    */
  def plantedBackFoot(beat: Double, dancer: Dancer, endAt: Option[Double] = None): Option[Foot] =
    val atStart = leadIn.isDefined && beat <= -LeadInBeats
    val ending  = leadIn.isDefined && endAt.exists(beat >= _)
    if atStart || ending then None
    else timeline.frame(math.ceil(beat).toInt).dancer(dancer).step.filter(_.move.isForward).map(_.foot.other)

  /** Dancer-local z of the centre of the figure's rest stance (midpoint of both feet in the rest frame): the hips move
    * forward and back symmetrically about it (FootPose.restCentreZ, HipMotion.shift).
    */
  def restCentreZ(dancer: Dancer): Double = restCentres(dancer)
  /** How far the dance is under way (0 .. 1): 0 in the static start pose, rising through the lead-in, 1 while dancing,
    * falling back to 0 with the closing step; the rest stance centre applies in that share, so the standing pose is
    * unchanged (the hips centred under it).
    */
  def dancing(beat: Double, endAt: Option[Double] = None): Double = leadIn match
    case None => 1.0
    case Some(_) if endAt.exists(beat >= _) => 1.0 - Interpolation.smoothstep(math.min(1.0, (beat - endAt.get) / EndBeats))
    case Some(_) if beat <= -LeadInBeats    => 0.0
    case Some(_) if beat < 0.0              => Interpolation.smoothstep(beat + LeadInBeats)
    case _                                  => 1.0
  private lazy val restCentres: Map[Dancer, Double] = Dancer.values.map { d =>
    val fr = timeline.frame(timeline.restFrame).dancer(d)
    d -> (fr.foot(Foot.Left).z + fr.foot(Foot.Right).z) / 2
  }.toMap

  /** The heel plan of the figure: which heel is up when (see HeelPlan). */
  val heelPlan: HeelPlan = HeelPlan(timeline)

  /** The heel angles (radians) of a dancer at a beat: the chosen (base) states give the full angle where the heel is chosen
    * raised; on top of that the plan raises the planted foot of a forward or backward step (second half of the step),
    * holds it, and lowers it on the return step. Not at the start pose and not in the ending.
    */
  def heelAnglesAt(beat: Double, dancer: Dancer, base: CoupleHeels = heels, endAt: Option[Double] = None): HeelAngles =
    val b       = base.of(dancer)
    val atStart = leadIn.isDefined && beat <= -LeadInBeats
    val ending  = leadIn.isDefined && endAt.exists(beat >= _)
    val inLead  = leadIn.isDefined && beat > -LeadInBeats && beat < 0.0
    def dyn(f: Foot): Double =
      if atStart || ending then 0.0
      else if inLead then heelPlan.leadInAngle(beat + LeadInBeats, dancer, f)
      else heelPlan.angle(beat, dancer, f)
    HeelAngles(math.max(FootModel.angle(b.left), dyn(Foot.Left)), math.max(FootModel.angle(b.right), dyn(Foot.Right)))

  /** The heels shown for a dancer at a beat: Raised wherever the heel is up (chosen, or by the plan), else the chosen state. */
  def heelsAt(beat: Double, dancer: Dancer, base: CoupleHeels = heels, endAt: Option[Double] = None): FootHeels =
    val b = base.of(dancer)
    val a = heelAnglesAt(beat, dancer, base, endAt)
    def st(s: HeelState, ang: Double) = if ang > 0.0 then HeelState.Raised else s
    FootHeels(st(b.left, a.left), st(b.right, a.right))

  /** A solved pose with the heels of the beat: the heel states, and the continuous angles unless they are just the angles of
    * the states (flat or fully raised), so that a pose without any heel movement equals the static pose.
    */
  private def withHeels(pose: DancerPose, beat: Double, dancer: Dancer, base: CoupleHeels, endAt: Option[Double]): DancerPose =
    val h = heelsAt(beat, dancer, base, endAt)
    val a = heelAnglesAt(beat, dancer, base, endAt)
    pose.copy(heels = h, heelAngles = Option.when(a != HeelAngles.of(h))(a))

  /** The scene at a beat; with endAt (see endBeatAfter) the dance ends there: from that beat the feet go back to the
    * static start pose with the closing step.
    */
  def poseAt(beat: Double, endAt: Option[Double] = None, baseHeels: CoupleHeels = heels, handHold: Option[HandHold] = None, variant: FigureVariant = FigureVariant.NoFigure): ScenePose =
    val ending   = leadIn.isDefined && endAt.exists(beat >= _)
    val inLeadIn = !ending && leadIn.isDefined && beat >= -LeadInBeats && beat < 0.0
    val b = if inLeadIn then 0.0 else if ending then timeline.restFrame.toDouble else wrap(beat)
    val frame = timeline.frame(math.floor(b).toInt)
    // the Damenrechtsdrehung (Figur dropdown): in Open in the basic step the follower turns, led by the joined hand (LadyRightTurn)
    val turnBeat = beat - timeline.timing.offset
    val turning  = !ending && !inLeadIn && LadyRightTurn.applies(variant, timeline.figureName, frame.position, handHold)
    val leader   = solver.solve(withFootEdits(feetAt(beat, Dancer.Leader, endAt), beat, Dancer.Leader, endAt).copy(stillTorso = true, restCentreZ = restCentreZ(Dancer.Leader) * dancing(beat, endAt))).pipe(CucarachaTorso.follow(timeline, Dancer.Leader)).pipe(HipTilt.follow(timeline)).pipe(withHeels(_, beat, Dancer.Leader, baseHeels, endAt)).pipe(withFootYaws(_, beat, Dancer.Leader, endAt))
    // the Damenrechtsdrehung's footwork (LadyRightTurn.footwork) replaces her feet on counts 3 to 8; then she turns about her centre
    val fFeet0 = feetAt(beat, Dancer.Follower, endAt)
    val fwork =
      if turning then Some(LadyRightTurn.footwork(fFeet0, turnBeat, b => footPoseAt(b + timeline.timing.offset, Dancer.Follower), feetAt(beat, Dancer.Leader, endAt).placement.anchor)) else None
    val fFeet1 = fwork.map(_.feet).getOrElse(fFeet0)
    val fFeet2 = if turning then LadyRightTurn.turnFeet(fFeet1, turnBeat, feetAt(beat, Dancer.Leader, endAt).placement.anchor) else fFeet1
    // the footprint edits on her derived feet (after the footwork and the turn), turned about the footprint centre
    val fFeet = withFootEdits(fFeet2, beat, Dancer.Follower, endAt, fwork.fold(0.0)(_.leftYaw), fwork.fold(0.0)(_.rightYaw))
    val follower = solver.solve(fFeet.copy(stillTorso = true, restCentreZ = restCentreZ(Dancer.Follower) * dancing(beat, endAt))).pipe(CucarachaTorso.follow(timeline, Dancer.Follower)).pipe(HipTilt.follow(timeline)).pipe(withHeels(_, beat, Dancer.Follower, baseHeels, endAt)).pipe(p => fwork.fold(p)(f => LadyRightTurn.keepReach(LadyRightTurn.overLeft(LadyRightTurn.pivot(p, f), fFeet, turnBeat), fFeet))).pipe(withFootYaws(_, beat, Dancer.Follower, endAt))
    // in Open the chosen hand hold (Handhaltung dropdown) drives the arms; every other position keeps its holds
    val arms     = (if turning then Some(LadyRightTurn.arms(handHold.get, leader, follower, turnBeat)) else HandHoldPose.armsIn(frame.position, handHold, leader, follower)).getOrElse(HoldSolver.solve(frame.holds, frame.position.followerRule, leader, follower, frame.position.highArms, frame.position.relaxedJoinedHold, frame.position.cuddleEmbrace, frame.position.sweetheartEmbrace, frame.position.sieteFollowerHold, PairGeometry.of(frame.position)))
    val by       = CoupleShift.offset(frame.position)
    ScenePose(
      beat,
      ClickTrack.countOf(math.floor(beat).toLong),
      frame,
      CoupleShift.shift(leader.withArms(arms.leader), by),
      CoupleShift.shift(follower.withArms(arms.follower), by)
    )
