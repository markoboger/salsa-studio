package salsa.engine

import salsa.dsl.*

/** Damenrechtsdrehung (lady's right turn, KS-69; Marko 21:22: the lady turns over her RIGHT shoulder, backwards): in Open
  * during the basic step the follower turns once fully over her RIGHT shoulder,
  * led by the joined hand. Pure. Beats of the 8-count: beat k shows the pose after count k + 1 (beat 4 = count 5).
  *
  *  | count | follower turn (over the right shoulder, - yaw) | leader's leading hand                          |
  *  |-------|------------------------------------------------|------------------------------------------------|
  *  | 1, 2  | 0                                              | normal joined height                            |
  *  | 3     | 0                                              | DOWN (LowHeight 0.80 m), preparation            |
  *  | 4     | 0                                              | low                                             |
  *  | 5     | -90 (quarter turn)                             | UP into the halo above her head (HaloHeight)    |
  *  | 6     | -180 (the foot around the outside, half turn)  | halo                                            |
  *  | 7     | -360 (second half turn: face to face again)    | halo                                            |
  *  | 8     | 360 = facing him                               | back to the normal height                       |
  *
  * Her feet keep her basic step; the whole turn is a rotation of her placement about her own centre, so on 6 the stepping
  * foot sweeps around the outside of the turn. The joined hands stay joined: the leader's hand goes to the target, her hand
  * to where his hand got. Multi-hand holds: the leading pair (the top pair of a crossed hold, else the first) leads the
  * turn, the other hands let go on counts 2 to 7 (free hands) and join again on 8. Only BasicStep turns (the Grundschritt).
  */
object LadyRightTurn:
  /** The direction of the turn: -1 turns her facing towards her right (over her right shoulder), which is clockwise seen from
    * above. Vec2.rotated: yaw +90 deg turns the forward vector +z to +x, the dancer's left side (x = left), so a left turn
    * is + yaw (counter-clockwise from above) and the right turn is - yaw.
    */
  val Direction: Double = -1.0
  /** The leading hand's height on 3 and 4 (m). */
  val LowHeight: Double = 0.80
  /** The halo: the joined hands above the follower's head on 5 to 7 (m). */
  val HaloHeight: Double = HandPlane.Halo.height
  /** The figures the turn is danced in. */
  val TurnFigures: Set[String] = Set("BasicStep")

  def applies(variant: FigureVariant, figureName: String, position: Position, hold: Option[HandHold]): Boolean =
    variant == FigureVariant.LadyRightTurn && position == Position.Open && hold.isDefined && TurnFigures.contains(figureName)

  private def wrap(b: Double): Double = ((b % 8.0) + 8.0) % 8.0

  private def keyed(keys: Vector[(Double, Double)], beat: Double): Double =
    val b        = wrap(beat)
    val i        = keys.lastIndexWhere(_._1 <= b)
    val (b0, v0) = keys(i)
    val (b1, v1) = keys(math.min(i + 1, keys.size - 1))
    if b1 <= b0 then v0 else v0 + (v1 - v0) * Interpolation.smoothstep((b - b0) / (b1 - b0))

  /** The turn in degrees per beat (key beats; smooth in between). */
  val TurnKeys: Vector[(Double, Double)] = Vector(0.0 -> 0.0, 3.0 -> 0.0, 4.0 -> 90.0, 5.0 -> 180.0, 6.0 -> 360.0, 8.0 -> 360.0)
  def turnDeg(beat: Double): Double = Direction * keyed(TurnKeys, beat)

  /** How far the leading hand has moved over her head (0 between the partners, 1 above her centre). */
  val HaloKeys: Vector[(Double, Double)] = Vector(0.0 -> 0.0, 3.0 -> 0.0, 4.0 -> 1.0, 6.0 -> 1.0, 7.0 -> 0.0, 8.0 -> 0.0)
  def haloWeight(beat: Double): Double = keyed(HaloKeys, beat)

  /** The leading hand's height at a beat; normal: the joined height of the hold. */
  def handHeight(beat: Double, normal: Double): Double =
    keyed(Vector(0.0 -> normal, 1.0 -> normal, 2.0 -> LowHeight, 3.0 -> LowHeight, 4.0 -> HaloHeight, 6.0 -> HaloHeight, 7.0 -> normal, 8.0 -> normal), beat)

  /** How far the low hand comes in towards the leader's shoulder on 3 and 4 (share of the way). 0: tried 0.4, but then her
    * arm no longer reaches; in Open both arms are almost stretched, so the low point is limited by the partners' reach.
    */
  val LowPull: Double = 0.0
  /** 1 on counts 3 and 4 (the low hand), 0 elsewhere, smooth in between. */
  def lowWeight(beat: Double): Double = keyed(Vector(0.0 -> 0.0, 1.0 -> 0.0, 2.0 -> 1.0, 3.0 -> 1.0, 4.0 -> 0.0, 8.0 -> 0.0), beat)

  /** Counts 2 to 7: the hands that do not lead let go. */
  def otherHandsFree(beat: Double): Boolean = { val b = wrap(beat); b > 1.0 && b < 7.0 }

  /** The follower's feet turned: her placement rotated about her centre by the turn angle (- = over her right shoulder). */
  def turnFeet(fp: FootPose, beat: Double, towards: Vec2 = Vec2.Zero): FootPose =
    val d    = towards - fp.placement.anchor
    val dir  = if d.length < 1e-9 then Vec2.Zero else d * (1.0 / d.length)
    val step = dir * (Approach * haloWeight(beat)) // she steps in towards him while his hand is up (see Approach)
    fp.copy(placement = fp.placement.copy(anchor = fp.placement.anchor + step, yaw = fp.placement.yaw + math.toRadians(turnDeg(beat))))

  /** How far she comes in towards him while the hand is up (m): in Open the partners stand about 0.8 m apart and his arm
    * reaches 0.63 m from the shoulder, too short to go around her head. She steps in (smoothly with the halo weight, out
    * again on 8) so his hand can circle her head at halo level; her feet turn on their spot as before.
    */
  val Approach: Double = 0.34

  /** The pair that leads the turn: (leader's hand, follower's hand). */
  def leadingPair(hold: HandHold): (Hand, Hand) =
    val lh = hold.top.getOrElse(hold.pairs.head._1)
    hold match
      case HandHold.RightRight | HandHold.LeftLeft | HandHold.CrossHandsRightUp | HandHold.CrossHandsLeftUp => (lh, lh)
      case _                                                                                               => (lh, if lh == Hand.Left then Hand.Right else Hand.Left)

  private def free(p: DancerPose, d: Dancer, h: Hand): ArmPose =
    ArmSolver.solve(BodyAnchors.shoulderLocal(p, h), HandHoldPose.freeHandTarget(p, d, h), h)

  /** Radius of the circle the leading hand sweeps around her head centre, seen from above (m). */
  val CircleRadius: Double = 0.10
  /** The least distance between a hand and her head (the head sphere, HeadRadius), whatever the hand does (m). */
  val MinHeadClearance: Double = 0.03

  /** Extra distance the target keeps beyond MinHeadClearance, so the hands still clear her head after the arms' reach limits
    * moved them a little (m).
    */
  val KeepClearMargin: Double = 0.035

  /** Her head centre in the world (the sweep circles around it). */
  def headCentre(follower: DancerPose): Vec3 =
    Vec3.toWorld(follower.placement, follower.pelvis + Vec3(0, Proportions.HeadCenterAbovePelvis, 0))

  /** The distance of a world point to her head's surface (negative: inside the head). */
  def clearance(follower: DancerPose, point: Vec3): Double = point.distance(headCentre(follower)) - Proportions.HeadRadius

  /** The sweep angle of the leading hand around her head, seen from above, in degrees from where it started (the direction
    * from her head to his normal hand): it follows her turn exactly, so a right turn sweeps clockwise (negative) once.
    */
  def sweepDeg(beat: Double): Double = turnDeg(beat)

  /** The leader's leading-hand target (world) at a beat: from his normal hand up and over to a circle of CircleRadius around
    * her head centre at halo height (HaloHeight, just above her head), once around with her turn, then back.
    */
  def leadTarget(hold: HandHold, leader: DancerPose, follower: DancerPose, beat: Double): Vec3 =
    val normal = HandHoldPose.arms(hold, leader, unturned(follower, beat))
    val (lh, _) = leadingPair(hold)
    val base = HandHoldPose.targets(normal, leader, follower)
      .getOrElse(HandRef(Dancer.Leader, lh), Vec3.toWorld(leader.placement, BodyAnchors.shoulderLocal(leader, lh)))
    val head  = headCentre(follower)
    val w     = haloWeight(beat)
    val theta = math.atan2(base.x - head.x, base.z - head.z) + math.toRadians(sweepDeg(beat)) // clockwise from above: x = sin, z = cos
    val onCircle = Vec3(head.x + CircleRadius * math.sin(theta), 0.0, head.z + CircleRadius * math.cos(theta))
    keepClear(follower, Vec3(base.x + (onCircle.x - base.x) * w, handHeight(beat, base.y), base.z + (onCircle.z - base.z) * w))

  /** She without the turn (her placement turned back): the hand the hold normally joins, the reference of the sweep. */
  def unturned(f: DancerPose, beat: Double): DancerPose =
    f.copy(placement = f.placement.copy(yaw = f.placement.yaw - math.toRadians(turnDeg(beat))))

  /** A point moved straight away from her head centre if it is closer than HeadRadius + MinHeadClearance (the hand never
    * touches her head on its way up).
    */
  def keepClear(follower: DancerPose, point: Vec3): Vec3 =
    val c = headCentre(follower)
    val d = point - c
    val min = Proportions.HeadRadius + MinHeadClearance + KeepClearMargin
    if d.length >= min then point else if d.length < 1e-9 then c + Vec3(0, min, 0) else c + d * (min / d.length)

  /** Her left hand goes up to the same halo level (dancer-local target: beside and a little in front of her head) and
    * stays there, in the same posture relative to her body, through the turn (weight haloWeight).
    */
  def raisedLeftTarget(p: DancerPose): Vec3 = Vec3(p.pelvis.x + 0.24, HaloHeight, p.pelvis.z + 0.04)

  /** The arms of both dancers during the turn. */
  def arms(hold: HandHold, leader: DancerPose, follower: DancerPose, beat: Double): HoldArms =
    val normal   = HandHoldPose.arms(hold, leader, unturned(follower, beat))
    val (lh, fh) = leadingPair(hold)
    val target   = leadTarget(hold, leader, follower, beat)
    val lArm     = ArmSolver.solve(BodyAnchors.shoulderLocal(leader, lh), Vec3.toLocal(leader.placement, target), lh)
    val reached  = Vec3.toWorld(leader.placement, lArm.hand)
    val fArm     = ArmSolver.solve(BodyAnchors.shoulderLocal(follower, fh), Vec3.toLocal(follower.placement, reached), fh)
    // where she could not quite reach his hand, his hand meets hers (the hands stay joined)
    val met      = Vec3.toWorld(follower.placement, fArm.hand)
    val lArm2    = ArmSolver.solve(BodyAnchors.shoulderLocal(leader, lh), Vec3.toLocal(leader.placement, met), lh)
    val w        = haloWeight(beat)
    def raisedLeft: ArmPose =
      val free = HandHoldPose.freeHandTarget(follower, Dancer.Follower, Hand.Left)
      ArmSolver.solve(BodyAnchors.shoulderLocal(follower, Hand.Left), free.lerp(raisedLeftTarget(follower), w), Hand.Left)
    def pair(d: Dancer, p: DancerPose, n: ArmPair, lead: Hand, leadArm: ArmPose): ArmPair =
      def arm(h: Hand): Option[ArmPose] =
        if h == lead then Some(leadArm)
        else if d == Dancer.Follower && h == Hand.Left && otherHandsFree(beat) then Some(raisedLeft) // her left hand rises with his
        else if otherHandsFree(beat) then Some(free(p, d, h))
        else n(h)
      ArmPair(arm(Hand.Left), arm(Hand.Right))
    HoldArms(pair(Dancer.Leader, leader, normal.leader, lh, lArm2), pair(Dancer.Follower, follower, normal.follower, fh, fArm), normal.adjustments)
