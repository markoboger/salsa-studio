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
  *  | 5     | -120                                           | UP into the halo above her head (HaloHeight)    |
  *  | 6     | -240                                           | halo                                            |
  *  | 7     | -360 (face to face again)                      | halo                                            |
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
  val TurnKeys: Vector[(Double, Double)] = Vector(0.0 -> 0.0, 3.0 -> 0.0, 4.0 -> 120.0, 5.0 -> 240.0, 6.0 -> 360.0, 8.0 -> 360.0)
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
  def otherHandsFree(beat: Double): Boolean = { val b = wrap(beat); b > 1.0 && b < 6.0 }

  /** The follower's feet turned: her placement rotated about her centre by the turn angle (- = over her right shoulder). */
  def stepIn(fp: FootPose, beat: Double, towards: Vec2): Vec2 =
    val d   = towards - fp.placement.anchor
    val dir = if d.length < 1e-9 then Vec2.Zero else d * (1.0 / d.length)
    dir * (Approach * haloWeight(beat)) // she steps in towards him while his hand is up (see Approach)

  def turnFeet(fp: FootPose, beat: Double, towards: Vec2 = Vec2.Zero): FootPose =
    val step = stepIn(fp, beat, towards)
    fp.copy(placement = fp.placement.copy(anchor = fp.placement.anchor + step, yaw = fp.placement.yaw + math.toRadians(turnDeg(beat))))

  /** How far she comes in towards him while the hand is up (m): in Open the partners stand about 0.8 m apart and his arm
    * reaches 0.63 m from the shoulder, too short to go around her head. She steps in (smoothly with the halo weight, out
    * again on 8) so his hand can circle her head at halo level; her feet turn on their spot as before.
    */
  val Approach: Double = 0.34

  // ---- footwork (Marko 22:17) ----
  // Counts of the 8-count as beats: beat k = after count k + 1 (count 3 = beat 2 ... count 8 = beat 7, count 1 of the next bar = beat 8).
  //   counts 1, 2 (beats 0, 1): her basic step
  //   count 3 (beat 2): her right foot steps forward as in the basic step, opened 45 degrees to the right, lifted a little more
  //   count 4 (beat 3): pause
  //   count 5 (beat 4): she is turned 135 degrees on the ball of the right foot (it bears the weight); the left foot is lifted and
  //                     placed beside it, parallel
  //   count 6 (beat 5): she turns on the ball of the right foot to -360 degrees (facing him again); the left foot is carried in the air
  //   count 7 (beat 6): the left foot is placed back on its original spot (the basic stance), closing the feet; weight over to it
  //   count 8 (beat 7): hold
  //   count 1 (beat 8): the next bar's step (basic step) - the foot track runs on into it without a jump
  // The rule: a foot that bears weight never slides. During counts 5 to 8 the feet are planned in the world frame of the turn's
  // start (the ball of the standing foot is a fixed point there); each pose converts that plan to her body frame, which turns by
  // the turn angle and moves in by the step-in. A foot only travels while it is lifted, from one placement to the next.
  val FootLift: Double = 0.07
  /** Count 3: the extra lift of her right foot while it steps forward and opens (m). */
  val StepLift: Double = 0.05
  /** Count 3: the right foot lands opened by this angle (degrees to the right: negative = clockwise from above). */
  val OpenDeg: Double = -45.0
  /** Count 3: her right foot's forward step is this much shorter than the basic step's (m), so the left foot can pass in front. */
  val StepShort: Double = 0.06
  /** Count 5: the left foot is placed this far behind the right foot's ball (one grid box, m). */
  val BesideBack: Double = 0.24
  /** Count 5: the right foot is placed this far to the right of the left foot's ball (m), parallel to it. */
  val BesideDx: Double = 0.15
  /** Count 6: the left foot lands this far in front of the right foot's ball, after going round its outside (m). */
  val LandFront: Double = 0.26

  /** The ankle for a foot turned by yaw about its ball: the ankle moves so the ball (crease) stays where it is for yaw 0. */
  def ankleForYaw(ankle0: Vec3, yaw: Double): Vec3 =
    val c = FootModel.CreaseZ
    Vec3(ankle0.x - c * math.sin(yaw), ankle0.y, ankle0.z + c - c * math.cos(yaw))

  /** The foot's ball (crease) in x, z for an ankle and a foot yaw (any frame). */
  def ball(ankle: Vec3, yaw: Double): Vec2 = Vec2(ankle.x + FootModel.CreaseZ * math.sin(yaw), ankle.z + FootModel.CreaseZ * math.cos(yaw))

  /** Her feet for the count of the turn bar, in her body frame: the replaced FootPose and the feet's yaws relative to her body
    * (radians) and heel raises (0 to 1). baseAt gives her basic-step feet at any beat; towards is the leader's anchor (the step-in).
    */
  final case class Footwork(feet: FootPose, rightYaw: Double, rightHeel: Double, leftYaw: Double, leftHeel: Double)

  private def clamp01(x: Double): Double = math.max(0.0, math.min(1.0, x))

  def footwork(fp: FootPose, beat: Double, baseAt: Double => FootPose, towards: Vec2 = Vec2.Zero): Footwork =
    val w = wrap(beat)
    if w < 1.0 then Footwork(fp, 0.0, 0.0, 0.0, 0.0)
    else if w < 2.0 then
      // count 3: the basic step's forward step of the right foot, opened by 45 degrees and lifted a little more
      val t   = Interpolation.smoothstep(w - 1.0)
      val yaw = math.toRadians(OpenDeg) * t
      val a   = ankleForYaw(fp.right.copy(z = fp.right.z - StepShort * t), yaw) // a shorter step than the basic step's
      Footwork(fp.copy(right = a.copy(y = fp.right.y + StepLift * math.sin(math.Pi * t))), yaw, 0.0, 0.0, 0.0)
    else
      val origin = beat - w
      val home0  = baseAt(origin + 2.0)
      val home   = home0.copy(right = home0.right.copy(z = home0.right.z - StepShort)) // the shortened step of count 3
      val end    = baseAt(origin + 8.0)
      val k      = math.min(7, math.floor(w).toInt)
      val t      = w - k
      val c      = FootModel.CreaseZ
      val open   = math.toRadians(OpenDeg)
      k match
        case 2 => Footwork(fp.copy(left = home.left, right = ankleForYaw(home.right, open)), open, 0.0, 0.0, 0.0) // pause on count 4
        case 7 => // count 8 to 1: on into the basic step (body frame; the turn is over and she is stepped out again)
          val s  = Interpolation.smoothstep(t)
          val r0 = home.right.lerp(end.right, s)
          val rl = if (end.right - home.right).length > 1e-9 then FootLift * math.sin(math.Pi * s) else 0.0
          Footwork(fp.copy(left = home.left.lerp(end.left, s), right = r0.copy(y = r0.y + rl)), 0.0, 0.0, 0.0, 0.0)
        case _ => // counts 5 to 7: planned in the world frame of the turn's start (balls fixed there), converted to her body frame
          val yaw0   = fp.placement.yaw
          val step   = stepIn(fp, beat, towards)
          val theta  = math.toRadians(turnDeg(beat))
          def th(b: Double) = math.toRadians(turnDeg(origin + b))
          val bL     = Vec2(home.left.x, home.left.z + c)  // the balls of the basic stance
          val bR     = Vec2(home.right.x, home.right.z + c)
          val th4    = th(4.0); val th5 = th(5.0)
          // a foot (ball b, world yaw psi in the plan's frame, lifted by y) as her body-frame ankle
          def body(b: Vec2, psi: Double, y: Double): Vec3 =
            val a = Vec2(b.x - c * math.sin(psi), b.z - c * math.cos(psi)).rotated(yaw0) - step
            val l = a.rotated(-(yaw0 + theta))
            Vec3(l.x, y, l.z)
          def mix(a: Vec2, b: Vec2, s: Double): Vec2 = Vec2(a.x + (b.x - a.x) * s, a.z + (b.z - a.z) * s)
          k match
            case 3 => // count 5: she turns to 135 degrees on the ball of the right foot (weighted); the left foot is lifted and placed beside it
              val s    = Interpolation.smoothstep(t)
              val rel  = open * (1.0 - Interpolation.smoothstep((w - 3.0) / 2.0)) // the opened foot closes up on its ball as she turns
              val lb   = mix(bL, bR + Vec2(BesideDx, -BesideBack).rotated(th4), s)
              Footwork(fp.copy(left = body(lb, th4 * s, FootLift * math.sin(math.Pi * s)), right = body(bR, theta + rel, 0.0), weightOnRight = 1.0), rel, Interpolation.smoothstep(t), th4 * s - theta, 0.0)
            case 4 => // count 6: the left foot goes round the OUTSIDE of the right foot, in front of her, and is placed; all her weight on it
              val rel  = open * (1.0 - Interpolation.smoothstep((w - 3.0) / 2.0))
              val thA  = th(4.4) // her angle when the left foot lands
              val l1r  = LandFront
              val l0x  = BesideDx; val l0z = -BesideBack // where count 5 put it, relative to the right ball (her turning frame)
              val l0r  = math.hypot(l0x, l0z); val phi0 = math.atan2(l0x, l0z)
              val l1   = bR + Vec2(0.0, l1r).rotated(thA)
              val a    = clamp01(t / 0.4)
              val u    = Interpolation.smoothstep(a)
              // polar round the right ball (in her turning frame): from beside-behind it (to her left) via her left side to in front of it, never closer than LandFront: never through it
              val phi  = phi0 * (1.0 - u)
              val rad  = l0r + (l1r - l0r) * u
              val flight = bR + Vec2(rad * math.sin(phi), rad * math.cos(phi)).rotated(theta)
              val lb   = if t < 0.4 then flight else l1
              val lLift = if t < 0.4 then FootLift * math.sin(math.Pi * u) else 0.0
              val wR   = 1.0 - Interpolation.smoothstep(clamp01((t - 0.45) / 0.2)) // the weight goes over to the left foot while it lands
              val rLift = FootLift * 0.6 * Interpolation.smoothstep(clamp01((t - 0.6) / 0.15)) * (1.0 - Interpolation.smoothstep(clamp01((t - 0.9) / 0.1)))
              Footwork(fp.copy(left = body(lb, theta, lLift), right = body(bR, theta + rel, rLift), weightOnRight = wR), rel,
                1.0 - Interpolation.smoothstep(clamp01((t - 0.55) / 0.15)), 0.0, Interpolation.smoothstep(clamp01((t - 0.55) / 0.15)))
            case 5 => // count 7: her weight goes to the right foot, the left foot is lifted and placed beside it on its original spot (basic stance)
              val thA  = th(4.4)
              val l1   = bR + Vec2(0.0, LandFront).rotated(thA)
              val sM   = Interpolation.smoothstep(clamp01((t - 0.3) / 0.45))
              val lb0  = mix(l1, bL, sM)
              val lb   = Vec2(lb0.x + 0.05 * math.sin(math.Pi * sM), lb0.z)
              val wR   = Interpolation.smoothstep(clamp01(t / 0.25)) * (1.0 - Interpolation.smoothstep(clamp01((t - 0.8) / 0.2)))
              Footwork(fp.copy(left = body(lb, theta, FootLift * math.sin(math.Pi * sM)), right = body(bR, theta, 0.0), weightOnRight = wR), 0.0, 0.0, 0.0, 1.0 - Interpolation.smoothstep(clamp01(t / 0.3)))
            case _ => // count 8: the turn is over, the feet stay put in the world while she steps out again
              Footwork(fp.copy(left = body(bL, theta, 0.0), right = body(bR, theta, 0.0)), 0.0, 0.0, 0.0, 0.0)

  /** Count 6: how far her pelvis and upper body have gone over the planted left foot (0 before the left foot lands, 1 at the end of count 6);
    * held while the left foot stays planted, back over the stance by the end of count 7 (the feet are side by side again).
    */
  def overLeftWeight(beat: Double): Double = keyed(Vector(0.0 -> 0.0, 4.5 -> 0.0, 5.0 -> 1.0, 5.3 -> 1.0, 6.0 -> 0.0, 8.0 -> 0.0), beat)

  /** Her body moved horizontally over the ball of the planted left foot (weight overLeftWeight), the legs re-solved to the same feet: she stands over her
    * left foot instead of leaning towards him, which opens the distance between the partners.
    */
  def overLeft(p: DancerPose, feet: FootPose, beat: Double): DancerPose =
    import Proportions.*
    val w = overLeftWeight(beat)
    if w <= 0.0 then p
    else
      val b  = ball(feet.left, p.leftFootYaw)
      val dx = (b.x - p.pelvis.x) * w
      val dz = (b.z - p.pelvis.z) * w
      val moved = Vec3(dx, 0.0, dz)
      p.copy(
        pelvis = p.pelvis + moved,
        leftLeg = LegSolver.solve(p.leftLeg.hip + moved, feet.left + Vec3(0, AnkleHeight, 0), Thigh, Shin, Vec3(0, 0, 1)),
        rightLeg = LegSolver.solve(p.rightLeg.hip + moved, feet.right + Vec3(0, AnkleHeight, 0), Thigh, Shin, Vec3(0, 0, 1))
      )

  /** The planted feet must stay where the plan puts them: the body steps in over them (Approach), so the pelvis dips just enough
    * that neither leg is stretched to its limit (the leg solver would pull the ankle off its spot, a foot that bears weight
    * would slide).
    */
  def keepReach(p: DancerPose, feet: FootPose): DancerPose =
    import Proportions.*
    val limit = Thigh + Shin - 0.002
    def need(leg: LegPose, foot: Vec3): Double =
      val ankle = foot + Vec3(0, AnkleHeight, 0) // where the foot is meant to be (the solver pulls an unreachable ankle towards the hip)
      val horiz = math.hypot(ankle.x - leg.hip.x, ankle.z - leg.hip.z)
      val dy    = leg.hip.y - ankle.y
      if math.hypot(horiz, dy) <= limit then 0.0 else dy - math.sqrt(math.max(0.0, limit * limit - horiz * horiz))
    val dip = math.max(need(p.leftLeg, feet.left), need(p.rightLeg, feet.right))
    if dip <= 0.0 then p
    else
      val down = Vec3(0.0, dip, 0.0)
      p.copy(
        pelvis = p.pelvis - down,
        leftLeg = LegSolver.solve(p.leftLeg.hip - down, feet.left + Vec3(0, AnkleHeight, 0), Thigh, Shin, Vec3(0, 0, 1)),
        rightLeg = LegSolver.solve(p.rightLeg.hip - down, feet.right + Vec3(0, AnkleHeight, 0), Thigh, Shin, Vec3(0, 0, 1))
      )

  /** The follower's pose with the pivots: the feet turned on their balls, heels up. */
  def pivot(p: DancerPose, f: Footwork): DancerPose =
    val raiseR = f.rightHeel * FootModel.RaiseAngleRad
    val raiseL = f.leftHeel * FootModel.RaiseAngleRad
    p.copy(rightFootYaw = f.rightYaw, leftFootYaw = f.leftYaw,
      heelAngles = Some(HeelAngles(math.max(p.heelAngle(Foot.Left), raiseL), math.max(p.heelAngle(Foot.Right), raiseR))))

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

  /** She moved back out by the approach of this beat (undoing turnFeet's step in), so the pre-turn hold can be read. */
  def steppedOut(f: DancerPose, beat: Double, leader: DancerPose): DancerPose =
    val d   = leader.placement.anchor - f.placement.anchor
    val dir = if d.length < 1e-9 then Vec2.Zero else d * (1.0 / d.length)
    val off = dir * (Approach * haloWeight(beat))
    f.copy(placement = f.placement.copy(anchor = f.placement.anchor - off))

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

  /** 1 on counts 5 and 6 (beats 4 and 5), 0 before count 5 and from count 7: his elbow is raised while her head passes under his arm. */
  def elbowUpWeight(beat: Double): Double = keyed(Vector(0.0 -> 0.0, 3.0 -> 0.0, 4.0 -> 1.0, 5.0 -> 1.0, 6.0 -> 0.0, 8.0 -> 0.0), beat)

  /** His elbow hint: up and a little out (the hand stays on its target, only the elbow goes up). */
  def leaderPole(lh: Hand, beat: Double): Vec3 =
    ArmSolver.defaultPole(lh).lerp(Vec3(lh.lateralSign * 0.6, 1.0, -0.2), elbowUpWeight(beat))

  /** The elbow hint on its way from the hint of the turn to the neutral one: the hint is turned about the shoulder-hand line
    * (not lerped: two opposite hints would pass through zero and flip the elbow), finished at neutralWeight ElbowUpFade.
    */
  def turnPole(shoulder: Vec3, hand: Vec3, turn: Vec3, neutral: Vec3, nw: Double): Vec3 =
    val w  = math.min(1.0, nw / ElbowUpFade)
    val ax = hand - shoulder
    if w <= 0.0 || ax.length < 1e-6 then turn
    else
      val a  = ax * (1.0 / ax.length)
      def perp(v: Vec3): Vec3 =
        val q = v - a * (v.x * a.x + v.y * a.y + v.z * a.z)
        q * (1.0 / math.max(q.length, 1e-9))
      val u0 = perp(turn); val u1 = perp(neutral)
      val cr = Vec3(a.y * u0.z - a.z * u0.y, a.z * u0.x - a.x * u0.z, a.x * u0.y - a.y * u0.x) // a x u0
      val th0 = math.atan2(u1.x * cr.x + u1.y * cr.y + u1.z * cr.z, u0.x * u1.x + u0.y * u1.y + u0.z * u1.z)
      // always the same sense of rotation (angle in (-360, 0]): the shortest way would flip sides where the hints are opposite, the elbow would jump
      val th  = if th0 > 0.0 then th0 - 2 * math.Pi else th0
      u0 * math.cos(w * th) + cr * math.sin(w * th)

  /** The turn hint is gone once the joined hands have come this far (neutralWeight) down to the neutral point. */
  val ElbowUpFade: Double = 0.6

  /** The elbow hint of her joined arm that came round in front of her body (the former hint: (side * 0.2, 0.3, 1.0)) - now
    * held somewhat lower and further inward so it fits under his arm.
    */
  def followerPole(fh: Hand, beat: Double): Vec3 =
    ArmSolver.defaultPole(fh).lerp(Vec3(-fh.lateralSign * 0.3, -0.3, 1.0), haloWeight(beat))

  /** 0 until the end of count 6 (beat 5, turned 240 degrees), 1 at the end of the turn on count 7 (beat 6, 360): the arms come down while the last third of the turn runs, from there both partners hold the neutral arms. */
  def neutralWeight(beat: Double): Double =
    val x = keyed(Vector(0.0 -> 0.0, 4.5 -> 0.0, 6.0 -> 1.0, 8.0 -> 1.0), beat)
    x * x * (3.0 - 2.0 * x) // eased in and out, so the arms do not start or stop with a jerk

  /** The elbow hint for an arm from shoulder to hand that blends the direction of one elbow into another (w: 0 = e0, 1 = e1):
    * the directions away from the shoulder-hand line are blended, not the points, so the elbow swings round smoothly.
    */
  private def blendPole(shoulder: Vec3, hand: Vec3, e0: Vec3, e1: Vec3, w: Double): Vec3 =
    val ax = (hand - shoulder).normalized
    def away(e: Vec3): Vec3 = { val v = e - shoulder; val p = v - ax * v.dot(ax); if p.length < 1e-9 then Vec3(0, -1, 0) else p.normalized }
    val p = away(e0) * (1.0 - w) + away(e1) * w
    if p.length < 1e-6 then away(e0) else p

  /** The joined hands on their way down from the halo to the neutral joined point: they swing round her joined shoulder
    * (direction slerped, distance blended) instead of going straight past it, so the folded arm never whips its elbow round.
    */
  private def comeDown(follower: DancerPose, fh: Hand, from: Vec3, to: Vec3, nw: Double): Vec3 =
    val sh = Vec3.toWorld(follower.placement, BodyAnchors.shoulderLocal(follower, fh))
    val a  = from - sh
    val b  = to - sh
    if a.length < 1e-6 || b.length < 1e-6 then from.lerp(to, nw)
    else
      val ua  = a * (1.0 / a.length)
      val ub  = b * (1.0 / b.length)
      val cos = math.max(-1.0, math.min(1.0, ua.x * ub.x + ua.y * ub.y + ua.z * ub.z))
      val om  = math.acos(cos)
      val dir =
        if om < 1e-4 then ua.lerp(ub, nw)
        else ua * (math.sin((1.0 - nw) * om) / math.sin(om)) + ub * (math.sin(nw * om) / math.sin(om))
      sh + dir * (a.length + (b.length - a.length) * nw)

  /** An arm blended towards its neutral pose: hand and elbow move (a hand that is not joined). */
  private def toNeutral(a: ArmPose, n: Option[ArmPose], side: Hand, w: Double): ArmPose = n match
    case Some(nn) if w >= 1.0 => nn
    case Some(nn) if w > 0.0 =>
      val hand = a.hand.lerp(nn.hand, w)
      ArmSolver.solve(a.shoulder, hand, side, blendPole(a.shoulder, hand, a.elbow, nn.elbow, w))
    case _ => a

  /** The arms of both dancers during the turn. */
  def arms(hold: HandHold, leader: DancerPose, follower: DancerPose, beat: Double): HoldArms =
    val normal   = HandHoldPose.arms(hold, leader, unturned(follower, beat))
    // her non-leading arm: the hold as it is without her stepping in (she steps in by Approach while the hand is up), so a
    // held second hand keeps the pose it has before the turn instead of being pulled along by the approach
    val rest     = HandHoldPose.arms(hold, leader, unturned(steppedOut(follower, beat, leader), beat))
    val (lh, fh) = leadingPair(hold)
    val nw       = neutralWeight(beat)
    val target   = leadTarget(hold, leader, follower, beat)
    val lArm     = ArmSolver.solve(BodyAnchors.shoulderLocal(leader, lh), Vec3.toLocal(leader.placement, target), lh)
    val reached0 = Vec3.toWorld(leader.placement, lArm.hand)
    // count 6: once the turn is nearly complete the joined hands come back to the neutral joined point of the hold (never through her head)
    val neutralJ = normal.leader(lh).map(a => Vec3.toWorld(leader.placement, a.hand))
    val reached  = neutralJ.filter(_ => nw > 0.0).map(nj => if nw >= 1.0 then nj else keepClear(follower, comeDown(follower, fh, reached0, nj, nw))).getOrElse(reached0)
    // her joined arm: the elbow comes round in front of her body while the hand is at halo height (held somewhat lower and inward)
    val pole     = turnPole(BodyAnchors.shoulderLocal(follower, fh), Vec3.toLocal(follower.placement, reached), followerPole(fh, beat), ArmSolver.defaultPole(fh), nw)
    val fArm     = ArmSolver.solve(BodyAnchors.shoulderLocal(follower, fh), Vec3.toLocal(follower.placement, reached), fh, pole)
    // where she could not quite reach his hand, his hand meets hers (the hands stay joined)
    val met0     = Vec3.toWorld(follower.placement, fArm.hand)
    val lTry     = ArmSolver.solve(BodyAnchors.shoulderLocal(leader, lh), Vec3.toLocal(leader.placement, met0), lh, turnPole(BodyAnchors.shoulderLocal(leader, lh), Vec3.toLocal(leader.placement, met0), leaderPole(lh, beat), ArmSolver.defaultPole(lh), nw))
    // he cannot reach her hand (she moved over her left foot, away from him, while the joined hands are still up): the joined point goes back towards his hand
    val (met, fArmJ) =
      if lTry.status != IKStatus.TooFar || met0.distance(reached0) < 1e-9 then (met0, fArm)
      else
        def gap(u: Double): (Double, ArmPose, Vec3) =
          val t  = reached0.lerp(met0, u)
          val fa = ArmSolver.solve(BodyAnchors.shoulderLocal(follower, fh), Vec3.toLocal(follower.placement, t), fh, turnPole(BodyAnchors.shoulderLocal(follower, fh), Vec3.toLocal(follower.placement, t), followerPole(fh, beat), ArmSolver.defaultPole(fh), nw))
          val fw = Vec3.toWorld(follower.placement, fa.hand)
          val la = ArmSolver.solve(BodyAnchors.shoulderLocal(leader, lh), Vec3.toLocal(leader.placement, fw), lh)
          (la.status match { case IKStatus.TooFar => 1.0; case _ => 0.0 }, fa, fw)
        var lo = 0.0; var hi = 1.0
        for _ <- 0 until 14 do
          val mid = (lo + hi) / 2
          if gap(mid)._1 > 0.5 then hi = mid else lo = mid
        val (_, fa, fw) = gap(lo)
        (fw, fa)
    val lArm2    = ArmSolver.solve(BodyAnchors.shoulderLocal(leader, lh), Vec3.toLocal(leader.placement, met), lh, turnPole(BodyAnchors.shoulderLocal(leader, lh), Vec3.toLocal(leader.placement, met), leaderPole(lh, beat), ArmSolver.defaultPole(lh), nw))
    // Her non-leading arm (her left in links-rechts) is NOT raised: it keeps exactly its pre-turn pose relative to her body
    // (dancer-local, the normal arm of the hold), turning rigidly with her body only (Marko 21:41); from count 6 it joins the neutral position.
    def pair(d: Dancer, p: DancerPose, n: ArmPair, lead: Hand, leadArm: ArmPose): ArmPair =
      def arm(h: Hand): Option[ArmPose] =
        if h == lead then (if nw >= 1.0 then n(h).orElse(Some(leadArm)) else Some(leadArm))
        else
          val turnArm =
            if d == Dancer.Follower then rest.follower(h)
            else if otherHandsFree(beat) then Some(free(p, d, h))
            else n(h)
          turnArm.map(a => toNeutral(a, n(h), h, nw))
      ArmPair(arm(Hand.Left), arm(Hand.Right))
    HoldArms(pair(Dancer.Leader, leader, normal.leader, lh, lArm2), pair(Dancer.Follower, follower, normal.follower, fh, fArmJ), normal.adjustments)
