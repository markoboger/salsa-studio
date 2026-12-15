package salsa.engine

import salsa.dsl.Hand

/** Arm measures of the mannequin (see salsa.web.Mannequin: the arm joint sits 0.2 m to the side and 0.55 m
  * above the pelvis, the upper arm is 0.28 m, the forearm 0.27 m up to the wrist). The hand is not drawn yet;
  * it extends the forearm by HandLength so that holds happen at the palm.
  */
object ArmProportions:
  val UpperArm: Double          = 0.28
  val Forearm: Double           = 0.27
  val HandLength: Double        = 0.08
  /** Elbow to hand: what the second bone of the IK chain is. */
  val ElbowToHand: Double       = Forearm + HandLength
  /** Full extension, shoulder to hand. */
  val Reach: Double             = UpperArm + ElbowToHand
  val ShoulderHalfWidth: Double = 0.20
  /** Thickness of the upper arm: twice the radius of the mannequin's upper-arm capsule (0.045 m). */
  val ArmThickness: Double = 0.09
  /** Height of the shoulder joint above the pelvis. */
  val ShoulderHeight: Double    = 0.55

/** What happened when a target was handed to the IK solver. */
enum IKStatus:
  /** The target was within reach and is hit exactly. */
  case Reached
  /** The target was too far away; the chain is fully extended towards it. */
  case TooFar
  /** The target was closer than the chain can fold; the chain is folded as far as possible. */
  case TooClose

final case class TwoBoneResult(mid: Vec3, end: Vec3, status: IKStatus):
  def reachable: Boolean = status == IKStatus.Reached

/** Analytic two-bone IK (law of cosines). The middle joint (elbow) bends towards the pole vector.
  * Unreachable targets are clamped: too far gives a fully extended chain pointing at the target, too close
  * the most folded chain; the status says which.
  */
object TwoBoneIK:
  private val Eps = 1e-9

  def solve(root: Vec3, target: Vec3, upper: Double, lower: Double, pole: Vec3): TwoBoneResult =
    require(upper > 0 && lower > 0, "bone lengths must be positive")
    val d     = target - root
    val raw   = d.length
    val maxR  = upper + lower
    val minR  = math.max(math.abs(upper - lower), 1e-3)
    val status =
      if raw > maxR + Eps then IKStatus.TooFar
      else if raw < minR - Eps then IKStatus.TooClose
      else IKStatus.Reached
    val dist = math.min(math.max(raw, minR), maxR)
    val dir  = if raw < 1e-9 then Vec3(0, -1, 0) else d.normalized
    val perp = perpendicular(dir, pole)
    val a    = (upper * upper - lower * lower + dist * dist) / (2 * dist)
    val h    = math.sqrt(math.max(0.0, upper * upper - a * a))
    TwoBoneResult(root + dir * a + perp * h, root + dir * dist, status)

  /** The part of pole that is perpendicular to dir, normalised; any perpendicular if there is none. */
  private def perpendicular(dir: Vec3, pole: Vec3): Vec3 =
    val p = pole - dir * pole.dot(dir)
    if p.length > 1e-9 then p.normalized
    else
      val axis = if math.abs(dir.x) < 0.9 then Vec3(1, 0, 0) else Vec3(0, 1, 0)
      dir.cross(axis).normalized

/** One solved arm, in dancer-local coordinates (x = left, y = up, z = forward) like LegPose.
  * wrist is the end of the forearm (where the mannequin's forearm mesh ends), hand the palm.
  */
/** layer says whether this arm lies under or over the partner's arm in an embrace (closed position). */
final case class ArmPose(
    shoulder: Vec3,
    elbow: Vec3,
    wrist: Vec3,
    hand: Vec3,
    status: IKStatus,
    layer: Option[salsa.dsl.Layer] = None
):
  def reachable: Boolean = status == IKStatus.Reached

  /** Bend of the elbow in radians: 0 for a straight arm. */
  def elbowFlexion: Double =
    val c = (elbow - shoulder).normalized.dot((hand - elbow).normalized)
    math.acos(math.max(-1.0, math.min(1.0, c)))

object ArmSolver:
  import ArmProportions.*

  /** Elbow hint in dancer-local coordinates: down and a bit out and back. */
  def defaultPole(side: Hand): Vec3 = Vec3(side.lateralSign * 0.5, -1.0, -0.3)

  /** Solves one arm for a hand target. Everything is dancer-local. */
  def solve(shoulder: Vec3, handTarget: Vec3, side: Hand, pole: Vec3): ArmPose =
    val r     = TwoBoneIK.solve(shoulder, handTarget, UpperArm, ElbowToHand, pole)
    val wrist = r.mid + (r.end - r.mid).normalized * Forearm
    ArmPose(shoulder, r.mid, wrist, r.end, r.status)

  def solve(shoulder: Vec3, handTarget: Vec3, side: Hand): ArmPose =
    solve(shoulder, handTarget, side, defaultPole(side))

  /** The same arm hung from a moved shoulder (the drawn torso, BodyMotion): the hand stays exactly where it is, the elbow
    * bends on the side it bent before (pole: the old elbow's offset from the shoulder-hand line). Unreachable: the arm
    * points at the hand as far as it reaches (status), the hand point is kept.
    */
  def adapt(p: ArmPose, shoulder: Vec3): ArmPose =
    if (shoulder - p.shoulder).length < 1e-12 then p
    else
      val pole0 = p.elbow - (p.shoulder + p.hand) * 0.5
      val pole  = if pole0.length < 1e-9 then p.elbow - p.shoulder else pole0
      val r     = TwoBoneIK.solve(shoulder, p.hand, UpperArm, ElbowToHand, pole)
      val wrist = r.mid + (r.end - r.mid).normalized * Forearm
      p.copy(shoulder = shoulder, elbow = r.mid, wrist = wrist, status = r.status)

  /** Closed embrace: the upper arm is turned inward by this angle about the vertical axis through the shoulder. */
  val ClosedInwardSwingDeg: Double = 3.0

  /** Turns the upper arm inward (towards the dancer's midline) by deg degrees about the vertical axis through the
    * shoulder. The hand stays on its target; the forearm is re-aimed from the new elbow to the hand, so its length
    * changes slightly (reported). Only the upper-arm direction changes otherwise.
    */
  def swingInward(p: ArmPose, side: Hand, deg: Double): ArmPose =
    val u = p.elbow - p.shoulder
    // inward: for the left arm (lateralSign +1) the elbow's +x must decrease; rotate so that the lateral
    // distance shrinks. Try both directions and keep the one that brings the elbow closer to x = 0.
    def turned(sign: Double): Vec3 =
      val t = sign * math.toRadians(deg)
      val c = math.cos(t); val s = math.sin(t)
      Vec3(u.x * c + u.z * s, u.y, -u.x * s + u.z * c)
    val cands = List(turned(1), turned(-1)).map(v => p.shoulder + v)
    val elbow = cands.minBy(e => math.abs(e.x))
    val dir   = (p.hand - elbow).normalized
    p.copy(elbow = elbow, wrist = elbow + dir * ArmProportions.Forearm)

