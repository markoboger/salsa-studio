package salsa.engine

import salsa.dsl.{Dancer, Hand}

/** One of the eight arm control points: Leader/Follower x Left/Right x Elbow/Hand. */
enum ArmJoint:
  case Elbow, Hand

final case class ArmHandle(dancer: Dancer, side: Hand, joint: ArmJoint):
  def id: String = dancer.toString.toLowerCase + "-" + side.toString.toLowerCase + "-" + joint.toString.toLowerCase

object ArmHandle:
  val All: Vector[ArmHandle] =
    for d <- Vector(Dancer.Leader, Dancer.Follower); s <- Vector(Hand.Left, Hand.Right); j <- Vector(ArmJoint.Elbow, ArmJoint.Hand)
    yield ArmHandle(d, s, j)
  def parse(id: String): Option[ArmHandle] = All.find(_.id == id)

/** The three joints of one arm as drawn now (world coordinates). `hand` is the point the hand sphere sits on: the
  * wrist joint of an SMPL-X rig, the drawn hand centre of a mannequin.
  */
final case class ArmChain(shoulder: Vec3, elbow: Vec3, hand: Vec3):
  def upperLength: Double = (elbow - shoulder).length
  def lowerLength: Double = (hand - elbow).length

/** A manual arm correction: where the elbow and the hand should be relative to the animated pose, as offsets (metres) in the dancer's upper-body frame (DancerFrame), so they turn with the dancer. None = that joint keeps its animated position (it only follows the other joint's correction).
  */
final case class ArmTarget(elbow: Option[Vec3] = None, hand: Option[Vec3] = None):
  def isEmpty: Boolean = elbow.forall(_.length < 1e-9) && hand.forall(_.length < 1e-9)
  def lerp(o: ArmTarget, t: Double): ArmTarget =
    def l(a: Option[Vec3], b: Option[Vec3]): Option[Vec3] =
      if a.isEmpty && b.isEmpty then None else Some(a.getOrElse(Vec3.Zero).lerp(b.getOrElse(Vec3.Zero), t))
    ArmTarget(l(elbow, o.elbow), l(hand, o.hand))

final case class ArmIkSolution(elbow: Vec3, hand: Vec3, status: IKStatus)

/** Manual elbow / hand editing on top of the existing analytic two-bone IK (TwoBoneIK).
  *  - A moved hand becomes the IK target (clamped to the arm's reach, never NaN); the elbow bends towards the
  *    edited elbow (or the animated elbow) as pole.
  *  - A moved elbow turns the bend plane around the shoulder-hand axis and keeps the hand where it is.
  */
object ArmIk:
  val Epsilon: Double = 1e-4

  private def finite(v: Vec3): Boolean = !(v.x.isNaN || v.y.isNaN || v.z.isNaN || v.x.isInfinite || v.y.isInfinite || v.z.isInfinite)

  /** Clamps a hand target to the reachable shell around the shoulder (with a small margin so the arm never
    * degenerates into a straight line or a fully folded singularity).
    */
  def clampHand(shoulder: Vec3, target: Vec3, upper: Double, lower: Double): Vec3 =
    val maxR = math.max(upper + lower - Epsilon, Epsilon)
    val minR = math.min(math.abs(upper - lower) + Epsilon, maxR)
    val d    = target - shoulder
    val raw  = d.length
    if !finite(target) || raw < 1e-9 then shoulder + Vec3(0, -1, 0) * minR
    else if raw > maxR then shoulder + d * (maxR / raw)
    else if raw < minR then shoulder + d * (minR / raw)
    else target

  /** Solves the arm for the given correction. */
  def solve(chain: ArmChain, target: ArmTarget): ArmIkSolution =
    val upper = chain.upperLength
    val lower = chain.lowerLength
    if upper < 1e-6 || lower < 1e-6 || target.isEmpty then ArmIkSolution(chain.elbow, chain.hand, IKStatus.Reached)
    else
      val handTarget = target.hand.map(o => chain.hand + o).filter(finite).getOrElse(chain.hand)
      val polePoint  = target.elbow.map(o => chain.elbow + o).filter(finite).getOrElse(chain.elbow)
      val clamped    = clampHand(chain.shoulder, handTarget, upper, lower)
      var pole       = polePoint - chain.shoulder
      if pole.length < 1e-9 then pole = chain.elbow - chain.shoulder
      val res = TwoBoneIK.solve(chain.shoulder, clamped, upper, lower, pole)
      if !finite(res.mid) || !finite(res.end) then ArmIkSolution(chain.elbow, chain.hand, res.status)
      else ArmIkSolution(res.mid, res.end, res.status)

  /** The elbow dragged to `dragged` (world): its projection onto the elbow circle around the shoulder-hand axis,
    * keeping the shoulder-elbow and elbow-hand distances. Returns the elbow position.
    */
  def elbowOnCircle(chain: ArmChain, handTarget: Vec3, dragged: Vec3): Vec3 =
    val upper = chain.upperLength
    val lower = chain.lowerLength
    if upper < 1e-6 || lower < 1e-6 then chain.elbow
    else
      val h   = clampHand(chain.shoulder, handTarget, upper, lower)
      val d   = h - chain.shoulder
      val dir = d.normalized
      val dist = d.length
      val a   = (upper * upper - lower * lower + dist * dist) / (2 * dist)
      val r   = math.sqrt(math.max(0.0, upper * upper - a * a))
      val c   = chain.shoulder + dir * a
      var p   = dragged - c
      p = p - dir * p.dot(dir)
      if !finite(p) || p.length < 1e-9 then
        p = chain.elbow - c
        p = p - dir * p.dot(dir)
      if p.length < 1e-9 then
        val axis = if math.abs(dir.x) < 0.9 then Vec3(1, 0, 0) else Vec3(0, 1, 0)
        p = dir.cross(axis)
      c + p.normalized * r

  /** Shortest-arc rotation from unit vector `from` to unit vector `to`, as quaternion (x, y, z, w). */
  def rotationBetween(from: Vec3, to: Vec3): (Double, Double, Double, Double) =
    val f = from.normalized
    val t = to.normalized
    val d = f.dot(t)
    if d > 1.0 - 1e-12 then (0.0, 0.0, 0.0, 1.0)
    else if d < -1.0 + 1e-12 then
      val axis = if math.abs(f.x) < 0.9 then Vec3(1, 0, 0) else Vec3(0, 1, 0)
      val ax   = f.cross(axis).normalized
      (ax.x, ax.y, ax.z, 0.0)
    else
      val c = f.cross(t)
      val q = (c.x, c.y, c.z, 1.0 + d)
      val n = math.sqrt(q._1 * q._1 + q._2 * q._2 + q._3 * q._3 + q._4 * q._4)
      (q._1 / n, q._2 / n, q._3 / n, q._4 / n)
