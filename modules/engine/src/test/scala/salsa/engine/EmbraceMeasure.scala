package salsa.engine

import salsa.dsl.*

/** Measurements of arm bones against the mannequin's bodies (torso ovals, hip boxes, heads, other arms), shared by the
  * Sweetheart pose spec and its elbow search. Same model as CuddlePoseSpec: bones of radius 0.045 / 0.04 / 0.04, the
  * first 12 cm of an upper arm (the shoulder socket) not counted, hip box half extents (0.09, 0.07, 0.15).
  */
object EmbraceMeasure:
  val ShoulderRoot = 0.12
  val HipBox = Vec3(0.09, 0.07, 0.15)

  def world(d: DancerPose, v: Vec3): Vec3 = Vec3.toWorld(d.placement, v)
  def pelvis(d: DancerPose): Vec3 = world(d, d.pelvis)
  def arm(d: DancerPose, h: Hand): ArmPose = (if h == Hand.Left then d.leftArm else d.rightArm).get
  def hand(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).hand)
  def elbow(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).elbow)
  def wrist(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).wrist)
  def shoulder(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).shoulder)
  def headCentre(d: DancerPose): Vec3 = pelvis(d) + Vec3(0, Proportions.HeadCenterAbovePelvis, 0)

  def segDist(p1: Vec3, q1: Vec3, p2: Vec3, q2: Vec3): Double =
    val d1 = q1 - p1; val d2 = q2 - p2; val r = p1 - p2
    val a = d1.dot(d1); val e = d2.dot(d2); val fv = d2.dot(r); val c = d1.dot(r); val b = d1.dot(d2)
    def cl(x: Double) = math.min(1.0, math.max(0.0, x))
    val den = a * e - b * b
    var sp = if den > 1e-12 then cl((b * fv - c * e) / den) else 0.0
    var tp = (b * sp + fv) / e
    if tp < 0 then { tp = 0; sp = cl(-c / a) } else if tp > 1 then { tp = 1; sp = cl((b - c) / a) }
    (p1 + d1 * sp).distance(p2 + d2 * tp)

  def pointSeg(p: Vec3, a: Vec3, b: Vec3): Double =
    val d = b - a
    val t = math.min(1.0, math.max(0.0, (p - a).dot(d) / d.dot(d)))
    p.distance(a + d * t)

  /** The three bones of an arm in the world: (from, to, radius). */
  def bones(d: DancerPose, a: ArmPose): List[(Vec3, Vec3, Double)] =
    List((world(d, a.shoulder), world(d, a.elbow), 0.045), (world(d, a.elbow), world(d, a.wrist), 0.04), (world(d, a.wrist), world(d, a.hand), 0.04))
  def bones(d: DancerPose, h: Hand): List[(Vec3, Vec3, Double)] = bones(d, arm(d, h))

  def boxDistance(p: Vec3, c: Vec3): Double =
    val dx = math.max(math.abs(p.x - c.x) - HipBox.x, 0.0)
    val dy = math.max(math.abs(p.y - c.y) - HipBox.y, 0.0)
    val dz = math.max(math.abs(p.z - c.z) - HipBox.z, 0.0)
    math.sqrt(dx * dx + dy * dy + dz * dz)
  def segBoxDistance(a: Vec3, b: Vec3, c: Vec3): Double = (0 to 40).map(i => boxDistance(a + (b - a) * (i / 40.0), c)).min

  /** Smallest signed distance (m) from a torso's surface to the bone from-to of radius r; negative = sunk in. */
  def torsoClear(t: Dancer, pose: DancerPose, from: Vec3, to: Vec3, r: Double): Double =
    (0 to 40).map(i => TorsoShape.of(t).signedDistance(pose, from + (to - from) * (i / 40.0))).min - r

  /** Clearance of one arm (dancer who, pose mine in place of the dancer's own arm) to each body: its name and the smallest
    * clearance (m) over the bones (the shoulder socket of the upper arm excluded), negative = it sinks in. The hip box is
    * measured for the forearm and the hand only, like the elbow-to-hand part in CuddlePoseSpec.
    */
  def bodyClearances(lead: DancerPose, fol: DancerPose, who: Dancer, mine: ArmPose): List[(String, Double)] =
    val d = if who == Dancer.Leader then lead else fol
    val bs = bones(d, mine).zipWithIndex.map { case ((from0, to, r), k) =>
      (if k == 0 then from0 + (to - from0).normalized * ShoulderRoot else from0, to, r, k)
    }
    def min(f: (Vec3, Vec3, Double, Int) => Double) = bs.map((a, b, r, k) => f(a, b, r, k)).min
    List(
      "his torso"      -> min((a, b, r, _) => torsoClear(Dancer.Leader, lead, a, b, r)),
      "her torso"      -> min((a, b, r, _) => torsoClear(Dancer.Follower, fol, a, b, r)),
      "his hip box"    -> bs.filter(_._4 > 0).map((a, b, r, _) => segBoxDistance(a, b, pelvis(lead)) - r).min,
      "her hip box"    -> bs.filter(_._4 > 0).map((a, b, r, _) => segBoxDistance(a, b, pelvis(fol)) - r).min,
      "his head"       -> min((a, b, r, _) => pointSeg(headCentre(lead), a, b) - Proportions.HeadRadius - r),
      "her head"       -> min((a, b, r, _) => pointSeg(headCentre(fol), a, b) - Proportions.HeadRadius - r)
    )

  /** Clearance between two arms (smallest over all bone pairs). */
  def armArm(d1: DancerPose, h1: Hand, d2: DancerPose, h2: Hand): Double =
    (for (a1, b1, r1) <- bones(d1, h1); (a2, b2, r2) <- bones(d2, h2) yield segDist(a1, b1, a2, b2) - r1 - r2).min

  /** Solves one arm to a world target with an elbow hint given in the world frame (as HoldSolver does). */
  def solveArm(d: DancerPose, h: Hand, targetWorld: Vec3, poleWorld: Vec3): ArmPose =
    ArmSolver.solve(BodyAnchors.shoulderLocal(d, h), Vec3.toLocal(d.placement, targetWorld), h,
      Vec3.toLocal(d.placement.copy(anchor = Vec2.Zero), poleWorld))

