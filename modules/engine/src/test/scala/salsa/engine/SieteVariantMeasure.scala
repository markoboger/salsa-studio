package salsa.engine

import salsa.dsl.*

/** Measuring helpers shared by the mirrored Siete pose specs (same measures as SieteFollowerPoseSpec). */
object SieteVariantMeasure:
  def world(d: DancerPose, v: Vec3): Vec3 = Vec3.toWorld(d.placement, v)
  def arm(d: DancerPose, h: Hand): ArmPose = (if h == Hand.Left then d.leftArm else d.rightArm).get
  def hand(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).hand)
  def elbow(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).elbow)
  def wrist(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).wrist)
  def shoulder(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).shoulder)
  def pelvis(d: DancerPose): Vec3 = world(d, d.pelvis)
  def ankle(d: DancerPose, f: Hand): Vec3 = world(d, (if f == Hand.Left then d.leftLeg else d.rightLeg).ankle)
  def local(d: DancerPose, w: Vec3): Vec3 = Vec3.toLocal(d.placement, w) - d.pelvis
  /** World forward direction of a dancer. */
  def facingDir(d: DancerPose): Vec3 = world(d.copy(placement = d.placement.copy(anchor = Vec2.Zero)), Vec3(0, 0, 1))

  def elbowAngle(d: DancerPose, h: Hand): Double =
    val e = elbow(d, h); val sh = shoulder(d, h); val w = wrist(d, h)
    math.toDegrees(math.acos(math.max(-1.0, math.min(1.0, (sh - e).normalized.dot((w - e).normalized)))))

  /** Horizontal distance (m) of a point from the vertical plane through the dancer's shoulder and hand of the arm. */
  def planeDistance(d: DancerPose, h: Hand, p: Vec3): Double =
    val sh = shoulder(d, h); val hd = hand(d, h)
    val dx = hd.x - sh.x; val dz = hd.z - sh.z
    math.abs((p.x - sh.x) * (-dz) + (p.z - sh.z) * dx) / math.hypot(dx, dz)

  /** Clearance (m, negative = penetration) of each arm bone against both torsos, hip boxes and heads, worst first.
    * Same bones, radii and shapes as SieteFollowerPoseSpec. Only the given arms are measured. */
  def clearances(s: StaticScene, arms: List[(String, Dancer, Hand)]): List[(String, Double)] =
    val out = scala.collection.mutable.ListBuffer.empty[(String, Double)]
    def boxDist(p: Vec3, c: Vec3): Double =
      val dx = math.max(math.abs(p.x - c.x) - 0.09, 0.0); val dy = math.max(math.abs(p.y - c.y) - 0.07, 0.0); val dz = math.max(math.abs(p.z - c.z) - 0.15, 0.0)
      math.sqrt(dx * dx + dy * dy + dz * dz)
    for (n, dn, h) <- arms do
      val d = s.dancer(dn)
      val bones = List((shoulder(d, h), elbow(d, h), 0.045), (elbow(d, h), wrist(d, h), 0.04), (wrist(d, h), hand(d, h), 0.04))
      for ((from0, to, r), k) <- bones.zipWithIndex do
        val from = if k == 0 then from0 + (to - from0).normalized * 0.12 else from0
        for (td, tn) <- List((Dancer.Leader, "leader"), (Dancer.Follower, "follower")) do
          val t = s.dancer(td)
          out += ((n + " bone " + k + " vs " + tn + " torso") -> ((0 to 40).map(i => TorsoShape.of(td).signedDistance(t, from + (to - from) * (i / 40.0))).min - r))
          if k > 0 then out += ((n + " bone " + k + " vs " + tn + " hip box") -> ((0 to 40).map(i => boxDist(from + (to - from) * (i / 40.0), pelvis(t))).min - r))
          val head = pelvis(t) + Vec3(0, Proportions.HeadCenterAbovePelvis, 0)
          val dd = to - from; val tt = math.min(1.0, math.max(0.0, (head - from).dot(dd) / dd.dot(dd)))
          out += ((n + " bone " + k + " vs " + tn + " head") -> (head.distance(from + dd * tt) - Proportions.HeadRadius - r))
    out.toList.sortBy(_._2)

  val AllArms: List[(String, Dancer, Hand)] =
    List(("L.left", Dancer.Leader, Hand.Left), ("L.right", Dancer.Leader, Hand.Right), ("F.left", Dancer.Follower, Hand.Left), ("F.right", Dancer.Follower, Hand.Right))

  /** Worst clearance per arm (m). */
  def worstPerArm(s: StaticScene): List[(String, String, Double)] =
    AllArms.map { a => val (n, c) = clearances(s, List(a)).head; (a._1, n, c) }

  /** A one-line description of an arm: shoulder, elbow, wrist, hand and elbow angle. */
  def describe(s: StaticScene, dn: Dancer, h: Hand): String =
    val d = s.dancer(dn)
    def f(v: Vec3) = "(%.4f, %.4f, %.4f)".format(v.x, v.y, v.z)
    dn.tag + "." + h.tag + ": shoulder " + f(shoulder(d, h)) + " elbow " + f(elbow(d, h)) + " wrist " + f(wrist(d, h)) +
      " hand " + f(hand(d, h)) + " elbow angle " + "%.1f".format(elbowAngle(d, h))
