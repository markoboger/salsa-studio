package salsa.engine

import salsa.dsl.{Foot, Hand}

/** A unit quaternion (x, y, z, w) with the conventions of Three.js: a * b applies b first, then a. */
final case class Quat(x: Double, y: Double, z: Double, w: Double):
  def *(o: Quat): Quat = Quat(
    w * o.x + x * o.w + y * o.z - z * o.y,
    w * o.y - x * o.z + y * o.w + z * o.x,
    w * o.z + x * o.y - y * o.x + z * o.w,
    w * o.w - x * o.x - y * o.y - z * o.z)
  def conjugate: Quat = Quat(-x, -y, -z, w)
  def norm: Double = math.sqrt(x * x + y * y + z * z + w * w)
  def normalized: Quat = { val n = norm; if n < 1e-12 then Quat.Identity else Quat(x / n, y / n, z / n, w / n) }
  def rotate(v: Vec3): Vec3 =
    val u  = Vec3(x, y, z)
    val t  = u.cross(v) * 2.0
    v + t * w + u.cross(t)
  /** Rotation angle in radians (0 .. pi). */
  def angle: Double = 2 * math.acos(math.min(1.0, math.abs(w) / math.max(norm, 1e-12)))
  def isFinite: Boolean = Seq(x, y, z, w).forall(d => !d.isNaN && !d.isInfinite)

object Quat:
  val Identity: Quat = Quat(0, 0, 0, 1)
  def axisAngle(axis: Vec3, angle: Double): Quat =
    val a = axis.normalized
    val s = math.sin(angle / 2)
    Quat(a.x * s, a.y * s, a.z * s, math.cos(angle / 2))
  /** The shortest rotation turning unit vector a into unit vector b. */
  def fromUnitVectors(a: Vec3, b: Vec3): Quat =
    val r = a.dot(b) + 1.0
    if r < 1e-9 then
      val axis = if math.abs(a.x) > math.abs(a.z) then Vec3(-a.y, a.x, 0) else Vec3(0, -a.z, a.y)
      Quat(axis.x, axis.y, axis.z, 0).normalized
    else
      val c = a.cross(b)
      Quat(c.x, c.y, c.z, r).normalized

  /** Rotation about the vertical (Three.js rotation.y). */
  def yaw(angle: Double): Quat = axisAngle(Vec3(0, 1, 0), angle)
  /** Rotation about x (Three.js rotation.x). */
  def pitch(angle: Double): Quat = axisAngle(Vec3(1, 0, 0), angle)
  /** Rotation about z (Three.js rotation.z). */
  def roll(angle: Double): Quat = axisAngle(Vec3(0, 0, 1), angle)

  /** The rotation whose matrix has these orthonormal columns. */
  def fromColumns(c0: Vec3, c1: Vec3, c2: Vec3): Quat =
    val (m00, m10, m20) = (c0.x, c0.y, c0.z)
    val (m01, m11, m21) = (c1.x, c1.y, c1.z)
    val (m02, m12, m22) = (c2.x, c2.y, c2.z)
    val tr = m00 + m11 + m22
    val q =
      if tr > 0 then
        val s = 0.5 / math.sqrt(tr + 1.0)
        Quat((m21 - m12) * s, (m02 - m20) * s, (m10 - m01) * s, 0.25 / s)
      else if m00 > m11 && m00 > m22 then
        val s = 2.0 * math.sqrt(1.0 + m00 - m11 - m22)
        Quat(0.25 * s, (m01 + m10) / s, (m02 + m20) / s, (m21 - m12) / s)
      else if m11 > m22 then
        val s = 2.0 * math.sqrt(1.0 + m11 - m00 - m22)
        Quat((m01 + m10) / s, 0.25 * s, (m12 + m21) / s, (m02 - m20) / s)
      else
        val s = 2.0 * math.sqrt(1.0 + m22 - m00 - m11)
        Quat((m02 + m20) / s, (m12 + m21) / s, 0.25 * s, (m10 - m01) / s)
    q.normalized

  /** The rotation that turns the frame (fromDir, fromHinge) into (toDir, toHinge): the direction exactly, the hinge as
    * close as possible (both hinges are made perpendicular to their direction). This fixes the twist about the bone, so
    * a hinge joint (knee, elbow) bends in its anatomical plane.
    */
  def aligning(fromDir: Vec3, fromHinge: Vec3, toDir: Vec3, toHinge: Vec3): Quat =
    def frame(d: Vec3, h: Vec3): (Vec3, Vec3, Vec3) =
      val a = d.normalized
      val b = (h - a * h.dot(a)).normalized
      (a, b, a.cross(b))
    val (a0, b0, c0) = frame(fromDir, fromHinge)
    val (a1, b1, c1) = frame(toDir, toHinge)
    // R = F1 * F0^T, with F = [a b c] as columns
    def col(j: Int): Vec3 =
      val e = Vec3(if j == 0 then 1 else 0, if j == 1 then 1 else 0, if j == 2 then 1 else 0)
      // F0^T e = (a0.e, b0.e, c0.e); F1 * that
      a1 * a0.dot(e) + b1 * b0.dot(e) + c1 * c0.dot(e)
    fromColumns(col(0), col(1), col(2))

/** One SMPL-X skeleton: joint names, parent indices (-1 for the root), bind-pose joint positions (body space, the bind
  * rotations are all the identity), the y of the lowest vertex (the soles), the vertex count and the relaxed rotations
  * of the 30 finger joints (indices 25..54).
  */
final case class SmplxSkeleton(role: String, names: Vector[String], parents: Vector[Int], bind: Vector[Vec3], soleY: Double,
    vertices: Int, relaxedFingers: Vector[Quat]):
  def size: Int = names.size
  def index(name: String): Int =
    val i = names.indexOf(name)
    require(i >= 0, s"no joint $name")
    i
  /** Translation of a joint from its parent in the bind pose (the root: its bind position). */
  def offset(i: Int): Vec3 = if parents(i) < 0 then bind(i) else bind(i) - bind(parents(i))
  def boneLength(a: String, b: String): Double = bind(index(a)).distance(bind(index(b)))
  /** Height of the ankle joints above the soles. */
  def ankleHeight: Double = (bind(index("LeftFoot")).y + bind(index("RightFoot")).y) / 2 - soleY
  /** Hip joint to knee plus knee to ankle (left leg). */
  def legLength: Double = boneLength("LeftUpLeg", "LeftLeg") + boneLength("LeftLeg", "LeftFoot")
  /** Height of the pelvis joint above the soles in the bind pose. */
  def pelvisHeight: Double = bind(0).y - soleY
  def fingerIndices: Range = SmplxSkeleton.FirstFinger until size

object SmplxSkeleton:
  val FirstFinger: Int = 25

/** A pose of an SMPL-X skeleton: the root (Hips) position in the dancer's own frame (x = left, y = up, z = forward,
  * floor at y = 0) and every joint's local rotation (relative to its parent, i.e. the bone quaternions of the GLB).
  */
final case class SmplxPose(root: Vec3, local: Vector[Quat]):
  def isFinite: Boolean = local.forall(_.isFinite) && Seq(root.x, root.y, root.z).forall(d => !d.isNaN && !d.isInfinite)

/** Joint positions and world rotations of a posed skeleton (forward kinematics), in the dancer's frame. */
final case class SmplxJoints(positions: Vector[Vec3], rotations: Vector[Quat]):
  def apply(i: Int): Vec3 = positions(i)

/** Retargets the procedural DSL dancers (DancerPose, the pose the mannequins are drawn from) onto the SMPL-X Neutral
  * skeleton. Pure; the browser only copies the result into the bones.
  *
  * - Root: the hips' sideways sway, forward/back motion, yaw and roll; the height scaled from the mannequin's legs to
  *   the SMPL-X legs (leg ratio), so the SMPL-X body stands on the floor with its soles at y = 0.
  * - Legs: two-bone IK with the SMPL-X bone lengths from the SMPL-X hip joints to the mannequin's ankle spots (feet stay
  *   on the footprints), the knee bending towards the mannequin's knee (forward). Each bone's rotation maps its exact
  *   bind direction and hinge axis onto the target, so the knee bends forward without twist.
  * - Feet: flat on the floor, turned by the foot yaw (pivots); a raised heel pitches the foot about the ball, the toes
  *   stay flat.
  * - Torso: spine, chest, neck and head turn with the upper body's share of the hip yaw (BodyMotion), level.
  * - Arms: the directions of the mannequin's drawn arms (held hands) or a relaxed hanging arm; elbows bend in their
  *   anatomical plane. Hands follow the forearm, the 30 finger joints keep the relaxed SMPL-X hand.
  */
object SmplxRetarget:
  private val Up      = Vec3(0, 1, 0)
  private val Forward = Vec3(0, 0, 1)
  private val Side    = Vec3(1, 0, 0)

  /** Mannequin leg (hip joint to ankle) as in Proportions. */
  val MannequinLeg: Double = Proportions.Thigh + Proportions.Shin

  /** The bind pose standing on the floor (soles at y = 0) with relaxed fingers. */
  def rest(s: SmplxSkeleton): SmplxPose =
    SmplxPose(Vec3(s.bind(0).x, s.pelvisHeight, s.bind(0).z),
      Vector.tabulate(s.size)(i => if i >= SmplxSkeleton.FirstFinger then s.relaxedFingers(i - SmplxSkeleton.FirstFinger) else Quat.Identity))

  /** Forward kinematics. */
  def joints(s: SmplxSkeleton, p: SmplxPose): SmplxJoints =
    val pos = Array.fill(s.size)(Vec3.Zero)
    val rot = Array.fill(s.size)(Quat.Identity)
    for i <- 0 until s.size do
      val parent = s.parents(i)
      if parent < 0 then { pos(i) = p.root; rot(i) = p.local(i) }
      else
        pos(i) = pos(parent) + rot(parent).rotate(s.offset(i))
        rot(i) = rot(parent) * p.local(i)
    SmplxJoints(pos.toVector, rot.toVector)

  /** Scale from the mannequin's legs to the skeleton's legs. */
  def legScale(s: SmplxSkeleton): Double = s.legLength / MannequinLeg

  /** A mannequin height (dancer frame) as an SMPL-X height: measured from the ankle level, scaled by the leg ratio. */
  def liftY(s: SmplxSkeleton, y: Double): Double = s.ankleHeight + legScale(s) * (y - Proportions.AnkleHeight)

  /** Two-bone IK: the knee/elbow for lengths l1, l2 from a to b, bending towards pole. */
  def twoBone(a: Vec3, b: Vec3, l1: Double, l2: Double, pole: Vec3): (Vec3, Vec3) =
    val d     = b - a
    val dist  = math.max(1e-6, math.min(d.length, l1 + l2 - 1e-6))
    val dir   = if d.length < 1e-9 then Vec3(0, -1, 0) else d.normalized
    val along = (l1 * l1 - l2 * l2 + dist * dist) / (2 * dist)
    val h     = math.sqrt(math.max(0, l1 * l1 - along * along))
    val p0    = pole - dir * pole.dot(dir)
    val perp  = if p0.length > 1e-9 then p0.normalized else { val q = Forward - dir * Forward.dot(dir); if q.length > 1e-9 then q.normalized else Side }
    (a + dir * along + perp * h, a + dir * dist)

  private def hingeOf(dir: Vec3, next: Vec3, pole: Vec3): Vec3 =
    val c = dir.normalized.cross(next.normalized)
    if c.length > 0.05 then c.normalized
    else
      val h = dir.normalized.cross(pole)
      if h.length > 1e-6 then h.normalized else dir.normalized.cross(Up).normalized

  /** The SMPL-X pose of a DSL dancer pose (dancer frame; place the skeleton's root object at pose.placement). */
  def retarget(s: SmplxSkeleton, pose: DancerPose): SmplxPose =
    import s.index
    val world = Array.fill(s.size)(Quat.Identity)
    val hipYaw   = pose.hipYaw
    val upperYaw = BodyMotion.upperYaw(pose)
    val facing   = Quat.yaw(hipYaw)
    val chest    = Quat.yaw(upperYaw)

    // root: the hips, the height from the mannequin's hip joints scaled onto the SMPL-X legs
    val hipJointsY  = (pose.leftLeg.hip.y + pose.rightLeg.hip.y) / 2
    val bindHipsY   = (s.bind(index("LeftUpLeg")).y + s.bind(index("RightUpLeg")).y) / 2
    val pelvisRot   = facing * Quat.roll(pose.hipRoll)
    val hips        = pose.hips
    val root        = Vec3(hips.x, liftY(s, hipJointsY) + (s.bind(0).y - bindHipsY), hips.z)
    world(0) = pelvisRot

    // torso: spine, chest, neck and head turn with the upper body, level
    def lerpYaw(t: Double) = Quat.yaw(hipYaw + (upperYaw - hipYaw) * t)
    world(index("Spine"))  = lerpYaw(1.0 / 3)
    world(index("Spine1")) = lerpYaw(2.0 / 3)
    world(index("Spine2")) = chest
    for n <- Seq("Neck", "Head", "Jaw", "LeftEye", "RightEye", "LeftShoulder", "RightShoulder") do world(index(n)) = chest

    // legs
    def leg(side: String, l: LegPose, foot: Foot, footYaw: Double): Unit =
      val (iUp, iKnee, iFoot, iToe) = (index(side + "UpLeg"), index(side + "Leg"), index(side + "Foot"), index(side + "ToeBase"))
      val hipJoint = root + pelvisRot.rotate(s.offset(iUp))
      val heel     = pose.heelAngle(foot)
      val footRot  = Quat.yaw(footYaw) * Quat.pitch(heel)
      val toeRest  = s.bind(iToe) - s.bind(iFoot)
      val flat     = Vec3(l.ankle.x, liftY(s, l.ankle.y), l.ankle.z)
      val ball     = flat + Quat.yaw(footYaw).rotate(toeRest)
      val ankle    = ball - footRot.rotate(toeRest)
      // the knee bends towards the mannequin's knee (forward of the hip-ankle line)
      val axis     = (l.ankle - l.hip).normalized
      val bend     = (l.knee - l.hip) - axis * (l.knee - l.hip).dot(axis)
      val pole     = if bend.length > 1e-4 then bend.normalized else facing.rotate(Forward)
      val (knee, reached) = twoBone(hipJoint, ankle, s.boneLength(side + "UpLeg", side + "Leg"), s.boneLength(side + "Leg", side + "Foot"), pole)
      val thighDir = knee - hipJoint
      val shinDir  = reached - knee
      // the shin bends backwards: hinge = thigh x (backward) for a straight leg
      val hinge    = hingeOf(thighDir, shinDir, facing.rotate(Forward) * -1.0)
      val restThigh = s.bind(iKnee) - s.bind(iUp)
      val restShin  = s.bind(iFoot) - s.bind(iKnee)
      world(iUp)   = Quat.aligning(restThigh, Side, thighDir, hinge)
      world(iKnee) = Quat.aligning(restShin, Side, shinDir, hinge)
      world(iFoot) = footRot
      world(iToe)  = Quat.yaw(footYaw)
    leg("Left", pose.leftLeg, Foot.Left, pose.leftFootYaw)
    leg("Right", pose.rightLeg, Foot.Right, pose.rightFootYaw)

    // arms: the drawn arm's directions (held hand) or relaxed hanging, elbow in its anatomical plane
    def arm(side: String, hand: Hand): Unit =
      val (iArm, iFore, iHand) = (index(side + "Arm"), index(side + "ForeArm"), index(side + "Hand"))
      val sign = if hand == Hand.Left then 1.0 else -1.0
      val (upDir, foreDir) = BodyMotion.arm(pose, hand) match
        case Some(a) => (a.elbow - a.shoulder, a.wrist - a.elbow)
        case None    => (chest.rotate(Vec3(0.12 * sign, -1.0, 0.02)), chest.rotate(Vec3(0.06 * sign, -0.9, 0.35)))
      val forward   = chest.rotate(Forward)
      val pole      = if math.abs(upDir.normalized.dot(forward)) < 0.95 then forward else Up
      val hinge     = hingeOf(upDir, foreDir, pole)
      val restUp    = s.bind(iFore) - s.bind(iArm)
      val restFore  = s.bind(iHand) - s.bind(iFore)
      // the upper arm carries the elbow's hinge (bind direction x forward) onto the target hinge; the forearm then swings
      // from where the upper arm puts it onto its target by the shortest rotation, which is a pure flexion about an
      // axis perpendicular to the forearm (no twist), in the elbow's plane
      world(iArm)  = Quat.aligning(restUp, restUp.normalized.cross(Forward), upDir, hinge)
      world(iFore) = (Quat.fromUnitVectors(world(iArm).rotate(restFore).normalized, foreDir.normalized) * world(iArm)).normalized
      world(iHand) = world(iFore)
    arm("Left", Hand.Left)
    arm("Right", Hand.Right)

    val local = Vector.tabulate(s.size) { i =>
      if i >= SmplxSkeleton.FirstFinger then s.relaxedFingers(i - SmplxSkeleton.FirstFinger)
      else
        val parent = s.parents(i)
        if parent < 0 then world(i) else (world(parent).conjugate * world(i)).normalized
    }
    SmplxPose(root, local)
