package salsa.engine

import salsa.dsl.{Foot, Placement}

/** An edit of one foot on one count, relative to the capture: the planted foot moves by (dx, dz) in the dancer frame
  * (x = left, z = forward, metres) and turns by dyaw (radians, + towards the dancer's left).
  */
final case class FootOffset(dx: Double = 0.0, dz: Double = 0.0, dyaw: Double = 0.0):
  def +(o: FootOffset): FootOffset = FootOffset(dx + o.dx, dz + o.dz, dyaw + o.dyaw)
  def *(k: Double): FootOffset = FootOffset(dx * k, dz * k, dyaw * k)
  def isZero: Boolean = math.abs(dx) < 1e-12 && math.abs(dz) < 1e-12 && math.abs(dyaw) < 1e-12
  def shift: Vec3 = Vec3(dx, 0, dz)

object FootOffset:
  val Zero: FootOffset = FootOffset()

/** One retargeted frame of a dancer: the SMPL-X pose in the dancer frame (place the skeleton's root object at
  * placement, exactly like SmplxDslStage does for SmplxRetarget), the ankles it reaches and the ankle targets of the
  * edited foot placements (both dancer frame), and the interpolated weight on the right foot.
  */
final case class VideoDrivenFrame(placement: Placement, pose: SmplxPose, leftAnkle: Vec3, rightAnkle: Vec3,
    leftTarget: Vec3, rightTarget: Vec3, weightOnRight: Double, leftOffset: FootOffset, rightOffset: FootOffset):
  def ankle(foot: Foot): Vec3 = if foot == Foot.Left then leftAnkle else rightAnkle
  def target(foot: Foot): Vec3 = if foot == Foot.Left then leftTarget else rightTarget
  /** An ankle in Salsa Studio world coordinates. */
  def worldAnkle(foot: Foot): Vec3 = Vec3.toWorld(placement, ankle(foot))

/** Drives the SMPL-X Neutral skeleton from a captured 8-count cycle (VideoCaptureProfile) while honouring DSL edits of
  * the foot placements. Pure; the output is the same 55-joint SmplxPose as SmplxRetarget's, on the same bind pose, so
  * the existing (clothed) SMPL-X GLBs play it without any bind or skinning change.
  *
  * - Unedited: the captured pose itself (hips, Cuban hip motion, spine, shoulders, arms, legs and feet of the video).
  * - Foot edits: each count's edit (FootOffset) is keyed at the phase that count's placement was taken at; between keys
  *   the offset eases (smoothstep, cyclic over the 8 counts), so an edited foot lands on its new spot while it is
  *   planted and travels smoothly in between. The hips follow the edits by the captured weight distribution (offset of
  *   the left foot times the weight on the left plus the right's times the weight on the right) plus a free hip offset;
  *   the upper body keeps its captured local rotations (it moves with the hips, nothing else changes).
  * - Legs: two-bone IK from the new hip joints to the shifted captured ankles, the knee bending in the captured knee's
  *   plane; thigh and shin turn by the shortest rotation from their captured directions (the captured twist is kept),
  *   the foot keeps its captured orientation turned by the yaw edit, the toes their captured local rotation.
  */
object VideoDrivenRetarget:
  /** The joints above the hips (spine, neck, head, jaw, eyes, shoulders, arms, hands; fingers are blended too). */
  val UpperBodyJoints: Set[String] = Set("Spine", "Spine1", "Spine2", "Neck", "Head", "Jaw", "LeftEye", "RightEye",
    "LeftShoulder", "RightShoulder", "LeftArm", "RightArm", "LeftForeArm", "RightForeArm", "LeftHand", "RightHand")

  def smoothstep(t: Double): Double =
    val u = math.max(0.0, math.min(1.0, t))
    u * u * (3 - 2 * u)

  /** The offset of one foot at a count position from its keys ((phase, offset) per count, phases in 0 until 8). */
  def offsetAt(keys: Vector[(Double, FootOffset)], position: Double): FootOffset =
    if keys.isEmpty || keys.forall(_._2.isZero) then FootOffset.Zero
    else
      val p      = VideoCaptureProfile.wrap(position)
      val sorted = keys.sortBy(_._1)
      val n      = sorted.size
      // the last key at or before p (cyclic) and the one after it
      val idx    = sorted.lastIndexWhere(_._1 <= p) match { case -1 => n - 1; case i => i }
      val (pa, a) = sorted(idx)
      val (pb, b) = sorted((idx + 1) % n)
      val span   = { val d = pb - pa; if d <= 0 then d + VideoCaptureProfile.Counts else d }
      val since  = { val d = p - pa; if d < 0 then d + VideoCaptureProfile.Counts else d }
      if span < 1e-9 then b else a + (b + a * -1.0) * smoothstep(since / span)

  /** Keys of one foot: the captured placement phases with their edits (counts 1..8). */
  def keys(profile: VideoCaptureProfile, foot: Foot, edits: Vector[FootOffset]): Vector[(Double, FootOffset)] =
    require(edits.size == VideoCaptureProfile.Counts, "one edit per count")
    profile.feet(foot).map(p => (p.phase, edits(p.count - 1)))

  /** The retargeted frame of a dancer at a count position (0 = count 1). leftEdits / rightEdits: one FootOffset per
    * count 1..8. hipOffset: an extra shift of the hips (dancer frame); the feet stay on their targets.
    */
  def retarget(s: SmplxSkeleton, profile: VideoCaptureProfile, placement: Placement, position: Double,
      leftEdits: Vector[FootOffset], rightEdits: Vector[FootOffset], hipOffset: Vec3 = Vec3.Zero): VideoDrivenFrame =
    import s.index
    val sample  = profile.sampleAt(position)
    val capture = VideoCaptureProfile.pose(s, sample)
    val cj      = SmplxRetarget.joints(s, capture)
    val lOff    = offsetAt(keys(profile, Foot.Left, leftEdits), position)
    val rOff    = offsetAt(keys(profile, Foot.Right, rightEdits), position)
    val w       = sample.weightOnRight
    val iL      = index("LeftFoot")
    val iR      = index("RightFoot")
    val lTarget = cj(iL) + lOff.shift
    val rTarget = cj(iR) + rOff.shift
    if lOff.isZero && rOff.isZero && hipOffset.length < 1e-12 then
      VideoDrivenFrame(placement, capture, cj(iL), cj(iR), lTarget, rTarget, w, lOff, rOff)
    else
      val root   = capture.root + lOff.shift * (1 - w) + rOff.shift * w + hipOffset
      val pelvis = cj.rotations(0)
      val local  = capture.local.toArray
      def leg(side: String, off: FootOffset, target: Vec3): Unit =
        val (iUp, iKnee, iFoot) = (index(side + "UpLeg"), index(side + "Leg"), index(side + "Foot"))
        val (hipC, kneeC, ankleC) = (cj(iUp), cj(iKnee), cj(iFoot))
        val hipN  = root + pelvis.rotate(s.offset(iUp))
        val axis  = (ankleC - hipC).normalized
        val bend  = (kneeC - hipC) - axis * (kneeC - hipC).dot(axis)
        val pole  = if bend.length > 1e-5 then bend.normalized else pelvis.rotate(Vec3(0, 0, 1))
        val (kneeN, reached) = SmplxRetarget.twoBone(hipN, target, s.offset(iKnee).length, s.offset(iFoot).length, pole)
        val upW   = (Quat.fromUnitVectors((kneeC - hipC).normalized, (kneeN - hipN).normalized) * cj.rotations(iUp)).normalized
        val kneeW = (Quat.fromUnitVectors((ankleC - kneeC).normalized, (reached - kneeN).normalized) * cj.rotations(iKnee)).normalized
        val footW = (Quat.yaw(off.dyaw) * cj.rotations(iFoot)).normalized
        local(iUp)   = (pelvis.conjugate * upW).normalized
        local(iKnee) = (upW.conjugate * kneeW).normalized
        local(iFoot) = (kneeW.conjugate * footW).normalized
      leg("Left", lOff, lTarget)
      leg("Right", rOff, rTarget)
      val pose = SmplxPose(root, local.toVector)
      val j    = SmplxRetarget.joints(s, pose)
      VideoDrivenFrame(placement, pose, j(iL), j(iR), lTarget, rTarget, w, lOff, rOff)

  /** Blends the upper body (UpperBodyJoints and the fingers) of a DSL-driven pose (e.g. SmplxRetarget.retarget of the
    * DSL dancer, with its hand holds) into a video-driven pose: weight 0 keeps the video, 1 takes the DSL's local
    * rotations. Hips, legs and feet always stay video-driven.
    */
  def blendUpperBody(s: SmplxSkeleton, video: SmplxPose, dsl: SmplxPose, weight: Double): SmplxPose =
    if weight <= 0 then video
    else
      val t     = math.min(1.0, weight)
      val upper = UpperBodyJoints.map(s.index)
      SmplxPose(video.root, Vector.tabulate(s.size) { i =>
        if upper(i) || i >= SmplxSkeleton.FirstFinger then VideoCaptureProfile.slerp(video.local(i), dsl.local(i), t)
        else video.local(i)
      })
