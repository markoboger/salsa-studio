package salsa.engine

/** Keeps a posed SMPL-X dancer on the floor: lifts the root just enough that no foot joint (ankle, toe base) sits
  * lower than its height above the soles in the bind pose. Never lowers a dancer, so heel lifts and steps in the air
  * stay as they are. Used by the viewer for the video-driven BasicStep, whose captured motion can sink a foot by a
  * centimetre or two at weight transfers.
  */
object SmplxGrounding:
  val FootJoints: Vector[String] = Vector("LeftFoot", "RightFoot", "LeftToeBase", "RightToeBase")

  /** How far (m, >= 0) the root must be raised so no foot joint is below its bind-pose height above the soles. */
  def lift(s: SmplxSkeleton, p: SmplxPose): Double =
    val j = SmplxRetarget.joints(s, p)
    FootJoints.map { n =>
      val i = s.index(n)
      (s.bind(i).y - s.soleY) - j(i).y
    }.foldLeft(0.0)(math.max)

  /** The pose with its root raised by lift (unchanged when the feet are already on or above the floor). */
  def grounded(s: SmplxSkeleton, p: SmplxPose): SmplxPose =
    val l = lift(s, p)
    if l <= 0 then p else p.copy(root = p.root + Vec3(0, l, 0))
