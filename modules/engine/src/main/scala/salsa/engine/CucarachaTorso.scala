package salsa.engine

import salsa.dsl.*

/** The Cucaracha's whole-body lateral shift (Marko, 12 Dec, 20:10): the three weight shifts of counts 1 2 3 (and 5 6 7) move
  * the WHOLE BODY sideways, not just the legs. With the weight fully on a foot, the body centre (hips, torso, head, arm and
  * contact anchors) sits over that foot: over the outer foot after the step out (counts 1 and 5), back over the inner foot
  * on the return (2 and 6), over the closing foot with the feet together (3 and 7), held on 4 and 8.
  *
  *  - The body centre's sideways position is the weighted average of the two ankles' sideways positions, weighted by the
  *    weight: left ankle x * (1 - w) + right ankle x * w, with w = weightOnRight. It is in phase with the weight, so it
  *    glides with it, and it is NOT clamped: it goes as far as the foot does.
  *  - No rotation: the hip rotation of HipMotion (8 degrees) is switched off for the Cucaracha.
  *  - The legs hang from the moved hips to the same ankles (the knees are solved again with the same two-bone solver);
  *    the feet, the ankles and the forward/back and height parts of the pose stay as the solver made them.
  *
  * A Cucaracha-specific post-processing step of the solved pose; the shared body solver (Body, HipMotion) is not changed,
  * and every other figure is untouched. torsoSwayX records how far the torso reference moved, so that DancerPose.hips
  * stays consistent with the hips.
  */
object CucarachaTorso:
  def appliesTo(timeline: Timeline): Boolean = Cucaracha.isCucaracha(timeline.figureName)

  /** Sideways position (dancer-local x) of the body centre for these feet: over the weighted foot when the weight is fully on it. */
  def bodyCentreX(leftAnkleX: Double, rightAnkleX: Double, weightOnRight: Double): Double =
    leftAnkleX * (1 - weightOnRight) + rightAnkleX * weightOnRight

  /** This pose with the whole body moved sideways by half the offset to the weighted foot, keeping HipMotion's hip sway. */
  /** Marko, 12 Dec 20:20: the lateral hip and upper-body movement is HALVED: the feet still travel the full cell
    * (24 cm), the body only half of that, 12 cm. The body keeps the same coordination (hips and torso together, over the
    * weighted foot's side), it just goes half as far from the dancer's stance centre.
    */
  val LateralAmplitude: Double = 0.12
  val AmplitudeShare: Double   = LateralAmplitude / Timeline.CellSize // 0.5

  def followed(pose: DancerPose, centreX: Double = 0.0): DancerPose =
    import Proportions.*
    val full   = bodyCentreX(pose.leftLeg.ankle.x, pose.rightLeg.ankle.x, pose.weightOnRight)
    val target = centreX + AmplitudeShare * (full - centreX)
    val moved  = pose.copy(
      pelvis = pose.pelvis.copy(x = target),
      torsoSwayX = pose.hipShift.x,
      // hipYaw stays as the body solver set it: HipMotion.yaw(feet), the same 8 degree sway as BasicStep
    )
    // The free leg has to reach from the shifted hips to its foot: with the body over the outer foot it would be longer
    // than thigh + shin and the solver would pull the ankle off its spot. So the body dips just enough that both legs reach.
    val limit = Thigh + Shin - 1e-4
    def hipOf(h: Vec3, sign: Double) = h + HipMotion.rotated(Vec3(sign * HipHalfWidth, -HipDrop, 0), moved.hipYaw)
    def dropFor(h: Vec3, sign: Double, ankle: Vec3): Double =
      val j = hipOf(h, sign)
      val horiz2 = math.pow(j.x - ankle.x, 2) + math.pow(j.z - ankle.z, 2)
      val dy = j.y - ankle.y
      if horiz2 + dy * dy <= limit * limit then 0.0
      else dy - math.sqrt(math.max(0.0, limit * limit - horiz2))
    val dip = math.max(dropFor(moved.hips, 1, pose.leftLeg.ankle), dropFor(moved.hips, -1, pose.rightLeg.ankle))
    val sunk = if dip <= 0.0 then moved else moved.copy(pelvis = moved.pelvis - Vec3(0.0, dip, 0.0))
    val hips = sunk.hips
    def hip(sign: Double) = hipOf(hips, sign)
    val forward = Vec3(0, 0, 1)
    sunk.copy(
      leftLeg  = LegSolver.solve(hip(1), pose.leftLeg.ankle, Thigh, Shin, forward),
      rightLeg = LegSolver.solve(hip(-1), pose.rightLeg.ankle, Thigh, Shin, forward)
    )

  /** The step for the timeline's poses: followed for a Cucaracha, the identity for every other figure. */
  def follow(timeline: Timeline, dancer: Dancer): DancerPose => DancerPose =
    if !appliesTo(timeline) then identity
    else
      val centre = timeline.frames.head.position.footOffset(dancer).x // the stance centre: midway between the home feet
      pose => followed(pose, centre)
