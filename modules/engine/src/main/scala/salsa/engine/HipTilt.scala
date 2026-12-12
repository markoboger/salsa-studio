package salsa.engine

import salsa.dsl.*
import salsa.engine.Proportions.*

/** Hip tilt in the frontal plane (Koordination only): the hip of the weighted leg rises and the other side drops, driven by
  * the weight like the hip rotation (HipMotion.yaw). With the weight on the left foot the left hip is up and the right
  * hip down; with the weight on the right foot the other way round; with the weight in the middle (e.g. on the way
  * from one foot to the other) the hips are level. The weight itself is interpolated between the counts, so the tilt glides.
  *
  * Marko: about 5 to 6 degrees, here TiltDeg = 5.5. The hip joints (the legs' roots) rise and drop by HipHalfWidth *
  * sin(tilt) = 0.09 m * 0.096 = 8.6 mm each; the feet stay where they are, so the legs are solved again from the tilted
  * hips. The torso stays still: the chest, shoulders and head hang from the torso reference (DancerPose.pelvis), which the
  * tilt does not touch, so the chest stays level (ChestRollDeg = 0, well inside the 1 degree allowed). The 8 degree hip
  * yaw, the heels and every other figure are untouched. Pure.
  */
object HipTilt:
  /** Tilt of the hip line about the dancer's forward axis, degrees (5.5). */
  val TiltDeg: Double = 5.5
  val TiltRad: Double = math.toRadians(TiltDeg)
  /** How far the chest rolls in the world (degrees): it does not, the torso stays level. At most 1 degree is allowed. */
  val ChestRollDeg: Double = 0.0

  /** Which figures get the hip tilt: the Koordination, whichever way it travels. */
  def appliesTo(timeline: Timeline): Boolean = Koordination.isKoordination(timeline.figureName)

  /** The roll (radians) of the hips for a weight (0 = all on the left foot, 1 = all on the right): positive lifts the left
    * hip (Three.js rotation.z of the hips), like HipMotion.yaw it is +TiltRad on the left foot and -TiltRad on the right.
    */
  def roll(weightOnRight: Double): Double = TiltRad * (1 - 2 * weightOnRight)

  /** The pose with the hips tilted by the weight: only the hip joints and the legs change (the feet stay), and hipRoll
    * says how far the hips are drawn tilted.
    */
  def tilted(pose: DancerPose): DancerPose =
    val r = roll(pose.weightOnRight)
    if r == 0.0 then pose
    else
      def hip(old: Vec3, sign: Double) =
        old + HipMotion.rotated(Vec3(sign * HipHalfWidth * (math.cos(r) - 1.0), sign * HipHalfWidth * math.sin(r), 0.0), pose.hipYaw)
      val forward = Vec3(0, 0, 1)
      pose.copy(
        leftLeg = LegSolver.solve(hip(pose.leftLeg.hip, 1.0), pose.leftLeg.ankle, Thigh, Shin, forward).copy(ankle = pose.leftLeg.ankle),
        rightLeg = LegSolver.solve(hip(pose.rightLeg.hip, -1.0), pose.rightLeg.ankle, Thigh, Shin, forward).copy(ankle = pose.rightLeg.ankle),
        hipRoll = r
      )

  /** The step of the pose pipeline of TimelinePlayer: tilts the hips in a Koordination, leaves every other figure alone. */
  def follow(timeline: Timeline)(pose: DancerPose): DancerPose =
    if appliesTo(timeline) then tilted(pose) else pose
