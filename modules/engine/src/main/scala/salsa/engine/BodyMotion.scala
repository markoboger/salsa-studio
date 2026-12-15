package salsa.engine

import salsa.dsl.Hand

/** How the drawn body follows the hips (Marko, 2026-12-15), rendering only; pure functions of a solved pose. The hold
  * reference (DancerPose.pelvis) and therefore every hand position stay as solved; the arms are re-solved from the drawn
  * shoulders to the same hands (ArmSolver.adapt).
  *
  *  - Forward / back: the drawn torso is DancerPose.torsoOffset away from the reference: the hips move symmetrically about
  *    the rest stance centre (forward on 1, back on 5 by the same amount) and the torso travels with them.
  *  - Belly: tightly coupled to the hips' sideways swing and rotation (Cuban motion): BellyLateralCoupling of the hips'
  *    sideways offset from the torso reference, BellyYawCoupling of their rotation.
  *  - Upper torso: stays mostly stable at the shoulders and sways along by a small damped share (UpperSwayCoupling of the
  *    sideways offset, UpperYawCoupling of the rotation), carrying the shoulders, neck and head.
  */
object BodyMotion:
  /** Share of the hips' sideways offset the belly follows. */
  val BellyLateralCoupling: Double = 0.85
  /** Share of the hips' rotation the belly follows. */
  val BellyYawCoupling: Double = 0.85
  /** Share of the hips' sideways offset the upper torso sways along (damped). */
  val UpperSwayCoupling: Double = 0.12
  /** Share of the hips' rotation the upper torso turns along (damped). */
  val UpperYawCoupling: Double = 0.12

  /** The hips' sideways offset (dancer-local x) from the torso reference. */
  def hipLateral(p: DancerPose): Double = p.hips.x - p.pelvis.x

  def bellyOffset(p: DancerPose): Vec3 = Vec3(BellyLateralCoupling * hipLateral(p), 0, 0)
  def bellyYaw(p: DancerPose): Double  = BellyYawCoupling * p.hipYaw
  def upperSway(p: DancerPose): Vec3   = Vec3(UpperSwayCoupling * hipLateral(p), 0, 0)
  def upperYaw(p: DancerPose): Double  = UpperYawCoupling * p.hipYaw

  /** The drawn shoulder joint (dancer-local): the reference shoulder moved with the drawn torso, swayed and turned. */
  def shoulder(p: DancerPose, side: Hand): Vec3 =
    p.pelvis + p.torsoOffset + upperSway(p) + HipMotion.rotated(BodyAnchors.shoulderOffset(side), upperYaw(p))

  /** The arm as drawn: hung from the drawn shoulder, reaching the same hand. */
  def arm(p: DancerPose, side: Hand): Option[ArmPose] =
    (if side == Hand.Left then p.leftArm else p.rightArm).map(a => ArmSolver.adapt(a, shoulder(p, side)))
