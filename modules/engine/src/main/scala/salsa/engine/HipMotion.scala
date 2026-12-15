package salsa.engine

import salsa.dsl.*

/** The hip movement of the dance: the pelvis carries the motion; the upper body travels forward and back with it, and more.
  *
  * While dancing (FootPose.stillTorso) the torso, chest, shoulders and head hang from a reference (DancerPose.pelvis)
  * that is the pelvis of the standing pose plus the FORWARD/BACK part of the hip offset (TorsoForwardShare = 4/3 of it,
  * along the dancer's facing: 8 cm when the hips are 6 cm out): the upper body travels forward and back further than the
  * hips, the belly furthest (BellyForwardShare 1.75: 10.5 cm), the head a little more than the shoulders (1.4: 8.4 cm), but
  * stays completely still sideways, in rotation and in height. The hips (the pelvis proper, the joints the legs hang from)
  * move relative to that reference with what is left (sideways, dip, rotation, and the small forward/back difference),
  * over the weight-bearing foot:
  *
  *  - sideways (dancer-local x, left positive): LateralShift towards the weight foot; with the weight in the middle
  *    (w = 0.5, e.g. the standing pose) nothing moves; the weight itself is interpolated between the counts, so the
  *    hips glide.
  *  - forward / back (z): ForwardGain of the weight foot's distance from the stance centre, capped at ForwardMax, so the
  *    hips follow the supporting leg without leaving the torso far behind.
  *  - dip (y): DipPerStride per metre of stride (as before, the legs have to reach).
  *  - rotation (yaw about the vertical): RotationDeg, the free hip goes forward: weight on the left foot turns the
  *    pelvis so the right hip is forward, and the other way round; it glides with the weight.
  *
  * Pure functions of the foot pose; the standing pose (feet together, weight centred) gives no hip movement at all.
  */
object HipMotion:
  /** Lateral shift of the hips towards the weight foot, metres (3.5 cm). */
  val LateralShift: Double = 0.035
  /** Fraction of the weight foot's forward/back distance (from the stance centre) that the hips follow. */
  val ForwardGain: Double = 0.5
  /** Cap of the forward/back hip offset from under the torso, metres (6 cm). */
  val ForwardMax: Double = 0.06
  /** Rotation of the hips about the vertical, degrees (8 degrees towards the free hip going forward). */
  val RotationDeg: Double = 8.0
  val RotationRad: Double = math.toRadians(RotationDeg)
  /** Vertical dip of the hips per metre of stride (as the body solver always had it). */
  val DipPerStride: Double = 0.08
  /** z of the stance centre (dancer-local): the feet of the standing pose are at z = 0. */
  val StanceCentreZ: Double = 0.0

  /** Marko, 18:49: the upper body travels forward and back MORE than the hips (6 cm): the belly about 10.5 cm, the head
    * about 8.4 cm, the shoulders 8 cm, so the belly clearly more than the shoulders and the head just a little more than
    * the shoulders (it travels with the upper torso, no bob of its own). Forward/back only: the sideways shift (3.5 cm), the
    * rotation (8 degrees) and the dip stay with the hips. All as shares of the hips' forward/back offset (at most ForwardMax).
    *
    * The SHOULDER line (the torso reference DancerPose.pelvis: chest, shoulders, arm and contact anchors) travels with
    * TorsoForwardShare of the hips' forward/back offset: 4/3, i.e. 8 cm when the hips are 6 cm out. The reference is what the
    * arms, the hand holds and the contacts hang from, so the drawn shoulders and the arm solver agree.
    */
  val TorsoForwardShare: Double = 4.0 / 3.0

  /** The BELLY (waist and lower ribs): 1.75 of the hips' offset, 10.5 cm at 6 cm. It is drawn by bending the torso capsule
    * (rendering only, Mannequin): the belly region goes with BellyForwardShare, the shoulder line stays at TorsoForwardShare,
    * and in between the capsule blends smoothly.
    */
  val BellyForwardShare: Double = 1.75

  /** The HEAD: 1.4 of the hips' offset, 8.4 cm at 6 cm: the shoulders' travel plus 0.4 cm (a little more, it carries on the
    * motion of the upper torso). A pure function of the same offset: no bob of its own.
    */
  val HeadForwardShare: Double = 1.4

  /** The belly's extra forward/back travel on top of the shoulder line, as a share of the hips' offset. */
  val BellyExtraForwardShare: Double = BellyForwardShare - TorsoForwardShare
  /** The head's extra forward/back travel on top of the shoulder line, as a share of the hips' offset. */
  val HeadExtraForwardShare: Double = HeadForwardShare - TorsoForwardShare

  /** The largest forward/back travel (m) of the shoulders, the belly and the head, when the hips are ForwardMax out. */
  val MaxShoulderTravel: Double = TorsoForwardShare * ForwardMax
  val MaxBellyTravel: Double    = BellyForwardShare * ForwardMax
  val MaxHeadTravel: Double     = HeadForwardShare * ForwardMax

  /** Heights above the pelvis (m): the belly region (full BellyForwardShare) reaches up to BellyTopHeight, the shoulder
    * line (TorsoForwardShare only) starts at ShoulderLineHeight (ArmProportions.ShoulderHeight, 0.55); a smoothstep in
    * between.
    */
  val BellyTopHeight: Double     = 0.30
  val ShoulderLineHeight: Double = 0.55

  /** The CHEST (ribcage, between belly and shoulder line): 1.58 of the hips' offset, 9.5 cm at 6 cm, so the ribcage
    * carries the belly's motion up towards the shoulders instead of falling straight back to the shoulder share.
    * Rendering only, like the belly. In phase with the hips (no lag), no tilt: the torso stays upright.
    */
  val ChestForwardShare: Double = 1.58
  val ChestHeight: Double       = 0.42
  val MaxChestTravel: Double    = ChestForwardShare * ForwardMax
  /** The chest's extra forward/back travel on top of the shoulder line, as a fraction of the belly's extra. */
  val ChestExtraFraction: Double = (ChestForwardShare - TorsoForwardShare) / BellyExtraForwardShare

  private def smoothstep(t: Double): Double =
    val u = math.max(0.0, math.min(1.0, t))
    u * u * (3 - 2 * u)

  /** Weight of the belly follow at a height above the pelvis: 1 in the belly, ChestExtraFraction at ChestHeight,
    * 0 from the shoulder line up; smooth (smoothstep) in between.
    */
  def bellyGrade(heightAbovePelvis: Double): Double =
    val h = heightAbovePelvis
    if h <= BellyTopHeight then 1.0
    else if h >= ShoulderLineHeight then 0.0
    else if h <= ChestHeight then
      1.0 - (1.0 - ChestExtraFraction) * smoothstep((h - BellyTopHeight) / (ChestHeight - BellyTopHeight))
    else ChestExtraFraction * smoothstep((ShoulderLineHeight - h) / (ShoulderLineHeight - ChestHeight))

  /** Total forward/back offset (dancer-local z) from the standing pose of the belly, the shoulder line and the head, for a
    * hip offset. Forward/back only.
    */
  def bellyFollow(shift: Vec3): Vec3    = Vec3(0.0, 0.0, BellyForwardShare * shift.z)
  def shoulderFollow(shift: Vec3): Vec3 = torsoFollow(shift)
  def headFollow(shift: Vec3): Vec3     = Vec3(0.0, 0.0, HeadForwardShare * shift.z)

  /** The hips' forward/back offset from the standing pelvis, recovered from the part of it the torso reference does not
    * take (DancerPose.hipShift.z = (1 - TorsoForwardShare) of it; the reference is ahead of the hips, so it is negative
    * when the hips are forward). Zero for a pose without still torso (hipShift 0).
    */
  def hipOffsetFromShift(hipShiftZ: Double): Double =
    if math.abs(1.0 - TorsoForwardShare) < 1e-9 then 0.0 else hipShiftZ / (1.0 - TorsoForwardShare)

  /** The extra forward/back offset (dancer-local z) of the torso surface at a height above the pelvis, on top of the
    * torso reference (the shoulder line), for a pose with this hipShift.z. This is what the renderer adds to every vertex
    * of the torso capsule. Pure.
    */
  def upperBodyExtra(hipShiftZ: Double, heightAbovePelvis: Double): Double =
    bellyGrade(heightAbovePelvis) * BellyExtraForwardShare * hipOffsetFromShift(hipShiftZ)

  /** As upperBodyExtra, from the hips' full forward/back offset (DancerPose.hipOffset.z). Pure. */
  def upperBodyExtraFor(hipOffsetZ: Double, heightAbovePelvis: Double): Double =
    bellyGrade(heightAbovePelvis) * BellyExtraForwardShare * hipOffsetZ

  /** As headExtra, from the hips' full forward/back offset. Pure. */
  def headExtraFor(hipOffsetZ: Double): Double = HeadExtraForwardShare * hipOffsetZ

  /** The extra forward/back offset of the head on top of the torso reference (the shoulders). Pure. */
  def headExtra(hipShiftZ: Double): Double = HeadExtraForwardShare * hipOffsetFromShift(hipShiftZ)

  /** The largest horizontal distance of the hips from the standing pelvis. */
  val MaxHorizontalOffset: Double = math.sqrt(LateralShift * LateralShift + ForwardMax * ForwardMax)

  /** The largest horizontal distance of the hips from under the torso (the torso carries the forward/back part). */
  val MaxHipsFromTorso: Double = math.sqrt(LateralShift * LateralShift + math.pow(ForwardMax * (1 - TorsoForwardShare), 2))

  /** The part of the hip offset the torso travels with: forward/back only (dancer-local z). */
  def torsoFollow(shift: Vec3): Vec3 = Vec3(0.0, 0.0, TorsoForwardShare * shift.z)

  private def clamp(v: Double, max: Double): Double = math.max(-max, math.min(max, v))

  /** Hip offset from the standing pelvis (dancer-local): x to the left, y up (negative: dip), z forward. */
  def shift(feet: FootPose): Vec3 =
    val w       = feet.weightOnRight
    val supportZ = feet.left.z * (1 - w) + feet.right.z * w
    val stride  = math.abs(feet.left.z - feet.right.z)
    Vec3(
      LateralShift * (1 - 2 * w),
      0.0 - DipPerStride * stride,
      clamp(ForwardGain * (supportZ - StanceCentreZ - feet.restCentreZ), ForwardMax)
    )

  /** Rotation of the hips about the vertical (radians): positive turns the dancer's forward towards the left, so the
    * right hip comes forward.
    */
  def yaw(feet: FootPose): Double = RotationRad * (1 - 2 * feet.weightOnRight)

  /** A dancer-local offset turned about the vertical by yaw (the same convention as Three.js rotation.y). */
  def rotated(v: Vec3, yaw: Double): Vec3 =
    if yaw == 0.0 then v
    else
      val (s, c) = (math.sin(yaw), math.cos(yaw))
      Vec3(v.x * c + v.z * s, v.y, -v.x * s + v.z * c)
