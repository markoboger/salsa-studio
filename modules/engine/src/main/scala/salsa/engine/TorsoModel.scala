package salsa.engine

/** The procedural dancer torso in two parts plus a neck (Marko, 2026-12-15), in pelvis-relative dancer-local metres
  * (x = left, y = up, z = forward), the frame of the mannequin's TorsoRoot joint:
  *
  *  - Belly: a sphere about the size of the head (BellyRadius = HeadRadius), in the dancer's body colour, its centre
  *    BellyCenterY above the pelvis so it sinks a little into the hip box (which reaches HipTop above the pelvis).
  *  - Upper torso: a shorter oval capsule (the dancer's TorsoShape in width and depth, UpperCapRadius vertically) that
  *    sits on the belly sphere (its bottom inside the sphere's upper half) and carries the shoulders, the neck and the
  *    head. It hangs on its own joint at the belly centre and can tilt forward (+) / back (-) about the dancer's x axis
  *    (tilted); tilt 0 (the default) keeps everything upright, so poses look the same apart from the geometry.
  *  - Neck: a small cylinder from inside the upper torso up into the head.
  *
  * The shoulder joints stay at ArmProportions.ShoulderHeight (0.55 m above the pelvis) and the head where it was: lowering
  * the shoulders would move every solved hand hold (34 measured hold tests pin those heights), so the upper torso ends
  * just above the shoulder joints with a flatter top (UpperCapHeight) instead of 8 cm above them, and the neck shows
  * between it and the head. The collision capsule (TorsoShape) is unchanged and envelopes both parts. Pure.
  */
object TorsoModel:
  /** The head sphere (mannequin: SphereGeometry(0.11)) and its centre above the pelvis (spine 0.08 + head 0.62), unchanged. */
  val HeadRadius: Double = 0.11
  val HeadY: Double      = 0.70

  /** Top of the hip box above the pelvis (mannequin: BoxGeometry(0.3, 0.14, 0.18) centred on the hips). */
  val HipTop: Double = 0.07

  val BellyRadius: Double  = HeadRadius
  val BellyCenterY: Double = 0.13

  /** The shoulder joints (unchanged, see above). */
  val ShoulderHeight: Double = ArmProportions.ShoulderHeight

  /** The upper torso: its bottom lies UpperSink * BellyRadius above the belly centre (inside the sphere, so it sits on
    * it without a gap); its top a little above the shoulder joints.
    */
  val UpperSink: Double      = 0.6
  val UpperBottom: Double    = BellyCenterY + UpperSink * BellyRadius
  val UpperTop: Double       = ShoulderHeight + 0.03
  /** The vertical semi-axis of the upper torso's rounded ends: flatter than the old torso (TorsoShape.CapRadius), so the
    * shoulder line is broad where the arms hang.
    */
  val UpperCapHeight: Double = 0.05
  /** The mannequin draws the upper torso as the old capsule (radius TorsoShape.CapRadius) scaled by UpperScaleY in y:
    * its rounded ends become UpperCapHeight high and its straight middle UpperLength long (before scaling).
    */
  val UpperScaleY: Double    = UpperCapHeight / TorsoShape.CapRadius
  val UpperLength: Double    = (UpperTop - UpperBottom) / UpperScaleY - 2 * TorsoShape.CapRadius
  val UpperCenterY: Double   = (UpperBottom + UpperTop) / 2

  /** Half width factor of the upper torso at height y above the pelvis (1 in the straight middle, 0 at the ends). */
  def upperWidthFactor(y: Double): Double =
    val lo = UpperBottom + UpperCapHeight; val hi = UpperTop - UpperCapHeight
    val e  = if y < lo then (lo - y) / UpperCapHeight else if y > hi then (y - hi) / UpperCapHeight else 0.0
    math.sqrt(math.max(0.0, 1 - e * e))

  /** The old single torso capsule (0.03 .. 0.63 above the pelvis), for comparison. */
  val OldTorsoBottom: Double = TorsoShape.AxisBottom - TorsoShape.CapRadius
  val OldTorsoTop: Double    = TorsoShape.AxisTop + TorsoShape.CapRadius

  /** The neck: a cylinder from inside the upper torso up into the head. */
  val NeckRadius: Double = 0.045
  val NeckBottom: Double = UpperTop - 0.03
  val NeckTop: Double    = HeadY - HeadRadius + 0.03
  val NeckCenterY: Double = (NeckBottom + NeckTop) / 2
  val NeckLength: Double  = NeckTop - NeckBottom

  /** The pivot of the upper torso joint: the belly centre. */
  val Pivot: Vec3 = Vec3(0, BellyCenterY, 0)

  /** A point of the upper body (upper torso, shoulders, neck, head) tilted forward (+) / back (-) by tilt radians about
    * the belly centre (rotation about the dancer's x axis; forward = the top moves to +z).
    */
  def tilted(p: Vec3, tilt: Double): Vec3 =
    if tilt == 0.0 then p
    else
      val d = p - Pivot
      val c = math.cos(tilt); val s = math.sin(tilt)
      Pivot + Vec3(d.x, d.y * c - d.z * s, d.y * s + d.z * c)

  def upperCenter(tilt: Double = 0.0): Vec3 = tilted(Vec3(0, UpperCenterY, 0), tilt)
  def neckCenter(tilt: Double = 0.0): Vec3  = tilted(Vec3(0, NeckCenterY, 0), tilt)
  def head(tilt: Double = 0.0): Vec3        = tilted(Vec3(0, HeadY, 0), tilt)
  def shoulder(lateralSign: Double, tilt: Double = 0.0): Vec3 =
    tilted(Vec3(lateralSign * ArmProportions.ShoulderHalfWidth, ShoulderHeight, 0), tilt)

  /** The mannequin's joint offsets relative to the upper torso joint (which sits at the belly centre). */
  def relative(y: Double): Double = y - BellyCenterY
