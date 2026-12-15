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
  * The arm chain's shoulder joints stay at ArmProportions.ShoulderHeight (0.55 m above the pelvis) and the head where it
  * was, so every solved arm and hand hold is exactly as before. Only the visible torso is lower (Marko, 2026-12-15): its
  * top lies TorsoDrop (4.5 cm) below the first two-part version (just above the shoulder joints), so the shoulder line
  * sits clearly lower and the neck between torso and head is longer. Two flat shoulder caps (ellipsoids, ShoulderCap)
  * bridge from the torso top out to the arm roots, where the upper arm's rounded end forms the deltoid, so the arms stay
  * attached. The collision capsule (TorsoShape) is unchanged (see TorsoModelSpec: it envelopes the visible upper torso;
  * the back contacts are derived from it). Pure.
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
  /** The top of the first two-part upper torso (62c394d), 3 cm above the shoulder joints, and how much lower it is now. */
  val FormerUpperTop: Double = ShoulderHeight + 0.03
  val TorsoDrop: Double      = 0.045
  val UpperTop: Double       = FormerUpperTop - TorsoDrop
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

  /** An ellipsoid (centre, semi-axes) with a first-order signed distance (exact on the surface; negative inside). */
  final case class Ellipsoid(center: Vec3, radii: Vec3):
    def signedDistance(p: Vec3): Double =
      val d = p - center
      val u = d.x / radii.x; val v = d.y / radii.y; val w = d.z / radii.z
      val f = math.sqrt(u * u + v * v + w * w)
      if f < 1e-9 then -math.min(radii.x, math.min(radii.y, radii.z))
      else
        val g = math.sqrt((u / radii.x) * (u / radii.x) + (v / radii.y) * (v / radii.y) + (w / radii.z) * (w / radii.z)) / f
        (f - 1) / g
    def top: Double = center.y + radii.y

  /** The shoulder caps: flat ellipsoids from the torso top out to the arm roots (centre CapX to the side, CapY high;
    * semi-axes CapRadiusX across, CapRadiusY up, CapDepthShare of the torso's half depth front to back).
    */
  val CapX: Double          = 0.14
  val CapY: Double          = 0.49
  val CapRadiusX: Double    = 0.075
  val CapRadiusY: Double    = 0.035
  val CapDepthShare: Double = 0.62
  def shoulderCap(shape: TorsoShape, lateralSign: Double): Ellipsoid =
    Ellipsoid(Vec3(lateralSign * CapX, CapY, 0), Vec3(CapRadiusX, CapRadiusY, shape.halfDepth * CapDepthShare))

  /** The visible shoulder line: the top of the shoulder caps. */
  val ShoulderLineY: Double = CapY + CapRadiusY

  /** The deltoid: a small sphere in the body colour around the arm root (the arm chain's shoulder joint lies inside it,
    * DeltoidDrop below and DeltoidInset inside of its centre), so the upper arm stays attached in every direction.
    */
  val DeltoidRadius: Double = 0.042
  val DeltoidDrop: Double   = 0.02
  val DeltoidInset: Double  = 0.01
  def deltoidCenter(lateralSign: Double): Vec3 =
    Vec3(lateralSign * (ArmProportions.ShoulderHalfWidth - DeltoidInset), ShoulderHeight - DeltoidDrop, 0)
  def deltoidSignedDistance(lateralSign: Double, p: Vec3): Double = (p - deltoidCenter(lateralSign)).length - DeltoidRadius

  /** Signed distance (pelvis-relative, upright) to the visible upper torso capsule with its top at top. */
  def upperSignedDistance(shape: TorsoShape, p: Vec3, top: Double = UpperTop): Double =
    val lo = UpperBottom + UpperCapHeight; val hi = top - UpperCapHeight
    val e  = if p.y < lo then p.y - lo else if p.y > hi then p.y - hi else 0.0
    Ellipsoid(Vec3(0, p.y - e, 0), Vec3(shape.halfWidth, UpperCapHeight, shape.halfDepth)).signedDistance(p)

  def bellySignedDistance(p: Vec3): Double = (p - Vec3(0, BellyCenterY, 0)).length - BellyRadius

  /** Signed distance to the whole visible torso (belly, upper torso, shoulder caps), upright, pelvis-relative. */
  def visibleSignedDistance(shape: TorsoShape, p: Vec3): Double =
    Seq(bellySignedDistance(p), upperSignedDistance(shape, p), shoulderCap(shape, 1).signedDistance(p), shoulderCap(shape, -1).signedDistance(p),
      deltoidSignedDistance(1, p), deltoidSignedDistance(-1, p)).min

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
