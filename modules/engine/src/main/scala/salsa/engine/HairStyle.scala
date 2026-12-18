package salsa.engine

import salsa.dsl.Dancer

/** A piece of hair in the Head joint's frame (metres; the SMPL-X bind pose has identity joint rotations, so the frame
  * is the model's: +y up, +z towards the face, x to the model's left).
  * Ellipsoid: centre and radii. Curtain: a sheet of long hair behind the head, from topY down to bottomY, halfWidth
  * across, thickness, at z = backZ, rounded at the bottom.
  */
enum HairPiece:
  case Ellipsoid(center: Vec3, radii: Vec3)
  case Curtain(topY: Double, bottomY: Double, halfWidth: Double, thickness: Double, backZ: Double)
  /** Open shell: the part of an ellipsoid from its top down to polar angle thetaLength (radians), e.g. a short haircut. */
  case Shell(center: Vec3, radii: Vec3, thetaLength: Double, tiltX: Double = 0.0)
  /** Short tapered crop shell on an ellipsoid: from the crown down to a hairline whose polar angle varies around the head,
    * hairlineFront at the forehead (+z), hairlineSide at the temples (+-x) and hairlineBack at the nape (-z), blended
    * smoothly, so the forehead stays free, the sides taper above the ears and the back reaches the nape.
    */
  case Crop(center: Vec3, radii: Vec3, hairlineFront: Double, hairlineSide: Double, hairlineBack: Double)
  /** Low fade: a shell like Crop (same hairline parameters) with fuller hair on top (topVolume: extra thickness at the
    * crown, as a fraction of the radii, tapering to nothing at the sides), close-cropped sides and back, and a fade in
    * colour: full hair colour down to polar angle fadeStart, blending smoothly to the scalp tone (scalpColor) at the
    * lower sides and the nape. fadeStartSide / fadeStartBack: where the fade begins at the temples and at the back.
    */
  case LowFade(
      center: Vec3,
      radii: Vec3,
      hairlineFront: Double,
      hairlineSide: Double,
      hairlineBack: Double,
      fadeStartSide: Double,
      fadeStartBack: Double,
      topVolume: Double,
      scalpColor: Int
  )

/** The hair of the SMPL-X Neutral models: a short haircut for the leader, long straight hair for the follower.
  * Measured on the bind pose of salsa_basic_gvhmr_smplx_clothed.glb (head vertices relative to the Head joint):
  * leader skull x -0.106..0.083, y -0.049..0.156, z -0.118..0.123; follower x -0.104..0.082, y -0.049..0.154,
  * z -0.116..0.120. The hair sits just outside the skull, leaving the face free.
  */
object HairStyle:
  val LeaderColor: Int   = 0x2a1d16 // dark brown
  val FollowerColor: Int = 0x3b2418 // dark brown, slightly warmer

  def color(d: Dancer): Int = if d == Dancer.Leader then LeaderColor else FollowerColor

  /** Low fade haircut for the leader: fuller, slightly swept hair on top and crown, close-cropped sides and back that fade
    * gradually from the hair colour into the scalp tone low above the ears and at the nape, with a clean hairline at the
    * forehead and temples (no helmet, no bowl-cut rim).
    */
  val LowFadeHair: Vector[HairPiece] = Vector(
    HairPiece.LowFade(
      Vec3(-0.011, 0.050, -0.018), Vec3(0.096, 0.110, 0.110),
      hairlineFront = 1.04, hairlineSide = 1.62, hairlineBack = 2.12,
      fadeStartSide = 1.10, fadeStartBack = 1.22,
      topVolume = 0.05, scalpColor = 0x7a5e4c
    )
  )

  /** Hairline polar angle at azimuth phi (0 = forehead, +-pi/2 = temples, pi = nape), blended smoothly. */
  def hairlineAt(front: Double, side: Double, back: Double, phi: Double): Double =
    val cf = math.cos(phi)
    side + (if cf >= 0 then (front - side) * cf * cf else (back - side) * cf * cf)

  /** Where the fade begins (polar angle) at azimuth phi: fadeStartSide at the front and temples, fadeStartBack at the nape. */
  def fadeStartAt(fadeStartSide: Double, fadeStartBack: Double, phi: Double): Double =
    val b = math.max(0.0, -math.cos(phi))
    fadeStartSide + (fadeStartBack - fadeStartSide) * b * b

  /** Fade amount 0 (full hair colour) .. 1 (scalp tone) at polar angle theta and azimuth phi. */
  def fadeAt(f: HairPiece.LowFade, theta: Double, phi: Double): Double =
    val start = fadeStartAt(f.fadeStartSide, f.fadeStartBack, phi)
    val end   = hairlineAt(f.hairlineFront, f.hairlineSide, f.hairlineBack, phi)
    if theta <= start then 0.0
    else
      val t = math.min(1.0, (theta - start) / math.max(1e-6, end - start))
      t * t * (3 - 2 * t)

  /** Extra thickness (fraction of the radii) of the fuller top at polar angle theta: topVolume at the crown, 0 from
    * theta = TopVolumeEnd downwards, smooth in between.
    */
  val TopVolumeEnd: Double = 1.45
  def topThicknessAt(f: HairPiece.LowFade, theta: Double): Double =
    if theta >= TopVolumeEnd then 0.0
    else
      val t = theta / TopVolumeEnd
      f.topVolume * (1 - t * t * (3 - 2 * t))

  /** Long straight hair: a cap like the short hair, plus straight curtains down the back and both sides to about the
    * shoulder blades.
    */
  val LongStraightHair: Vector[HairPiece] = Vector(
    HairPiece.Ellipsoid(Vec3(-0.011, 0.060, -0.020), Vec3(0.100, 0.100, 0.112)),
    HairPiece.Curtain(topY = 0.08, bottomY = -0.40, halfWidth = 0.098, thickness = 0.030, backZ = -0.112),
    HairPiece.Curtain(topY = 0.02, bottomY = -0.36, halfWidth = 0.020, thickness = 0.070, backZ = -0.045)
  )

  def pieces(d: Dancer): Vector[HairPiece] = if d == Dancer.Leader then LowFadeHair else LongStraightHair
