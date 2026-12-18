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

/** The hair of the SMPL-X Neutral models: a short haircut for the leader, long straight hair for the follower.
  * Measured on the bind pose of salsa_basic_gvhmr_smplx_clothed.glb (head vertices relative to the Head joint):
  * leader skull x -0.106..0.083, y -0.049..0.156, z -0.118..0.123; follower x -0.104..0.082, y -0.049..0.154,
  * z -0.116..0.120. The hair sits just outside the skull, leaving the face free.
  */
object HairStyle:
  val LeaderColor: Int   = 0x2a1d16 // dark brown
  val FollowerColor: Int = 0x3b2418 // dark brown, slightly warmer

  def color(d: Dancer): Int = if d == Dancer.Leader then LeaderColor else FollowerColor

  /** Short hair: a cap over the top, back and sides of the skull, with a hairline above the forehead. */
  val ShortHair: Vector[HairPiece] = Vector(
    HairPiece.Ellipsoid(Vec3(-0.011, 0.062, -0.022), Vec3(0.101, 0.100, 0.112))
  )

  /** Long straight hair: a cap like the short hair, plus straight curtains down the back and both sides to about the
    * shoulder blades.
    */
  val LongStraightHair: Vector[HairPiece] = Vector(
    HairPiece.Ellipsoid(Vec3(-0.011, 0.060, -0.020), Vec3(0.100, 0.100, 0.112)),
    HairPiece.Curtain(topY = 0.08, bottomY = -0.40, halfWidth = 0.098, thickness = 0.030, backZ = -0.112),
    HairPiece.Curtain(topY = 0.02, bottomY = -0.36, halfWidth = 0.020, thickness = 0.070, backZ = -0.045)
  )

  def pieces(d: Dancer): Vector[HairPiece] = if d == Dancer.Leader then ShortHair else LongStraightHair
