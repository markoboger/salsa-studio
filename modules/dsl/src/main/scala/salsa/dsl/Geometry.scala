package salsa.dsl

/** A point on the floor. In dancer-local coordinates x points to the dancer's left and z forward.
  * In world coordinates the slot line is the x axis.
  */
final case class Vec2(x: Double, z: Double):
  def +(o: Vec2): Vec2         = Vec2(x + o.x, z + o.z)
  def -(o: Vec2): Vec2         = Vec2(x - o.x, z - o.z)
  def *(k: Double): Vec2       = Vec2(x * k, z * k)
  def length: Double           = math.sqrt(x * x + z * z)
  def lerp(o: Vec2, t: Double) = Vec2(x + (o.x - x) * t, z + (o.z - z) * t)

  /** Rotates a dancer-local vector into world orientation for a dancer facing yaw
    * (yaw 0 faces +z, yaw pi/2 faces +x; same convention as Three.js Object3D.rotation.y).
    */
  def rotated(yaw: Double): Vec2 =
    val c = math.cos(yaw)
    val s = math.sin(yaw)
    Vec2(x * c + z * s, -x * s + z * c)

object Vec2:
  val Zero: Vec2 = Vec2(0, 0)

/** Where a dancer stands in a position: the anchor on the floor and the facing direction. */
final case class Placement(anchor: Vec2, yaw: Double):
  def toWorld(local: Vec2): Vec2 = anchor + local.rotated(yaw)
