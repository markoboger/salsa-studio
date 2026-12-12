package salsa.engine

import salsa.dsl.{Placement, Vec2}

final case class Vec3(x: Double, y: Double, z: Double):
  def +(o: Vec3): Vec3         = Vec3(x + o.x, y + o.y, z + o.z)
  def -(o: Vec3): Vec3         = Vec3(x - o.x, y - o.y, z - o.z)
  def *(k: Double): Vec3       = Vec3(x * k, y * k, z * k)
  def dot(o: Vec3): Double     = x * o.x + y * o.y + z * o.z
  def length: Double           = math.sqrt(dot(this))
  def normalized: Vec3         = { val l = length; if l < 1e-12 then this else this * (1 / l) }
  def lerp(o: Vec3, t: Double) = this + (o - this) * t
  def distance(o: Vec3): Double = (this - o).length
  def cross(o: Vec3): Vec3      = Vec3(y * o.z - z * o.y, z * o.x - x * o.z, x * o.y - y * o.x)

object Vec3:
  val Zero: Vec3 = Vec3(0, 0, 0)

  /** Dancer-local point (x = left, y = up, z = forward) to world coordinates for a dancer's placement. */
  def toWorld(p: Placement, local: Vec3): Vec3 =
    val xz = Vec2(local.x, local.z).rotated(p.yaw) + p.anchor
    Vec3(xz.x, local.y, xz.z)

  /** World point to dancer-local coordinates (inverse of toWorld). */
  def toLocal(p: Placement, world: Vec3): Vec3 =
    val xz = (Vec2(world.x, world.z) - p.anchor).rotated(-p.yaw)
    Vec3(xz.x, world.y, xz.z)

  def floor(v: Vec2, y: Double = 0): Vec3 = Vec3(v.x, y, v.z)
