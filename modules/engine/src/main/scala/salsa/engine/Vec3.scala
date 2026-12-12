package salsa.engine

import salsa.dsl.Vec2

final case class Vec3(x: Double, y: Double, z: Double):
  def +(o: Vec3): Vec3         = Vec3(x + o.x, y + o.y, z + o.z)
  def -(o: Vec3): Vec3         = Vec3(x - o.x, y - o.y, z - o.z)
  def *(k: Double): Vec3       = Vec3(x * k, y * k, z * k)
  def dot(o: Vec3): Double     = x * o.x + y * o.y + z * o.z
  def length: Double           = math.sqrt(dot(this))
  def normalized: Vec3         = { val l = length; if l < 1e-12 then this else this * (1 / l) }
  def lerp(o: Vec3, t: Double) = this + (o - this) * t
  def distance(o: Vec3): Double = (this - o).length

object Vec3:
  def floor(v: Vec2, y: Double = 0): Vec3 = Vec3(v.x, y, v.z)
