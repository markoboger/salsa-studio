package salsa.engine

/** The coordinate frame of a dancer's upper body: origin at a torso bone (Spine2 / Spine), oriented by that bone's
  * world rotation. Arm corrections are stored in this frame, so they turn and travel with the dancer.
  */
final case class DancerFrame(origin: Vec3, rotation: Quat):
  def toLocal(world: Vec3): Vec3  = rotation.conjugate.normalized.rotate(world - origin)
  def toWorld(local: Vec3): Vec3  = origin + rotation.rotate(local)
  /** A world direction / offset into the frame (no translation). */
  def dirToLocal(world: Vec3): Vec3 = rotation.conjugate.normalized.rotate(world)
  def dirToWorld(local: Vec3): Vec3 = rotation.rotate(local)

object DancerFrame:
  val World: DancerFrame = DancerFrame(Vec3.Zero, Quat.Identity)
