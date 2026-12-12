package salsa.engine

import salsa.dsl.*

/** Shifts the whole couple sideways (world z) so that the yellow slot line (world z = 0) lies in the gap where the
  * couple's feet separate left from right: the middle between the two middle ankles, two feet on each side. The line stays where
  * it is; the dancers move. Relative foot and torso offsets are unchanged. Pure.
  */
object CoupleShift:
  /** Shoe of the mannequin: BoxGeometry(0.09, 0.06, 0.24) at z = 0.06 on the ankle. */
  val ShoeWidth: Double   = 0.09
  val ShoeLength: Double  = FloorGrid.FootLength
  val ShoeCenterZ: Double = 0.06
  val HeelZ: Double = ShoeCenterZ - ShoeLength / 2
  val ToeZ: Double  = ShoeCenterZ + ShoeLength / 2

  final case class Shoe(minX: Double, maxX: Double, minZ: Double, maxZ: Double)

  def shoe(pose: DancerPose, leg: LegPose): Shoe =
    val cs = for
      sx <- List(-ShoeWidth / 2, ShoeWidth / 2)
      sz <- List(HeelZ, ToeZ)
    yield Vec3.toWorld(pose.placement, Vec3(leg.ankle.x + sx, 0, leg.ankle.z + sz))
    Shoe(cs.map(_.x).min, cs.map(_.x).max, cs.map(_.z).min, cs.map(_.z).max)

  def shoes(scene: StaticScene): List[Shoe] =
    List(scene.leader, scene.follower).flatMap(p => List(shoe(p, p.leftLeg), shoe(p, p.rightLeg)))

  /** The unshifted closed pose, used to compute the shift. */
  private def unshiftedClosed: StaticScene = StaticPose.unshifted(Position.Closed)

  /** World z of the ankles of both dancers, before the shift. */
  def ankleZ(scene: StaticScene): List[Double] =
    List(scene.leader, scene.follower).flatMap(p => List(p.leftLeg, p.rightLeg).map(l => Vec3.toWorld(p.placement, l.ankle).z))

  /** Middle between the two middle ankles (second and third in z order), so two feet end up on each side. */
  def splitCenter(zs: List[Double]): Double =
    val s = zs.sorted
    (s(1) + s(2)) / 2

  /** World z offset added to both dancers. */
  lazy val closedZ: Double = -splitCenter(ankleZ(unshiftedClosed))

  def offset(position: Position): Vec2 = if position.isClosedLike then Vec2(0, closedZ) else Vec2.Zero

  def shift(pose: DancerPose, by: Vec2): DancerPose =
    pose.copy(placement = pose.placement.copy(anchor = pose.placement.anchor + by))
