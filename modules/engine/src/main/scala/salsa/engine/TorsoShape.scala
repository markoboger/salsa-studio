package salsa.engine

import salsa.dsl.Dancer

/** The upper body of a dancer as a solid: a vertical capsule whose cross-section is a circle (the leader) or an
  * ellipse (the follower: a woman's ribcage is wider than it is deep). The axis runs from AxisBottom to AxisTop above
  * the pelvis and the caps are half ellipsoids with the vertical semi-axis CapRadius (0.15 m), exactly the mannequin's
  * spine capsule (CapsuleGeometry(0.15, 0.3)) scaled in x and z only.
  *
  * Marko's decisions of 2026-12-12: both torsos are oval (wider side to side than front to back).
  *  - Follower: half width 0.155 m (31 cm side to side), half depth 0.105 m (21 cm front to back), ratio 1.48, as an adult
  *    woman's chest (about 28-32 cm wide, 19-23 cm deep at the chest). It was a round torso of radius 0.15 m.
  *  - Leader: half width 0.175 m (35 cm), half depth 0.115 m (23 cm), ratio 1.52, as an adult man's chest (about 32-38 cm
  *    wide, 20-25 cm deep). It was a round torso of radius 0.15 m. His shoulder joints stay at +-0.20 m, 2.5 cm outside
  *    the chest surface.
  *
  * halfWidth is along the dancer's x (left-right), halfDepth along z (front-back). Pure.
  */
final case class TorsoShape(halfWidth: Double, halfDepth: Double):
  import TorsoShape.*

  /** Signed distance (m, first-order estimate, exact on the surface) from a world point to the torso surface of a
    * dancer in this pose: negative inside. Both dancers' placements may have any heading.
    */
  def signedDistance(pose: DancerPose, world: Vec3): Double =
    val l = Vec3.toLocal(pose.placement, world) - pose.pelvis
    // the visible belly sphere (TorsoModel) bulges up to about 1.7 cm out of the capsule at the front and back: count it too
    math.min(capsuleDistance(l), TorsoModel.bellySignedDistance(l))

  /** Signed distance from a pelvis-relative, dancer-local point to the capsule alone. */
  def capsuleDistance(l: Vec3): Double =
    val e = if l.y < AxisBottom then l.y - AxisBottom else if l.y > AxisTop then l.y - AxisTop else 0.0
    val u = l.x / halfWidth
    val w = l.z / halfDepth
    val q = e / CapRadius
    val f = math.sqrt(u * u + w * w + q * q)
    if f < 1e-9 then -math.min(halfWidth, halfDepth)
    else
      val g = math.sqrt((u / halfWidth) * (u / halfWidth) + (w / halfDepth) * (w / halfDepth) + (q / CapRadius) * (q / CapRadius)) / f
      (f - 1) / g

object TorsoShape:
  /** Axis of the capsule above the pelvis (m). */
  val AxisBottom: Double = 0.18
  val AxisTop: Double    = 0.48
  /** Vertical semi-axis of the rounded ends. */
  val CapRadius: Double = 0.15

  /** Leader: oval, 0.175 m half width x 0.115 m half depth (was round, radius 0.15 m). */
  val Leader: TorsoShape = TorsoShape(0.175, 0.115)
  /** Follower: oval, 0.155 m half width x 0.105 m half depth (was round, radius 0.15 m). */
  val Follower: TorsoShape = TorsoShape(0.155, 0.105)

  def of(d: Dancer): TorsoShape = if d == Dancer.Leader then Leader else Follower
