package salsa.engine

import salsa.dsl.Placement

/** Where the feet are at one moment (dancer-local, y up), before the body is solved. */
final case class FootPose(placement: Placement, left: Vec3, right: Vec3, weightOnRight: Double)

final case class LegPose(hip: Vec3, knee: Vec3, ankle: Vec3)

/** Full pose of one dancer, in dancer-local coordinates (x = left, y = up, z = forward),
  * plus the placement (anchor and yaw) of the dancer's root in the world.
  */
final case class DancerPose(placement: Placement, pelvis: Vec3, leftLeg: LegPose, rightLeg: LegPose, weightOnRight: Double)

/** The seam where IK plugs in later: turns foot targets into a body pose.
  * Milestone 1 uses SimpleBodySolver; a full-body IK (hand coupling, CCD/FABRIK) replaces it later.
  */
trait BodySolver:
  def solve(feet: FootPose): DancerPose

object Proportions:
  val Thigh: Double       = 0.44
  val Shin: Double        = 0.44
  val AnkleHeight: Double = 0.07
  val PelvisHeight: Double = 0.95
  val HipHalfWidth: Double = 0.09
  val HipDrop: Double     = 0.05

/** Analytic two-bone solver (law of cosines); the knee bends towards bendDir. */
object LegSolver:
  def solve(hip: Vec3, ankle: Vec3, thigh: Double, shin: Double, bendDir: Vec3): LegPose =
    val d     = ankle - hip
    val dist  = math.max(1e-6, math.min(d.length, thigh + shin - 1e-6))
    val dir   = if d.length < 1e-9 then Vec3(0, -1, 0) else d.normalized
    val reach = hip + dir * dist
    val a     = (thigh * thigh - shin * shin + dist * dist) / (2 * dist)
    val h     = math.sqrt(math.max(0, thigh * thigh - a * a))
    val perp  = (bendDir - dir * bendDir.dot(dir)).normalized
    LegPose(hip, hip + dir * a + perp * h, reach)

/** Pelvis over the supporting foot (weight shift), slight dip with wide stance, analytic legs. */
final class SimpleBodySolver extends BodySolver:
  import Proportions.*
  def solve(feet: FootPose): DancerPose =
    val l      = feet.left.copy(y = 0)
    val r      = feet.right.copy(y = 0)
    val shift  = 0.2 + 0.6 * feet.weightOnRight
    val over   = l.lerp(r, shift)
    val stride = math.abs(l.z - r.z)
    val pelvis = Vec3(over.x * 0.5, PelvisHeight - 0.08 * stride, over.z)
    def hip(sign: Double) = pelvis + Vec3(sign * HipHalfWidth, -HipDrop, 0)
    val forward = Vec3(0, 0, 1)
    DancerPose(
      feet.placement,
      pelvis,
      LegSolver.solve(hip(1), feet.left + Vec3(0, AnkleHeight, 0), Thigh, Shin, forward),
      LegSolver.solve(hip(-1), feet.right + Vec3(0, AnkleHeight, 0), Thigh, Shin, forward),
      feet.weightOnRight
    )
