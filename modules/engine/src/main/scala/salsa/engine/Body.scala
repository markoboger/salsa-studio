package salsa.engine

import salsa.dsl.Placement

/** Where the feet are at one moment (dancer-local, y up), before the body is solved. */
/** stanceOffset: sideways shift of both feet (dancer-local x) that must not move the body, e.g. the closed leg offset. */
final case class FootPose(
    placement: Placement,
    left: Vec3,
    right: Vec3,
    weightOnRight: Double,
    stanceOffset: Double = 0.0,
    /** Sideways shift of the torso (dancer-local x), e.g. the closed torso offset; the feet stay where they are. */
    torsoShift: Double = 0.0,
    /** Dancing: hold the torso still and move only the hips (see HipMotion); false: the whole body follows the feet. */
    stillTorso: Boolean = false,
    /** Dancer-local z of the centre of the figure's rest stance (the midpoint of both feet in the rest frame): the hips'
      * forward/back motion is measured from it, so a figure whose rest stance has one foot back (the basic step: L half a
      * cell back) moves forward on 1 and back on 5 by the same amount (HipMotion.shift).
      */
    restCentreZ: Double = 0.0
)

final case class LegPose(hip: Vec3, knee: Vec3, ankle: Vec3)

/** Full pose of one dancer, in dancer-local coordinates (x = left, y = up, z = forward),
  * plus the placement (anchor and yaw) of the dancer's root in the world.
  */
final case class DancerPose(
    placement: Placement,
    /** The body reference the torso, shoulders, head and arm anchors hang from. In a plain pose it is the pelvis; while
      * dancing (FootPose.stillTorso) it is the standing pelvis plus the forward/back part of the hip offset (still
      * sideways, in rotation and in height), and the hips move relative to it.
      */
    pelvis: Vec3,
    leftLeg: LegPose,
    rightLeg: LegPose,
    weightOnRight: Double,
    /** Solved arms of held hands (dancer-local); None when that hand is free. Not rendered yet. */
    leftArm: Option[ArmPose] = None,
    rightArm: Option[ArmPose] = None,
    /** Heel state of each foot (flat on the floor or raised onto the ball); rendering only, default flat. */
    heels: FootHeels = FootHeels.Flat,
    /** Hip movement relative to pelvis (dancer-local: sideways and dip while dancing); zero in a plain pose. The legs hang from the hips. */
    hipShift: Vec3 = Vec3.Zero,
    /** Hip rotation about the vertical (radians, Three.js rotation.y); zero in a plain pose. */
    hipYaw: Double = 0.0,
    /** The heel angles while dancing (radians, 0 = flat; smooth: flat in the first half of a step, rising to 22 degrees at its
      * landing, held, then lowered on the return step; see HeelPlan). None: the angles of the heel states (heels).
      */
    heelAngles: Option[HeelAngles] = None,
    /** Sideways travel (dancer-local x) the torso reference has on top of the hips' own movement (the Cucaracha's upper-body
      * follow, see CucarachaTorso); it is already in pelvis and is taken off in hips, so the hips stay where HipMotion put
      * them and hipShift keeps meaning the hips' own offset. Zero for every other pose.
      */
    torsoSwayX: Double = 0.0,
    /** Tilt of the hips in the frontal plane (radians, Three.js rotation.z of the hips): positive lifts the dancer's left hip.
      * Zero except in the Koordination (see HipTilt). The legs' hip joints already include it.
      */
    hipRoll: Double = 0.0,
    /** Yaw of a foot relative to the body (radians, + towards the dancer's left): a pivot on the ball of the foot (Damenrechtsdrehung). */
    leftFootYaw: Double = 0.0,
    rightFootYaw: Double = 0.0,
    /** Rendering only: how far the drawn torso (belly, upper torso, head) is from the hold reference pelvis (dancer-local).
      * The hips' forward/back motion is symmetric about the rest stance centre (FootPose.restCentreZ) and the drawn torso
      * follows it, while pelvis (what the arms, hand holds and contacts hang from) keeps the former reference, so no hand
      * moves; the renderer re-solves the arms from the drawn shoulders (BodyMotion). Zero in a plain pose.
      */
    torsoOffset: Vec3 = Vec3.Zero,
    /** The hips' full offset from the standing pelvis (HipMotion.shift; rendering: the belly and head follow). */
    hipOffset: Vec3 = Vec3.Zero
):
  /** The hips (pelvis proper): where the legs hang from. */
  def hips: Vec3 = pelvis + hipShift - Vec3(torsoSwayX, 0.0, 0.0)

  /** The heel angle of a foot as drawn (radians). */
  def heelAngle(foot: salsa.dsl.Foot): Double = heelAngles.fold(FootModel.angle(heels(foot)))(_(foot))

  def withArms(arms: ArmPair): DancerPose = copy(leftArm = arms.left, rightArm = arms.right)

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

  /** Mannequin head: the spine joint sits 0.08 m above the hips, the head joint 0.62 m above the spine
    * (see salsa.web.Mannequin).
    */
  val HeadCenterAbovePelvis: Double = 0.08 + 0.62
  /** Radius of the mannequin's head sphere. */
  val HeadRadius: Double = 0.11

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

/** Pelvis over the supporting foot (weight shift), slight dip with wide stance, analytic legs.
  * With FootPose.stillTorso the torso stays still except for travelling forward/back with the hips (HipMotion).
  */
final class SimpleBodySolver extends BodySolver:
  import Proportions.*

  /** The pelvis as the plain body has it: over the supporting foot. */
  private def plainPelvis(feet: FootPose): Vec3 =
    val l      = feet.left.copy(y = 0)
    val r      = feet.right.copy(y = 0)
    val shift  = 0.2 + 0.6 * feet.weightOnRight
    val over   = l.lerp(r, shift)
    val stride = math.abs(l.z - r.z)
    Vec3((over.x - feet.stanceOffset) * 0.5 + feet.torsoShift, PelvisHeight - 0.08 * stride, over.z)

  /** The pelvis of the standing pose (feet at their home spots, weight centred): the still torso's reference. */
  private def standingPelvis(feet: FootPose): Vec3 =
    val home = feet.copy(
      left = Vec3(salsa.dsl.Timeline.HalfStance + feet.stanceOffset, 0, 0),
      right = Vec3(-salsa.dsl.Timeline.HalfStance + feet.stanceOffset, 0, 0),
      weightOnRight = 0.5
    )
    plainPelvis(home)

  def solve(feet: FootPose): DancerPose =
    val (pelvis, shift, yaw, torsoOffset, hipOffset) =
      if feet.stillTorso then
        val standing = standingPelvis(feet)
        val full     = HipMotion.shift(feet) // hips relative to the standing pelvis, symmetric about the rest stance centre
        // the hold reference keeps the former centre (the standing feet), so the arms, hands and contacts do not move
        val ref      = HipMotion.shift(feet.copy(restCentreZ = 0.0))
        val follow   = HipMotion.torsoFollow(ref)
        (standing + follow, full - follow, HipMotion.yaw(feet), HipMotion.torsoFollow(full) - follow, full)
      else (plainPelvis(feet), Vec3.Zero, 0.0, Vec3.Zero, Vec3.Zero)
    val hips = pelvis + shift
    def hip(sign: Double) = hips + HipMotion.rotated(Vec3(sign * HipHalfWidth, -HipDrop, 0), yaw)
    val forward = Vec3(0, 0, 1)
    DancerPose(
      feet.placement,
      pelvis,
      LegSolver.solve(hip(1), feet.left + Vec3(0, AnkleHeight, 0), Thigh, Shin, forward),
      LegSolver.solve(hip(-1), feet.right + Vec3(0, AnkleHeight, 0), Thigh, Shin, forward),
      feet.weightOnRight,
      hipShift = shift,
      hipYaw = yaw,
      torsoOffset = torsoOffset,
      hipOffset = hipOffset
    )
