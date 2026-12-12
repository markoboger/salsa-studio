package salsa.engine

import salsa.dsl.{BodyPart, Hand}

/** Body-local anchors for hand contacts. Offsets are dancer-local (x = left, y = up, z = forward) and relative
  * to the pelvis, so they follow the dancer's weight shift; torso lean is not modelled yet.
  * Hand-to-hand holds have no fixed anchor (the hands meet somewhere between the shoulders, see HoldSolver).
  */
object BodyAnchors:
  import ArmProportions.*

  def shoulderOffset(side: Hand): Vec3 = Vec3(side.lateralSign * ShoulderHalfWidth, ShoulderHeight, 0)

  /** Offset of a contact point from the pelvis. */
  def contactOffset(part: BodyPart): Vec3 = contactOffset(part, TorsoShape.Leader)

  /** As contactOffset, but the contacts on the back (Back, ShoulderBlade) lie ON the surface of the dancer's torso
    * (TorsoShape: oval since Marko's decision of 2026-12-12; before, the torso was round with radius 0.15 and the
    * contacts were at z = -0.15). The hand point is the palm, which the model puts on the surface without an extra
    * thickness offset, as before.
    */
  def contactOffset(part: BodyPart, shape: TorsoShape): Vec3 = part match
    case BodyPart.Back        => Vec3(0, 0.45, backSurfaceZ(shape, 0.0, 0.45))
    case BodyPart.Shoulder(s)      => Vec3(s.lateralSign * 0.18, 0.58, 0)
    case BodyPart.ShoulderBlade(s) => Vec3(s.lateralSign * 0.13, 0.53, backSurfaceZ(shape, s.lateralSign * 0.13, 0.53)) // outer part of the scapula
    case BodyPart.Waist(s)    => Vec3(s.lateralSign * 0.15, 0.10, 0)
    case BodyPart.BehindHead  => Vec3(0, 0.72, -0.11)

  def shoulderLocal(pose: DancerPose, side: Hand): Vec3 = pose.pelvis + shoulderOffset(side)

  /** High arms (closed position): the back contact moves up to the shoulder blade and the shoulder contact up
    * onto the shoulder, both at about shoulder height.
    */
  /** Closed embrace: the leader's hands rest this far below the follower's shoulder anchors. */
  val LeaderHandBelowShoulder: Double = 0.04
  /** Closed embrace: the follower's hands rest this far above the leader's shoulder anchors, on top of his arms. */
  val FollowerHandAboveShoulder: Double = 0.03

  def highLift(part: BodyPart): Double = part match
    case BodyPart.Back        => 0.07
    case BodyPart.Shoulder(_) => 0.0
    case _                    => 0.0

  /** z (dancer-local, negative = behind) of the back surface of a torso at lateral offset x and height y above the
    * pelvis: the vertical part of the capsule, or its upper / lower ellipsoidal cap.
    */
  def backSurfaceZ(shape: TorsoShape, x: Double, y: Double): Double =
    val e = if y < TorsoShape.AxisBottom then y - TorsoShape.AxisBottom else if y > TorsoShape.AxisTop then y - TorsoShape.AxisTop else 0.0
    val inside = 1.0 - (x / shape.halfWidth) * (x / shape.halfWidth) - (e / TorsoShape.CapRadius) * (e / TorsoShape.CapRadius)
    -shape.halfDepth * math.sqrt(math.max(0.0, inside))

  def local(pose: DancerPose, part: BodyPart, high: Boolean = false): Vec3 = local(pose, part, high, TorsoShape.Leader)

  def local(pose: DancerPose, part: BodyPart, high: Boolean, shape: TorsoShape): Vec3 =
    pose.pelvis + contactOffset(part, shape) + Vec3(0, if high then highLift(part) else 0.0, 0)

  /** World position of a contact point on a dancer, following the dancer's placement (anchor and yaw). */
  def world(pose: DancerPose, part: BodyPart, high: Boolean = false): Vec3 =
    world(pose, part, high, TorsoShape.Leader)

  def world(pose: DancerPose, part: BodyPart, high: Boolean, shape: TorsoShape): Vec3 =
    Vec3.toWorld(pose.placement, local(pose, part, high, shape))

  def shoulderWorld(pose: DancerPose, side: Hand): Vec3 =
    Vec3.toWorld(pose.placement, shoulderLocal(pose, side))
