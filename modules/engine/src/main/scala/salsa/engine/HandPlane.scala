package salsa.engine

import salsa.dsl.{BodyPart, Hand, HandPlane}
import salsa.dsl.HandPlane.*

/** Heights of the hand-plane levels (salsa.dsl.HandPlane), as world y above the floor in metres. Every height is
  * derived from the mannequin's body measures (Proportions, ArmProportions, BodyAnchors), so it follows the body
  * if those change.
  */
object HandPlaneHeights:
  import ArmProportions.*
  import Proportions.*

  private def anchorY(part: BodyPart): Double = PelvisHeight + BodyAnchors.contactOffset(part).y

  /** Shoulder joint height above the floor. */
  val ShoulderWorldHeight: Double = PelvisHeight + ShoulderHeight
  /** Top of the head above the floor. */
  val HeadTopWorldHeight: Double = PelvisHeight + HeadCenterAbovePelvis + HeadRadius
  /** Full upward reach of the hand: shoulder plus the extended arm. */
  val MaxReachHeight: Double = ShoulderWorldHeight + Reach

  def heightOf(p: HandPlane): Double = p match
    case Hip          => anchorY(BodyPart.Waist(Hand.Left))
    case SolarPlexus  => (heightOf(Hip) + heightOf(Chest)) / 2
    case Chest        => anchorY(BodyPart.Back)
    // exactly where the Closed leader's hand rests: the (high) shoulder-blade anchor, lowered by half an arm
    // thickness (HoldSolver.LeaderHandLowering)
    case ShoulderBlade =>
      PelvisHeight + BodyAnchors.contactOffset(BodyPart.ShoulderBlade(Hand.Left)).y
        + BodyAnchors.highLift(BodyPart.ShoulderBlade(Hand.Left)) - HoldSolver.LeaderHandLowering
    case NeckShoulder => ShoulderWorldHeight
    case Halo         => HeadTopWorldHeight + ArmThickness / 2
    case TopShelf     => MaxReachHeight

  /** The levels ordered by height, lowest first (computed from the heights, independent of declaration order). */
  val byHeight: List[HandPlane] = HandPlane.values.toList.sortBy(heightOf)
  /** The levels ordered by height, highest first: the declaration order. */
  val byHeightDesc: List[HandPlane] = byHeight.reverse

  /** Label for the UI, e.g. "Chest (143.5 cm)". */
  def label(p: HandPlane): String = f"$p (${heightOf(p) * 100}%.1f cm)"

extension (p: HandPlane)
  /** World height above the floor, in metres. */
  def height: Double = HandPlaneHeights.heightOf(p)

/** Arm postures (Armhaltungen): how an arm is held relative to the partner. Together with a HandPlane a posture
  * defines an arm position (see ArmPosition).
  */
enum ArmPosture:
  /** Arm lies under the partner's arm (leader's arms in the Closed and HalfOpen embrace, ArmStack.LeaderArmsUnder;
    * the lower arm of a crossed hold).
    */
  case Under
  /** Arm lies over the partner's arm (follower's arms in the Closed and HalfOpen embrace; the upper arm of a
    * crossed hold, e.g. the right-over arms in Cuddle and Sweetheart).
    */
  case Over
  /** Bent connection frame: elbow down and out, forearm rising to the joined hands, as on the joined-hand side of
    * HalfOpen (and typically in hand-to-hand holds such as Open, Shadow and Siete).
    */
  case Frame
  /** Arm stretched out toward the partner, as the joined arms in Open. */
  case Extended
  /** Free arm hanging relaxed beside the body (any hand that holds nothing). */
  case Down

/** An arm position: a posture combined with the hand-plane level the hand ends at.
  * Named ArmPosition, not ArmPose, because salsa.engine.ArmPose already is the solved arm geometry.
  */
final case class ArmPosition(posture: ArmPosture, plane: HandPlane):
  /** World height of the hand above the floor, in metres. */
  def height: Double = plane.height
