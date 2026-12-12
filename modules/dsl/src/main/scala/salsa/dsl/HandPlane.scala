package salsa.dsl

/** Hand-plane levels: the named heights a hand can end at after a transition.
  * Names only; the height of each level in the 3D scene is derived from the body measures in the engine
  * (salsa.engine.HandPlaneHeights, extension `plane.height`), because dsl does not know the body dimensions.
  */
/** Declared in descending height: TopShelf, Halo, NeckShoulder, ShoulderBlade, Chest, SolarPlexus, Hip. The UI
  * dropdowns list them in this order (after "(auto)").
  */
enum HandPlane:
  /** Hand fully up, arm extended upward: shoulder height plus the full arm length. */
  case TopShelf
  /** Halo / nimbus level: just above the top of the head. */
  case Halo
  /** Neck or shoulder level: shoulder joint height. */
  case NeckShoulder
  /** Shoulder blade: the height the Closed leader's hand has on the follower's shoulder blade. */
  case ShoulderBlade
  /** Chest level: the back / chest anchor of the body, below the shoulder blade. */
  case Chest
  /** Belly / solar plexus level, used in open dance position: midway between the hip and chest planes. */
  case SolarPlexus
  /** Hip level, used for Siete (at least for one hand): the waist / hip anchor of the body. */
  case Hip

/** Optional hand-plane levels of the left and right hand. Which dancer's hands "left" and "right" mean is left
  * to the user of this type (see Holds.planes).
  */
final case class HandPlanes(left: Option[HandPlane] = None, right: Option[HandPlane] = None):
  def apply(hand: Hand): Option[HandPlane] = if hand == Hand.Left then left else right
  def updated(hand: Hand, plane: Option[HandPlane]): HandPlanes =
    if hand == Hand.Left then copy(left = plane) else copy(right = plane)
  def isAuto: Boolean = left.isEmpty && right.isEmpty

object HandPlanes:
  /** No plane chosen: every hand keeps the height the solver gives it. */
  val Auto: HandPlanes = HandPlanes()
