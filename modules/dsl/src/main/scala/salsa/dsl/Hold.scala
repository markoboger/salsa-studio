package salsa.dsl

/** A hand of a dancer. Also used as the side of the body (left or right) for contact points. */
enum Hand:
  case Left, Right

  def other: Hand = if this == Left then Right else Left

  /** +1 for the left side, -1 for the right side (dancer-local x axis points to the dancer's left). */
  def lateralSign: Double = if this == Left then 1.0 else -1.0

  def tag: String = if this == Left then "left" else "right"

/** Left or right side of a body. */
type Side = Hand

/** Which of two crossing arms lies on top, seen from one hand's point of view. */
enum Layer:
  case Over, Under

  def opposite: Layer = if this == Over then Under else Over

/** The order of two crossed arms, named after the leader's arm that lies on top. */
enum ArmOrder:
  case LeftOver, RightOver

  /** The leader's hand whose arm is on top. */
  def top: Hand = if this == LeftOver then Hand.Left else Hand.Right

object ArmOrder:
  def withTop(hand: Hand): ArmOrder = if hand == Hand.Left then LeftOver else RightOver

/** Embrace layering of one dancer's two arms against the partner's two arms (not arms that cross each other, but
  * arms that lie one above the other). In closed position the leader's arms pass under the follower's arms on both
  * sides: LeaderArmsUnder.
  */
enum ArmStack:
  /** The leader's two arms are below the follower's two arms. */
  case LeaderArmsUnder
  /** The leader's two arms are above the follower's two arms. */
  case LeaderArmsOver

  /** Where a dancer's arms lie in this stack. */
  def layerOf(dancer: Dancer): Layer = (this, dancer) match
    case (LeaderArmsUnder, Dancer.Leader) | (LeaderArmsOver, Dancer.Follower) => Layer.Under
    case _                                                                     => Layer.Over

/** Named hand-to-hand holds, always read leader's hand first, then the follower's hand.
  * pairs lists every (leader hand, follower hand) connection the hold consists of; leader and follower are
  * the first pair. top is the leader's hand whose arm lies on top, for the crossed holds only.
  *
  * Left and Right have the same hand pairs as LeftLeft and RightRight (as specified by Marko); HandHold(l, f)
  * and the DSL (L.left holds F.left) always give the LeftLeft / RightRight values.
  */
enum HandHold(val pairs: List[(Hand, Hand)], val top: Option[Hand]):
  case Left              extends HandHold(List(Hand.Left -> Hand.Left), None)
  case Right             extends HandHold(List(Hand.Right -> Hand.Right), None)
  case RightLeft         extends HandHold(List(Hand.Right -> Hand.Left), None)
  case RightRight        extends HandHold(List(Hand.Right -> Hand.Right), None)
  case LeftLeft          extends HandHold(List(Hand.Left -> Hand.Left), None)
  case BothHands         extends HandHold(List(Hand.Left -> Hand.Right, Hand.Right -> Hand.Left), None)
  /** Crossed arms, the leader's right arm on top; the leader's right hand holds the follower's left. */
  case CrossHandsRightUp extends HandHold(List(Hand.Right -> Hand.Left, Hand.Left -> Hand.Right), Some(Hand.Right))
  /** Crossed arms, the leader's left arm on top; the leader's left hand holds the follower's right. */
  case CrossHandsLeftUp  extends HandHold(List(Hand.Left -> Hand.Right, Hand.Right -> Hand.Left), Some(Hand.Left))
  case LeftRight         extends HandHold(List(Hand.Left -> Hand.Right), None)

  /** The leader's hand (of the first pair). */
  def leader: Hand = pairs.head._1

  /** The follower's hand (of the first pair). */
  def follower: Hand = pairs.head._2

  def isCrossed: Boolean = top.isDefined

  /** Which arm is on top, for the crossed holds. */
  def order: Option[ArmOrder] = top.map(ArmOrder.withTop)

  /** Every hand this hold uses up. */
  def hands: List[HandRef] =
    pairs.flatMap((l, f) => List(HandRef(Dancer.Leader, l), HandRef(Dancer.Follower, f)))

  /** Does this hold connect at least everything the other one does? */
  def covers(other: HandHold): Boolean = other.pairs.forall(pairs.contains)

object HandHold:
  /** The single-pair hold for a leader hand and a follower hand (Left/Right are not returned, see above). */
  def apply(leader: Hand, follower: Hand): HandHold = (leader, follower) match
    case (Hand.Left, Hand.Left)   => LeftLeft
    case (Hand.Right, Hand.Right) => RightRight
    case (Hand.Right, Hand.Left)  => RightLeft
    case (Hand.Left, Hand.Right)  => LeftRight

  def unapply(h: HandHold): Option[(Hand, Hand)] = if h.pairs.size == 1 then Some(h.pairs.head) else None

/** A place on a dancer's body that a hand can touch (not the partner's hand). */
enum BodyPart:
  /** Upper back, around the shoulder blades. */
  case Back
  case Shoulder(side: Side)
  /** Shoulder blade (scapula) on the upper back, left or right. */
  case ShoulderBlade(side: Side)
  /** Waist / hip on the given side. */
  case Waist(side: Side)
  /** The back of the head, near the neck. */
  case BehindHead

  def label: String = this match
    case Back        => "back"
    case Shoulder(s)      => s.tag + "Shoulder"
    case ShoulderBlade(s) => s.tag + "ShoulderBlade"
    case Waist(s)    => s.tag + "Waist"
    case BehindHead  => "behindHead"

/** One hand of one dancer. Reads as L.left or F.right in the DSL. */
final case class HandRef(dancer: Dancer, hand: Hand):
  /** Hand-to-hand hold with the other dancer's hand: L.left holds F.right (F.right holds L.left is the same). */
  infix def holds(other: HandRef): HandHold =
    require(dancer != other.dancer, "a hand-to-hand hold needs one hand of each dancer, got " + this + " and " + other)
    if dancer == Dancer.Leader then HandHold(hand, other.hand) else HandHold(other.hand, hand)

  /** Contact with a body point: L.right on F.back */
  infix def on(target: BodyRef): Contact = Contact(this, target)

  /** Same as holds when the target is a hand. */
  infix def on(target: HandRef): HandHold = holds(target)

  override def toString: String = dancer.tag + "." + hand.tag

/** A place on a given dancer's body. Reads as F.back or L.rightShoulder in the DSL. */
final case class BodyRef(dancer: Dancer, part: BodyPart):
  override def toString: String = dancer.tag + "." + part.label

/** A hand touching a body point of a dancer. */
final case class Contact(hand: HandRef, target: BodyRef):
  def isSelfContact: Boolean = hand.dancer == target.dancer
  override def toString: String = hand.toString + " on " + target

/** Something a figure can be told to hold: a hand-to-hand hold, a body contact or a crossing order. */
type HoldItem = HandHold | Contact | ArmOrder | ArmStack

/** Everything a segment holds: named hand-to-hand holds, body contacts, and the order of crossed arms for
  * crossings that the holds themselves do not define (RightRight with LeftLeft, say).
  */
final case class Holds(
    handholds: Set[HandHold] = Set.empty,
    contacts: Set[Contact] = Set.empty,
    order: Option[ArmOrder] = None,
    /** Embrace layering: which dancer's arms lie under the other's, on both sides. */
    stack: Option[ArmStack] = None,
    /** Optional hand-plane levels of the LEADER's left and right hand; None = automatic, the height the
      * solver computes. The engine's HoldSolver moves a planed hand to the plane's height (see HoldSolver).
      */
    planes: HandPlanes = HandPlanes.Auto
):
  /** The chosen plane of a hand, if any. */
  def plane(hand: Hand): Option[HandPlane] = planes(hand)

  /** The same holds with the plane of one hand set (or cleared with None). */
  def withPlane(hand: Hand, plane: Option[HandPlane]): Holds = copy(planes = planes.updated(hand, plane))

  /** Every hand that is holding or touching something (a hand listed twice is used twice). */
  def hands: List[HandRef] =
    handholds.toList.sortBy(_.ordinal).flatMap(_.hands) ++ contacts.toList.sortBy(_.toString).map(_.hand)

  private def plain: List[(HandHold, (Hand, Hand))] =
    handholds.toList.sortBy(_.ordinal).filterNot(_.isCrossed).flatMap(h => h.pairs.map(h -> _))

  private def crossedPair(p: (Hand, Hand), rule: FollowerRule): Boolean = (p._1 == p._2) == (rule == FollowerRule.Mirror)

  /** Pairs of holds whose arms cross although neither is a declared crossed hold. Facing each other (Mirror)
    * same-side pairs cross (left-left, right-right); facing the same way (Parallel) opposite-side pairs do.
    */
  def crossings(rule: FollowerRule): List[(HandHold, HandHold)] =
    val ps = plain
    for
      (a, i) <- ps.zipWithIndex
      b      <- ps.drop(i + 1)
      if a._2._1 != b._2._1 && crossedPair(a._2, rule) && crossedPair(b._2, rule)
    yield (a._1, b._1)

  /** Which arm is on top: what a crossed hold says, otherwise the explicit order. */
  def topHand: Option[Hand] = handholds.toList.sortBy(_.ordinal).flatMap(_.top).headOption.orElse(order.map(_.top))

  /** Leader hands whose arms cross another arm. */
  def crossingLeaderHands(rule: FollowerRule): Set[Hand] =
    val declared = handholds.filter(_.isCrossed).flatMap(_.pairs.map(_._1))
    val geometric = plain.filter(a => plain.exists(b => a._2._1 != b._2._1 && crossedPair(a._2, rule) && crossedPair(b._2, rule)))
    declared ++ geometric.filter(a => crossedPair(a._2, rule)).map(_._2._1)

  /** Is the arm of this leader hand over or under the arm it crosses? None if it crosses nothing or no order is set. */
  def layer(leaderHand: Hand, rule: FollowerRule): Option[Layer] =
    if crossingLeaderHands(rule).contains(leaderHand) then
      topHand.map(t => if t == leaderHand then Layer.Over else Layer.Under)
    else None

object Holds:
  val Empty: Holds = Holds()

  def of(items: HoldItem*): Holds =
    items.foldLeft(Holds()) {
      case (h, x: HandHold) => h.copy(handholds = h.handholds + x)
      case (h, x: Contact)  => h.copy(contacts = h.contacts + x)
      case (h, x: ArmOrder) => h.copy(order = Some(x))
      case (h, x: ArmStack) => h.copy(stack = Some(x))
    }
