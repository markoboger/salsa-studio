package salsa.dsl

/** Leader-side hand, for the hold syntax: L.left holds F.right */
final case class LeaderHand(hand: Hand):
  infix def holds(f: FollowerHand): HandHold = HandHold(hand, f.hand)

final case class FollowerHand(hand: Hand)

object L:
  val left: LeaderHand  = LeaderHand(Hand.Left)
  val right: LeaderHand = LeaderHand(Hand.Right)

object F:
  val left: FollowerHand  = FollowerHand(Hand.Left)
  val right: FollowerHand = FollowerHand(Hand.Right)

/** Left foot, written from the leader's point of view. */
val LF: Foot = Foot.Left

/** Right foot, written from the leader's point of view. */
val RF: Foot = Foot.Right

/** No step on this count (e.g. counts 4 and 8 in On1). */
val pause: Slot = Pause

extension (foot: Foot)
  def forward: Step = Step(foot, Move.Forward)
  def back: Step    = Step(foot, Move.Back)
  def side: Step    = Step(foot, Move.Side)
  def replace: Step = Step(foot, Move.Replace)
  def close: Step   = Step(foot, Move.Close)
  def inPlace: Step = Step(foot, Move.InPlace)

/** Defines a figure from the leader's footwork, one slot per count.
  * Without explicit holds the position's default holds are used.
  * {{{
  * figure("front basic", Position.Closed)(LF.forward, RF.replace, LF.close, pause)
  * }}}
  */
def figure(name: String, position: Position, holds: HandHold*)(slots: Slot*): Figure =
  val hs = if holds.isEmpty then position.defaultHolds else holds.toSet
  Figure(name, Vector(Segment(position, hs, slots.toVector)))
