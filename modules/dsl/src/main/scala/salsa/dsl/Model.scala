package salsa.dsl

/** The two roles. In the DSL a figure is written from the leader's point of view. */
enum Dancer:
  case Leader, Follower

enum Foot:
  case Left, Right

  def other: Foot = this match
    case Left  => Right
    case Right => Left

  /** +1 for the left foot, -1 for the right foot (dancer-local x axis points to the dancer's left). */
  def lateralSign: Double = if this == Left then 1.0 else -1.0

enum Move:
  /** Step forward (break step). */
  case Forward
  /** Step back (break step). */
  case Back
  /** Step to the side, away from the body. */
  case Side
  /** Transfer the weight back onto this foot without moving it. */
  case Replace
  /** Bring the foot back next to the other one (home position). */
  case Close
  /** Step in place on the home position. */
  case InPlace

  def mirrored: Move = this match
    case Forward => Back
    case Back    => Forward
    case other   => other

/** One count of a figure: either a step or a pause. */
sealed trait Slot

final case class Step(foot: Foot, move: Move) extends Slot:
  /** The follower's answer to a leader step when the two face each other. */
  def mirrored: Step = Step(foot.other, move.mirrored)
  /** The follower's answer when both face the same way (shadow, side by side). */
  def parallel: Step = Step(foot.other, move)
  override def toString: String = s"${foot}.${move}"

case object Pause extends Slot

/** How the follower's footwork is derived from the leader's in a given position. */
enum FollowerRule:
  case Mirror, Parallel

  def apply(step: Step): Step = this match
    case Mirror   => step.mirrored
    case Parallel => step.parallel

enum Hand:
  case Left, Right

/** A hand connection: the leader's hand holds the follower's hand. */
final case class HandHold(leader: Hand, follower: Hand):
  override def toString: String = s"L.${leader} holds F.${follower}"

enum Timing:
  case On1, On2

  /** How many counts the step pattern is shifted relative to On1. */
  def offset: Int = this match
    case On1 => 0
    case On2 => 1
