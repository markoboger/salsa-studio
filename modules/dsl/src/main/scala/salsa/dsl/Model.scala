package salsa.dsl

/** The two roles. In the DSL a figure is written from the leader's point of view. */
enum Dancer:
  case Leader, Follower

  def other: Dancer = if this == Leader then Follower else Leader

  /** Short tag used in the DSL and in messages: L or F. */
  def tag: String = if this == Leader then "L" else "F"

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
  /** Step n grid cells forward (n > 0) or backward (n < 0) along the dancer's own facing, measured from where the
    * foot is NOW (its previous position), so consecutive steps add up. One cell = Timeline.CellSize.
    */
  case Cells(n: Double)
  /** Step n grid cells sideways, away from the body, measured from the foot's HOME spot (not from where it is now);
    * the follower's mirror is automatic (the opposite foot goes to her own other side). One cell = Timeline.CellSize.
    */
  case SideCells(n: Double)
  /** Weight shift (rock): the weight goes onto this foot; no foot moves.
    */
  case Rock
  /** Bring this foot back to its start spot (home), wherever it is. */
  case Home
  /** Bring both feet back to their start spots (home); the weight goes onto this foot. */
  case BothHome

  /** A step forward along the dancer's facing: a forward break or a positive number of cells. */
  def isForward: Boolean = this match
    case Forward  => true
    case Cells(n) => n > 0
    case _        => false

  def mirrored: Move = this match
    case Forward  => Back
    case Back     => Forward
    case Cells(n) => Cells(-n)
    case other    => other

/** Which part of the foot touches the floor on a step (footprints; additive, default Whole).
  *  - Whole: the whole foot (heel and sole), a plain step ("Step").
  *  - Ball: only the ball of the foot ("Tap").
  *  - Toe: only the tip of the toes ("Tipp").
  * An annotation for display (footprints) only: the weight transfer, heels and foot waves of a step do not depend on it.
  */
enum FootContact:
  case Whole, Ball, Toe

/** One count of a figure: either a step or a pause. */
sealed trait Slot

/** exception: this footstep is an explicit exception to the default salsa footstep rule (FootstepRule: odd-numbered
  * footsteps Leader left / Follower right, even-numbered ones reversed). false by default; the DSL modifier `asException` marks a footstep, e.g. `RF.cells(1).asException`.
  */
final case class Step(foot: Foot, move: Move, exception: Boolean = false) extends Slot:
  /** The follower's answer to a leader step when the two face each other. */
  def mirrored: Step = Step(foot.other, move.mirrored, exception)
  /** The follower's answer when both face the same way (shadow, side by side). */
  def parallel: Step = Step(foot.other, move, exception)
  /** This footstep marked as an exception to the default footstep rule (fluent DSL modifier). */
  def asException: Step = copy(exception = true)
  override def toString: String = s"${foot}.${move}" + (if exception then " (exception)" else "")

object Step:
  /** Keeps Step(foot, move) available next to the generated three-argument constructor. */
  def apply(foot: Foot, move: Move): Step = new Step(foot, move)

  /** Keeps the two-part pattern `case Step(foot, move)` working. */
  def unapply(step: Step): (Foot, Move) = (step.foot, step.move)

case object Pause extends Slot

/** How the follower's footwork is derived from the leader's in a given position. */
enum FollowerRule:
  case Mirror, Parallel

  def apply(step: Step): Step = this match
    case Mirror   => step.mirrored
    case Parallel => step.parallel

enum Timing:
  case On1, On2

  /** How many counts the step pattern is shifted relative to On1. */
  def offset: Int = this match
    case On1 => 0
    case On2 => 1
