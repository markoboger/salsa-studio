package salsa.dsl

/** Hands and body points of one dancer, for the hold syntax.
  * {{{
  * L.left holds F.right          // hand to hand
  * L.right on F.back             // hand on a body point
  * F.left on L.rightShoulder     // same as F.left on L.shoulder(Hand.Right)
  * (L.right holds F.right).over  // layering for crossed arms
  * }}}
  */
class DancerSyntax(dancer: Dancer):
  val left: HandRef  = HandRef(dancer, Hand.Left)
  val right: HandRef = HandRef(dancer, Hand.Right)

  val back: BodyRef       = BodyRef(dancer, BodyPart.Back)
  val behindHead: BodyRef = BodyRef(dancer, BodyPart.BehindHead)

  def shoulder(side: Side): BodyRef = BodyRef(dancer, BodyPart.Shoulder(side))
  def waist(side: Side): BodyRef    = BodyRef(dancer, BodyPart.Waist(side))

  def shoulderBlade(side: Side): BodyRef = BodyRef(dancer, BodyPart.ShoulderBlade(side))
  def leftShoulderBlade: BodyRef  = shoulderBlade(Hand.Left)
  def rightShoulderBlade: BodyRef = shoulderBlade(Hand.Right)

  def leftShoulder: BodyRef  = shoulder(Hand.Left)
  def rightShoulder: BodyRef = shoulder(Hand.Right)
  def leftWaist: BodyRef     = waist(Hand.Left)
  def rightWaist: BodyRef    = waist(Hand.Right)

object L extends DancerSyntax(Dancer.Leader)
object F extends DancerSyntax(Dancer.Follower)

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
  /** n grid cells forward (positive) or backward (negative) from where the foot is now (relative to its previous
    * position); halves are allowed.
    */
  def cells(n: Double): Step = Step(foot, Move.Cells(n))
  /** n grid cells sideways, away from the body, measured from this foot's home spot (forward/back reset to 0). */
  def sideCells(n: Double): Step = Step(foot, Move.SideCells(n))
  /** Weight onto this foot; the other foot returns to its start spot. */
  def rock: Step = Step(foot, Move.Rock)
  /** Bring this foot back to its start spot (home). */
  def home: Step = Step(foot, Move.Home)
  /** Bring both feet back to their start spots; the weight goes onto this foot. */
  def bothHome: Step = Step(foot, Move.BothHome)

/** Defines a figure from the leader's footwork, one slot per count.
  * Without explicit holds the position's default holds are used (hand holds, contacts, crossing order).
  * {{{
  * figure("front basic", Position.Closed)(LF.forward, RF.replace, LF.close, pause)
  * }}}
  */
def figure(name: String, position: Position, holds: HoldItem*)(slots: Slot*): Figure =
  val hs = if holds.isEmpty then position.defaults else Holds.of(holds*)
  Figure(name, Vector(Segment(position, hs, slots.toVector)))
