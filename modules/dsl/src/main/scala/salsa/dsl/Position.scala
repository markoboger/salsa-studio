package salsa.dsl

/** Dance positions. Each position knows where the two dancers stand, how the follower's footwork
  * relates to the leader's, and which hand holds it has by default.
  */
enum Position:
  case Closed, OpenFacing, CrossHand, Shadow, SideBySide

  private val East = math.Pi / 2
  private val West = -math.Pi / 2

  def placement(dancer: Dancer): Placement = (this, dancer) match
    case (Closed, Dancer.Leader)       => Placement(Vec2(-0.38, 0), East)
    case (Closed, Dancer.Follower)     => Placement(Vec2(0.38, 0), West)
    case (OpenFacing, Dancer.Leader)   => Placement(Vec2(-0.6, 0), East)
    case (OpenFacing, Dancer.Follower) => Placement(Vec2(0.6, 0), West)
    case (CrossHand, Dancer.Leader)    => Placement(Vec2(-0.5, 0), East)
    case (CrossHand, Dancer.Follower)  => Placement(Vec2(0.5, 0), West)
    case (Shadow, Dancer.Leader)       => Placement(Vec2(-0.35, 0), East)
    case (Shadow, Dancer.Follower)     => Placement(Vec2(0.15, 0), East)
    case (SideBySide, Dancer.Leader)   => Placement(Vec2(0, -0.3), East)
    case (SideBySide, Dancer.Follower) => Placement(Vec2(0, 0.3), East)

  def followerRule: FollowerRule = this match
    case Shadow | SideBySide => FollowerRule.Parallel
    case _                   => FollowerRule.Mirror

  def defaultHolds: Set[HandHold] = this match
    case Closed     => Set(HandHold(Hand.Left, Hand.Right))
    case OpenFacing => Set(HandHold(Hand.Left, Hand.Right), HandHold(Hand.Right, Hand.Left))
    case CrossHand  => Set(HandHold(Hand.Right, Hand.Right), HandHold(Hand.Left, Hand.Left))
    case Shadow     => Set(HandHold(Hand.Left, Hand.Left), HandHold(Hand.Right, Hand.Right))
    case SideBySide => Set(HandHold(Hand.Left, Hand.Right))

  /** Holds a position cannot do without. */
  def requiredHolds: Set[HandHold] = this match
    case Closed => Set(HandHold(Hand.Left, Hand.Right))
    case _      => Set.empty
