package salsa.dsl

/** Dance positions. Each position knows where the two dancers stand, how the follower's footwork
  * relates to the leader's, and which hand holds it has by default.
  */
enum Position:
  case Closed, HalfOpen, Open, Cuddle, Sweetheart, ShadowFollower, ShadowLeader, SieteFollower, FalseSieteFollower, SieteLeader, FalseSieteLeader

  private val East = math.Pi / 2
  private val West = -math.Pi / 2

  /** Lateral offset of the follower to the leader's right in closed position, in metres. */
  /** 0.10 m: her right shoe (ankle at -0.11 + offset, half width 0.045) then clears his left shoe (inner edge
    * -0.065) by 0.01 m, and her right foot is still short of the centre between his feet (which would be 0.11).
    */
  val ClosedLegOffset: Double = 0.10

  /** HalfOpen: distance of each dancer's anchor from the centre of the slot (Closed: 0.15), in metres. The shoe
    * reaches from 0.06 m behind to 0.18 m in front of the anchor, so at 0.18 m the toes end on the grid line at x = 0
    * and the heels on the lines at x = +-0.24 (a test ties this to the shoe and grid geometry).
    */
  val HalfOpenHalfSpacing: Double = 0.18

  /** Closed: each dancer's torso shifts this far to their own left (leader: world -z, follower: world +z). */
  val ClosedTorsoShift: Double = 0.05

  /** Dancer-local sideways shift of the torso (x = left), in metres. */
  /** Closed and HalfOpen share the Closed body geometry. */
  def isClosedLike: Boolean = this == Closed || this == HalfOpen

  def torsoShift(dancer: Dancer): Double = if isClosedLike then ClosedTorsoShift else 0.0

  /** Dancer-local sideways shift of a dancer's feet (x = left). In Closed the follower's feet are shifted so that
    * her toes sit between the leader's feet: his right is her left, so the shift is towards her left (+x).
    */
  def footOffset(dancer: Dancer): Vec2 = (this, dancer) match
    case (p, Dancer.Follower) if p.isClosedLike => Vec2(ClosedLegOffset, 0)
    // Cuddle: the feet are shifted towards the yellow line (leader: dancer-local -x = world +z, follower: +x = world -z)
    case (Cuddle, Dancer.Leader)   => Vec2(-Position.CuddleFootShift, 0)
    case (Cuddle, Dancer.Follower) => Vec2(Position.CuddleFootShift, 0)
    // Sweetheart: exactly Cuddle's feet (same shift, same 5 cm foot cross)
    case (Sweetheart, d)           => Cuddle.footOffset(d)
    case _                         => Vec2.Zero

  /** Provisional placements. World x is the slot line; yaw pi/2 faces +x (east), -pi/2 faces -x (west).
    * Facing positions put the leader on the west and the follower on the east.
    */
  def placement(dancer: Dancer): Placement = (this, dancer) match
    // Closed: centres 0.30 m apart along the slot, so the upper bodies (torso depth about 0.30 m) almost touch.
    // The bodies are aligned on the slot line so the arm arrangement is mirror-symmetric; the leg offset lives in
    // the follower's foot placement (footOffset), not in the body placement.
    case (Closed, Dancer.Leader)   => Placement(Vec2(-0.15, 0), East)
    case (Closed, Dancer.Follower) => Placement(Vec2(0.15, 0), West)
    // HalfOpen: Closed's body geometry (feet, torso shift, couple shift), but the dancers stand further apart: the
    // anchors are HalfOpenHalfSpacing from the centre, so each dancer's shoes (heel to toe = one foot length) fill one
    // column of the 24 cm floor grid: the leader's from x = -0.24 to 0, the follower's from 0 to 0.24.
    case (HalfOpen, Dancer.Leader)   => Placement(Vec2(-HalfOpenHalfSpacing, 0), East)
    case (HalfOpen, Dancer.Follower) => Placement(Vec2(HalfOpenHalfSpacing, 0), West)
    // Open: mirror-symmetric about Position.OpenCentreX, anchors Position.OpenHalfSpacing from it (see there)
    case (Open, Dancer.Leader)   => Placement(Vec2(Position.OpenCentreX - Position.OpenHalfSpacing, 0), East)
    case (Open, Dancer.Follower) => Placement(Vec2(Position.OpenCentreX + Position.OpenHalfSpacing, 0), West)
    // Cuddle: side by side, both facing east (heading +x, parallel to the yellow line z = 0), the follower on the
    // leader's right (facing east, right = +z): the leader's anchor is Position.CuddleHalfSpacing on the -z side of the
    // line, the follower's on the +z side (see there)
    case (Cuddle, Dancer.Leader)   => Placement(Vec2(Position.CuddleAnchorX, -Position.CuddleHalfSpacing), East)
    case (Cuddle, Dancer.Follower) => Placement(Vec2(Position.CuddleAnchorX + Position.CuddleFollowerAhead, Position.CuddleHalfSpacing), East)
    // Sweetheart: exactly Cuddle's body placement (same spacing, same 0.12 m offset); only the hands differ
    case (Sweetheart, d) => Cuddle.placement(d)
    // both face east, one behind the other; the name says who is in front
    // Shadow Follower (Marko, 2026-12-12): both on the yellow line (z = 0, feet symmetric about it), she in the grid box
    // directly in front of him (see Position.ShadowFollowerAhead)
    case (ShadowFollower, Dancer.Leader)   => Placement(Vec2(Position.CuddleAnchorX, 0), East)
    case (ShadowFollower, Dancer.Follower) => Placement(Vec2(Position.CuddleAnchorX + Position.ShadowFollowerAhead, 0), East)
    // Shadow Leader (Marko, 2026-12-12): Shadow Follower with the roles swapped: he stands in the grid box directly in front of her
    // (it was the provisional pair of anchors (0.15, 0) / (-0.35, 0), 0.5 m apart)
    case (ShadowLeader, Dancer.Follower)   => Placement(Vec2(Position.CuddleAnchorX, 0), East)
    case (ShadowLeader, Dancer.Leader)     => Placement(Vec2(Position.CuddleAnchorX + Position.ShadowLeaderAhead, 0), East)
    // Siete (Marko, 2026-12-12): Open, then both dancers one grid cell (0.24 m) to their OWN left (dancer-local +x:
    // the leader, facing east, moves to world -z; the follower, facing west, to world +z), and the leader one more cell
    // forward (his local +z = world +x). Facing and the Open spacing are kept.
    case (SieteFollower, Dancer.Leader)   => Placement(Vec2(Position.OpenCentreX - Position.OpenHalfSpacing + Position.SieteFollowerLeaderForward, -Position.SieteFollowerLeftShift), East)
    case (SieteFollower, Dancer.Follower) => Placement(Vec2(Position.OpenCentreX + Position.OpenHalfSpacing, Position.SieteFollowerLeftShift), West)
    // False Siete Follower (Marko, 2026-12-12 18:10): the exact mirror image of Siete Follower across the yellow line
    // (world z -> -z): both dancers one cell to their own RIGHT, the leader on the +z side, the follower on the -z side
    case (FalseSieteFollower, d) => Position.acrossLine(SieteFollower.placement(d))
    // Siete Leader (Marko, 2026-12-12 18:18): Siete Follower with the roles swapped and mirrored across the cross line
    // (x = OpenCentreX, Open's centre plane): the leader takes the follower's spot and still faces +x, the follower takes
    // the leader's spot and makes the forward step. False Siete Leader is False Siete Follower treated the same way.
    case (SieteLeader, d)        => Position.acrossOpenCentre(SieteFollower.placement(d.other))
    case (FalseSieteLeader, d)   => Position.acrossOpenCentre(FalseSieteFollower.placement(d.other))

  /** Both dancers face the same way: the follower copies the leader's footwork (Parallel); otherwise the
    * dancers face each other and the follower mirrors it.
    */
  def followerRule: FollowerRule = this match
    case Cuddle | Sweetheart | ShadowFollower | ShadowLeader => FollowerRule.Parallel
    case _                                                   => FollowerRule.Mirror

  /** Named hand-to-hand holds of the position (leader's hand first).
    * Siete: leader's left holds follower's right. False siete: the other hand pair (leader's right holds
    * follower's left), as the partner is turned to the other side.
    */
  def handholds: Set[HandHold] = this match
    // symmetric closed embrace: no hand-to-hand hold, each hand rests on the partner's shoulder (see contacts)
    case Closed                                => Set.empty
    case HalfOpen                              => Set(HandHold.LeftRight)
    // Open: both hand pairs are joined (leader left - follower right, leader right - follower left)
    case Open                                  => Set(HandHold.BothHands)
    // Siete: his left hand holds her right hand (shoulder height), his right hand holds her left hand (hip level, behind her back)
    case SieteFollower                         => Set(HandHold.BothHands)
    // False Siete Follower: mirrored Siete: his right hand holds her left hand (shoulder height), his left hand holds
    // her right hand (hip level, behind her back): still both hand pairs
    case FalseSieteFollower                    => SieteFollower.handholds
    case SieteLeader | FalseSieteLeader        => SieteFollower.handholds
    case Cuddle                                => Set(HandHold.BothHands)
    // Sweetheart: both hand pairs touch at the sides of the follower: his right hand holds her right hand, his left
    // hand holds her left hand (the pairs do not cross, see engine SweetheartGeometry)
    case Sweetheart                            => Set(HandHold.LeftLeft, HandHold.RightRight)
    // Shadow Follower: same-side pairs behind/beside her: his right hand holds her right hand, his left her left
    case ShadowFollower                        => Set(HandHold.LeftLeft, HandHold.RightRight)
    // Shadow Leader: the same pairs
    case ShadowLeader                          => Set(HandHold.LeftLeft, HandHold.RightRight)

  /** Body contacts of the position: in Closed the leader's right hand rests on the follower's back and her left
    * hand on his right shoulder.
    */
  def contacts: Set[Contact] = this match
    case Closed => Set(
      // facing each other, his left side meets her right side: his left hand wraps to her right shoulder blade
      L.left on F.rightShoulderBlade, L.right on F.leftShoulderBlade,
      F.left on L.rightShoulder, F.right on L.leftShoulder
    )
    // HalfOpen: Closed, but on his left / her right side the hands hold each other instead of the shoulders
    case HalfOpen => Closed.contacts -- Set[Contact](L.left on F.rightShoulderBlade, F.right on L.leftShoulder)
    case _      => Set.empty

  /** Which arm lies on top where the holds cross (provisional: the leader's right arm over). With both dancers
    * facing the same way (Cuddle) a two-hand hold crosses the arms. Sweetheart's pairs are lateral and do not cross.
    */
  def crossingOrder: Option[ArmOrder] = this match
    case Cuddle => Some(ArmOrder.RightOver)
    case _      => None

  /** Embrace layering: in closed position the leader's arms pass under the follower's arms on both sides. */
  def armStack: Option[ArmStack] = this match
    case p if p.isClosedLike => Some(ArmStack.LeaderArmsUnder)
    case _      => None

  /** Arms held high: the joined hands and the contact points are at about shoulder height. */
  def highArms: Boolean = isClosedLike

  /** HalfOpen: the joined hands (leader's left, follower's right) meet at the Chest level, with the
    * elbows out to the side (HoldSolver.JoinedElbowPoleWorld).
    */
  def relaxedJoinedHold: Boolean = this == HalfOpen

  /** Cuddle: the embrace has its own arm geometry (engine CuddleGeometry: both hand pairs joined: his left and her right in
    * front of the couple at Chest height, his right and her left behind her back at hip level; elbow hints).
    */
  def cuddleEmbrace: Boolean = this == Cuddle

  /** Sweetheart: Cuddle's bodies and feet, but both hand pairs touch laterally at the follower's sides (engine
    * SweetheartGeometry): his right hand with her right hand at her right side, his left with her left at her left.
    */
  def sweetheartEmbrace: Boolean = this == Sweetheart

  /** Siete: its own hand geometry (engine SieteFollowerGeometry). */
  def sieteFollowerHold: Boolean = this == SieteFollower

  /** Everything the position holds by default. */
  def defaults: Holds = Holds(handholds, contacts, crossingOrder, armStack, defaultPlanes)

  /** Hand planes of the leader's hands that the position has by default (the dropdown's "(auto)"). Open: all four
    * hands meet at the Hip plane. Everything else has none.
    */
  def defaultPlanes: HandPlanes = this match
    case Open => HandPlanes(Some(HandPlane.Hip), Some(HandPlane.Hip))
    // Siete: his left hand (and her right hand) at shoulder height, his right hand (and her left hand) at hip level
    case SieteFollower => HandPlanes(Some(HandPlane.NeckShoulder), Some(HandPlane.Hip))
    // False Siete Follower: mirrored Siete, so the leader's left and right planes swap (left: Hip, right: NeckShoulder)
    case FalseSieteFollower => HandPlanes(SieteFollower.defaultPlanes.right, SieteFollower.defaultPlanes.left)
    // Siete Leader: left hand at shoulder height, right hand (behind his back) at hip level; False Siete Leader the reverse
    case SieteLeader      => SieteFollower.defaultPlanes
    case FalseSieteLeader => FalseSieteFollower.defaultPlanes
    case _    => HandPlanes.Auto

  /** Hand holds a position cannot do without. */
  def requiredHolds: Set[HandHold] = this match
    // the embrace is made of shoulder contacts, so no hand hold is required
    case Closed   => Set.empty
    case HalfOpen => Set(HandHold.LeftRight)
    case _        => Set.empty

object Position:
  /** A placement reflected across the yellow line (world z = 0): the anchor goes to -z, the facing direction is
    * mirrored (forward (sin yaw, cos yaw) -> (sin yaw, -cos yaw), so east and west stay east and west). */
  def acrossLine(p: Placement): Placement =
    val yaw = math.Pi - p.yaw
    Placement(Vec2(p.anchor.x, -p.anchor.z), if yaw > math.Pi then yaw - 2 * math.Pi else yaw)

  /** A placement reflected across Open's mirror plane x = OpenCentreX (perpendicular to the yellow line): the
    * anchor's x is mirrored, east and west swap. */
  def acrossOpenCentre(p: Placement): Placement =
    Placement(Vec2(2 * OpenCentreX - p.anchor.x, p.anchor.z), -p.yaw)

  /** Cuddle: half the distance between the dancers' anchors, in metres. The couple stands side by side, the yellow
    * slot line (world z = 0) between them: the leader's anchor at z = -0.1385, the follower's at z = +0.1385, so the
    * torso centres are CuddleTorsoDistance (0.277 m) apart. With the follower 0.12 m ahead, his oval torso (half width
    * 0.175, half depth 0.115) and her oval torso (half width 0.155, half depth 0.105; engine TorsoShape) just touch (gap
    * within 0.5 mm).
    * Marko's decisions of 2026-12-12: the torsos may touch directly and the hip boxes (CuddleHipWidth 0.30 m) may
    * intersect: they overlap by CuddleHipOverlap (2.3 cm) sideways.
    */
  val CuddleHalfSpacing: Double = 0.1385

  /** Cuddle: the follower stands this far in front of the leader (+x, the facing direction): half a foot. Her anchor,
    * feet and torso all move; the leader stays.
    */
  val CuddleFollowerAhead: Double = 0.12

  /** Cuddle: distance between the two torso centres across the yellow line (the sideways part), in metres. */
  val CuddleTorsoDistance: Double = 2 * CuddleHalfSpacing

  /** Width of a dancer's hip box (Body: 0.30 m). Hip boxes touch at a torso distance of exactly this. */
  val CuddleHipWidth: Double = 0.30

  /** Cuddle: air between the two hip boxes (sideways), in metres; negative = the boxes intersect (here by 2.3 cm). */
  val CuddleHipGap: Double = CuddleTorsoDistance - CuddleHipWidth

  /** Cuddle: how far the two hip boxes intersect sideways, in metres. */
  val CuddleHipOverlap: Double = -CuddleHipGap

  /** Cuddle: world x of both anchors (side by side). Each shoe reaches 0.06 m behind to 0.18 m ahead of the anchor,
    * so at 0.06 the shoes fill the grid column x = 0 .. 0.24 (heel on the line x = 0, toe on x = 0.24).
    */
  val CuddleAnchorX: Double = 0.06

  /** Cuddle: how far each dancer's inner ankle is across the yellow line: the leader's right ankle at z = +0.05 and
    * the follower's left ankle at z = -0.05 (their feet swap sides; the outer feet stay on their own side). The inner
    * shoes (0.09 m wide) then span z = 0.005 .. 0.095 and -0.095 .. -0.005, 1 cm apart, so they cannot overlap even
    * though the follower stands 0.12 m ahead and the shoes' lengths overlap.
    */
  val CuddleInnerAnkleCrossing: Double = 0.05

  /** Half the width of a shoe (CoupleShift.ShoeWidth / 2); a test ties the two together. */
  val ShoeHalfWidth: Double = 0.045

  /** Cuddle: how far both of a dancer's feet are shifted from under the torso towards the yellow line, so that the
    * inner ankle ends CuddleInnerAnkleCrossing across it: the anchor is CuddleHalfSpacing from the line, the inner
    * foot HalfStance (0.11) beside the anchor.
    */
  val CuddleFootShift: Double = CuddleInnerAnkleCrossing + CuddleHalfSpacing - Timeline.HalfStance

  /** Shadow Follower: how far the follower's anchor (and feet) are in front of the leader's: one grid cell (0.24 m =
    * FloorGrid.FootLength), so her shoes fill the cell directly in front of his (his heel-to-toe column x = 0 .. 0.24, hers 0.24 .. 0.48).
    */
  val ShadowFollowerAhead: Double = 0.24

  /** Shadow Leader: the same, the leader in front of the follower (the roles swapped). */
  val ShadowLeaderAhead: Double = ShadowFollowerAhead

  /** Siete: the distance each dancer moves to their own left from Open: one grid cell (0.24 m) minus half a cell
    * (0.12 m) back towards the yellow line (world z = 0), so each dancer ends 0.12 m from the line (Marko, 2026-12-12). */
  val SieteFollowerLeftShift: Double = 0.2225

  /** Siete: the distance the leader moves forward after the left shift: one grid cell (0.24 m) plus a quarter step (0.06 m). */
  val SieteFollowerLeaderForward: Double = 0.30

  /** Open: half the distance between the dancers' anchors, in metres. Each shoe reaches 0.18 m ahead of the anchor
    * (toe) and 0.06 m behind it (heel), so the toe tips are 2 * (0.30 - 0.18) = 0.24 m apart: exactly one grid
    * cell (FloorGrid.FootLength) of empty floor between the dancers' feet.
    */
  val OpenHalfSpacing: Double = 0.30

  /** Open: world x of the middle between the two dancers (the centre of the empty cell). The grid
    * (GridHelper(10.08, 42), cell 0.24) has lines at multiples of 0.24, so x = 0 is a line; centring the couple on a
    * cell centre (0.12) puts the leader's shoes in the cell [-0.24, 0], the empty cell at [0, 0.24] and the
    * follower's shoes in [0.24, 0.48]: no shoe straddles a grid line. The yellow slot line (world z = 0) runs
    * along x and lies midway between each dancer's left and right foot (feet at z = -0.11 and +0.11), on a grid line.
    */
  val OpenCentreX: Double = 0.12
