package salsa.engine

import salsa.dsl.*

/** Arm geometry of the Shadow positions (Marko, 2026-12-12): both dancers face east on the yellow line, one directly
  * behind the other, the rear dancer's chest against the front dancer's back. The front dancer's feet stand in the grid box
  * directly in front of the rear dancer's (Position.ShadowFollowerAhead), symmetric about the yellow line.
  * Shadow Follower has the follower in front, Shadow Leader (the same with the roles swapped) the leader.
  *
  * The hand pairs are the same side, as in Sweetheart: his right hand holds her right hand, his left hand her left hand, at
  * the front dancer's sides. Differences to Sweetheart's pairs (SweetheartGeometry):
  *  - the front dancer's hands are only slightly in front of the frontal plane (the plane through the two shoulder joints):
  *    HandForward;
  *  - the reach from the front dancer's shoulder to the hand is Sweetheart's (so the elbows are bent as in Sweetheart): the
  *    hand is that far from the shoulder joint, HandForward ahead of it, the rest sideways (outwards);
  *  - height: the front dancer's shoulder height, like Sweetheart.
  * The elbow hints (world directions, see HoldSolver) come from a search (ShadowFollowerPoseSpec and ShadowLeaderPoseSpec
  * check the result). Pure.
  */
class ShadowPairGeometry(val front: Dancer) extends PairGeometry:
  /** How far in front of the front dancer's frontal plane (through her/his shoulder joints, world +x) both hands are, in metres. */
  val HandForward: Double = 0.05

  private def frontPose(leader: DancerPose, follower: DancerPose): DancerPose = if front == Dancer.Leader then leader else follower

  private def sidewards(p: DancerPose, hand: Hand): Double =
    math.signum(BodyAnchors.shoulderWorld(p, hand).z - Vec3.toWorld(p.placement, p.pelvis).z)

  /** Distance from the front dancer's shoulder joint to the hand: Sweetheart's (the same bend of the elbows). */
  def reach(p: DancerPose, hand: Hand): Double =
    SweetheartGeometry.sideHand(hand, p).distance(BodyAnchors.shoulderWorld(p, hand))

  def meeting(leaderHand: Hand, leader: DancerPose, follower: DancerPose): Vec3 =
    val p       = frontPose(leader, follower)
    val sh      = BodyAnchors.shoulderWorld(p, leaderHand)
    val r       = reach(p, leaderHand)
    val lateral = math.sqrt(r * r - HandForward * HandForward)
    Vec3(sh.x + HandForward, sh.y, sh.z + sidewards(p, leaderHand) * lateral)

  /** Elbow hints, mirror images about the yellow line (left = -z, right = +z): the front dancer's elbows hang down beside
    * her/him, the rear dancer's go down and out around the front dancer.
    */
  def poleWorld(hand: HandRef): Vec3 =
    val side = if hand.hand == Hand.Right then 1.0 else -1.0
    if hand.dancer == front then Vec3(0.0, -0.972, 0.233 * side) else Vec3(0.0, -0.90, 0.40 * side)

/** Shadow Follower: she stands in front of him. */
object ShadowFollowerGeometry extends ShadowPairGeometry(Dancer.Follower)

/** Shadow Leader: the roles swapped, he stands in front of her. */
object ShadowLeaderGeometry extends ShadowPairGeometry(Dancer.Leader)
