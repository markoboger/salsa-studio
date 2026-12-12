package salsa.engine

import salsa.dsl.*

/** Arm geometry of the Cuddle position: the dancers stand side by side, both facing east (heading +x, parallel to
  * the yellow slot line z = 0), the leader on the -z side of the line and the follower, on his right, on the +z side
  * and Position.CuddleFollowerAhead (0.12 m, half a foot) in front of him. The torsos touch (Position.CuddleHalfSpacing
  * 0.1385; both torsos are oval, see TorsoShape) and the hip boxes overlap by 2.3 cm.
  *
  *  - His left hand and her right hand are joined in front of the couple, on the yellow line, at Chest height
  *    (JoinedAhead in front of his pelvis, so that both arms pass in front of their own torso).
  *  - His right hand and her left hand meet at her outer (right) hip: HipAhead in front of her pelvis, HipToRight to
  *    the right of its centre line, at HipHandHeight. Her left arm wraps around her front to it (her forearm passes
  *    through her own belly), his right arm goes behind her back to it (his upper arm sinks into her back): both are
  *    Marko's decisions of 2026-12-12. The point and the elbow hints come from a search (CuddlePoseSpec checks them);
  *    everything else, his own torso and hip box, both heads and the joined pair's arms, stays clear.
  *
  * The elbow hints (world directions, see HoldSolver). Pure.
  */
object CuddleGeometry:
  /** World distance in front of the leader's pelvis (x) at which the joined hands meet on the yellow line. */
  val JoinedAhead: Double = 0.30

  /** Where the hip pair meets: this far in front of the follower's pelvis (world +x) and this far to the right of its
    * centre line (world +z), at this height (m). Her hip box and torso reach 0.15 / 0.155 to the right.
    */
  val HipAhead: Double       = 0.15
  val HipToRight: Double     = 0.22
  val HipHandHeight: Double = 1.08

  /** Height of the joined pair (his left and her right hand): 4 cm below the Chest plane (1.40 m), Marko 2026-12-12 18:02. */
  val JoinedHandHeight: Double = 1.36

  /** Elbow hint on the world frame for each hand: his right elbow goes back, behind her back; her left elbow goes down
    * and forward, her forearm crossing her front; the joined hands' elbows point forward and inwards, in front of their
    * own torsos.
    */
  def poleWorld(hand: HandRef): Vec3 = (hand.dancer, hand.hand) match
    case (Dancer.Leader, Hand.Right)   => Vec3(-0.770, -0.045, 0.637)
    case (Dancer.Follower, Hand.Left)  => Vec3(0.383, -0.581, -0.718)
    case (Dancer.Leader, Hand.Left)    => Vec3(0.592, -0.409, -0.694)
    case (Dancer.Follower, Hand.Right) => Vec3(0.863, -0.091, 0.497)

  private def pelvisWorld(p: DancerPose): Vec3 = Vec3.toWorld(p.placement, p.pelvis)

  /** The point where his right hand and her left hand meet (at her outer hip). */
  def hipHand(follower: DancerPose): Vec3 =
    val fp = pelvisWorld(follower)
    Vec3(fp.x + HipAhead, HipHandHeight, fp.z + HipToRight)

  /** Her left hand's target. */
  def followerHipHand(leader: DancerPose, follower: DancerPose): Vec3 = hipHand(follower)

  /** His right hand's target. */
  def leaderHipHand(leader: DancerPose, follower: DancerPose): Vec3 = hipHand(follower)

  /** Where the hands of the pair with this leader hand meet, in the world. */
  def joinedHand(leaderHand: Hand, leader: DancerPose, follower: DancerPose): Vec3 =
    if leaderHand == Hand.Left then
      val lp = pelvisWorld(leader)
      val fp = pelvisWorld(follower)
      Vec3(lp.x + JoinedAhead, JoinedHandHeight, (lp.z + fp.z) / 2)
    else hipHand(follower)
