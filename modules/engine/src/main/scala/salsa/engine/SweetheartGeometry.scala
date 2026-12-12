package salsa.engine

import salsa.dsl.*

/** Arm geometry of the Sweetheart position. The bodies and feet are exactly Cuddle's (Position.Sweetheart uses the
  * placement and foot offsets of Position.Cuddle: oval torsos touching, hips overlapping 2.3 cm, the follower 0.12 m
  * ahead, the feet crossing the yellow line by 5 cm); only the hands differ: both hand pairs touch laterally at the
  * follower's sides, at her shoulder height, in front of her.
  *
  *  - His right hand and her right hand meet at her right side, his left hand and her left hand at her left side. The
  *    two points are mirror images about her centre line (world z): HandToSide (Cuddle's HipToRight, 0.22 m) to the
  *    side of her pelvis, 6.5 cm outside her torso, at the height of her shoulder joints (1.50 m), and HandAhead in
  *    front of her pelvis.
  *  - Marko's decision of 2026-12-12: both of her elbows and both of her hands are in front of her torso. Her upper
  *    arm is 0.28 m and her forearm 0.35 m up to the palm, so her elbow (the circle of elbow positions about the line
  *    shoulder-hand) is only in front of her front surface (0.105 m ahead of her pelvis) when her hand is about 0.34 m
  *    or more from her shoulder: HandAhead 0.35 puts her elbows 7 mm in front. His left arm reaches there easily. His right
  *    arm has to go around her (her torso is between his right shoulder and her right side): the further ahead the
  *    point, the deeper his upper arm sinks into her shoulder/neck region (SweetheartPoseSpec measures it: 52 mm at 0.35,
  *    Cuddle's hip point at 0.11 and 1.12 m: 3 mm). That is the conflict between "in front" and "no more clipping than
  *    Cuddle"; the solution here gives "in front" the priority.
  *
  * The elbow hints (world directions, see HoldSolver) come from a search (SweetheartPoseSpec checks the result). Pure.
  */
object SweetheartGeometry:
  /** How far in front of her pelvis (world +x) both hand pairs meet, in metres. */
  val HandAhead: Double = 0.30

  /** How far to the side of her pelvis' centre line each pair meets: Cuddle's 0.22 m (6.5 cm outside her torso). */
  val HandToSide: Double = CuddleGeometry.HipToRight

  private def pelvisWorld(p: DancerPose): Vec3 = Vec3.toWorld(p.placement, p.pelvis)

  /** Height of both pairs: her shoulder joints (the same height for both sides). */
  def handHeight(follower: DancerPose): Double = BodyAnchors.shoulderWorld(follower, Hand.Left).y

  /** Where his right hand and her right hand meet: at her right side (world +z, facing east). */
  def rightHand(follower: DancerPose): Vec3 =
    val fp = pelvisWorld(follower)
    Vec3(fp.x + HandAhead, handHeight(follower), fp.z + HandToSide)

  /** Where his left hand and her left hand meet: the mirror image of the right point about her centre line. */
  def leftHand(follower: DancerPose): Vec3 =
    val fp = pelvisWorld(follower)
    Vec3(fp.x + HandAhead, handHeight(follower), fp.z - HandToSide)

  /** The meeting point of the pair whose leader hand is leaderHand (leader and follower use the same hand). */
  def sideHand(leaderHand: Hand, follower: DancerPose): Vec3 =
    if leaderHand == Hand.Left then leftHand(follower) else rightHand(follower)

  /** Elbow hint on the world frame for each hand. Hers are mirror images: the elbow hangs down in front of her. His
    * right elbow goes up and back around her shoulder, his left one down and out in front of his own chest.
    */
  def poleWorld(hand: HandRef): Vec3 = (hand.dancer, hand.hand) match
    case (Dancer.Leader, Hand.Right)   => Vec3(-0.97, 0.21, 0.15)
    case (Dancer.Leader, Hand.Left)    => Vec3(0.49, -0.77, -0.41)
    case (Dancer.Follower, Hand.Right) => Vec3(0.0, -0.972, 0.233)
    case (Dancer.Follower, Hand.Left)  => Vec3(0.0, -0.972, -0.233)

