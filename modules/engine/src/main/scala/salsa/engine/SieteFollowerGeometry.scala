package salsa.engine

import salsa.dsl.*

/** Arm geometry of the Siete position (Marko, 2026-12-12): Open, then both dancers one grid cell to their own left and
  * the leader one more cell forward (see Position.SieteFollower). The hand pairs:
  *  - His left hand and her right hand meet at shoulder height (HandPlane.NeckShoulder, 1.50 m), on the line from his
  *    left shoulder to her right shoulder, ShoulderReach from his left shoulder, so that his left arm is nearly
  *    straight (later decision of 2026-12-12).
  *  - His right hand and her left hand meet at hip level (HandPlane.Hip, 1.05 m) on her right hip, just behind her
  *    torso centre: her left hand rests on the right side of her hip box (its right face, 0.15 m to the right of her
  *    centre line), HipBehind behind her pelvis centre. Her left arm goes behind her back to it, his right arm reaches
  *    to it from his side.
  * Pure.
  */
object SieteFollowerGeometry:
  /** How far behind her pelvis centre (along her back direction, world +x) the hip pair meets, m. */
  val HipBehind: Double = 0.128
  /** The right face of her hip box: 0.15 m to her right of her centre line (world -z, she faces west). */
  val HipToRight: Double = 0.15

  private def pelvisWorld(p: DancerPose): Vec3 = Vec3.toWorld(p.placement, p.pelvis)

  /** Where his right hand and her left hand meet: on her right hip, behind her torso centre. */
  def hipHand(follower: DancerPose): Vec3 =
    val fp = pelvisWorld(follower)
    Vec3(fp.x + HipBehind, HandPlane.Hip.height, fp.z - HipToRight)

  /** How far in front of his left shoulder (world +x, he faces east) the shoulder pair meets, m. It was 0.485
    * (his left elbow about 100 degrees); Marko's correction of 2026-12-12 18:01 brings his left hand closer to him,
    * to 0.325 m (about 30 to 35 cm), which bends his left elbow to about 61 degrees. At 18:08 he asked for it closer
    * again: 0.27 m, so the meeting point (x = 0.39) is 3 cm past her shoulder plane (x = 0.42, she faces west) and his
    * left elbow bends to about 49 degrees.
    */
  val ShoulderForward: Double = 0.27

  /** Where his left hand and her right hand meet: at shoulder height, directly in front of his left shoulder,
    * ShoulderForward (0.27 m) ahead of it, so that his left arm is sharply bent (about 49 degrees) and angled in. Her right hand
    * reaches it there (later decision of 2026-12-12). */
  def shoulderHand(leader: DancerPose, follower: DancerPose): Vec3 =
    val a = BodyAnchors.shoulderWorld(leader, Hand.Left)
    Vec3(a.x + ShoulderForward, HandPlane.NeckShoulder.height, a.z)

  /** The meeting point of the pair whose leader hand is leaderHand. */
  def meeting(leaderHand: Hand, leader: DancerPose, follower: DancerPose): Vec3 =
    if leaderHand == Hand.Left then shoulderHand(leader, follower) else hipHand(follower)

  /** Elbow hint on the world frame for each hand. */
  def poleWorld(hand: HandRef): Vec3 = (hand.dancer, hand.hand) match
    // his left elbow down and slightly out (his left is world -z)
    case (Dancer.Leader, Hand.Left)    => Vec3(0.0, -0.966, -0.259)
    // her right elbow straight down (Marko, 2026-12-12 18:03): her shoulder and her hand are at the same height, so the
    // vertical plane through shoulder and hand contains the downward direction, and the elbow hangs in that plane
    case (Dancer.Follower, Hand.Right) => Vec3(0.0, -1.0, 0.0)
    case (Dancer.Leader, Hand.Right)   => Vec3(0.17, -0.06, -0.98)
    case (Dancer.Follower, Hand.Left)  => Vec3(0.6, -0.5, 0.6)
