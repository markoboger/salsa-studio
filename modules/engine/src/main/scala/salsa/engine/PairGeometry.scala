package salsa.engine

import salsa.dsl.*

/** Hand geometry of a position with its own hand pairs: where each leader hand meets its follower hand (world), and
  * the elbow hint of each arm (world direction). Used by HoldSolver for the mirrored Siete variants. Pure.
  */
trait PairGeometry:
  /** The meeting point of the pair whose leader hand is leaderHand. */
  def meeting(leaderHand: Hand, leader: DancerPose, follower: DancerPose): Vec3
  /** Elbow hint on the world frame for each hand. */
  def poleWorld(hand: HandRef): Vec3

object PairGeometry:
  /** The pair geometry of a position, if it has one (Siete Follower keeps its own path, SieteFollowerGeometry). */
  def of(position: Position): Option[PairGeometry] = position match
    case Position.FalseSieteFollower => Some(FalseSieteFollowerGeometry)
    case Position.SieteLeader        => Some(SieteLeaderGeometry)
    case Position.FalseSieteLeader   => Some(FalseSieteLeaderGeometry)
    case Position.ShadowFollower     => Some(ShadowFollowerGeometry)
    case Position.ShadowLeader       => Some(ShadowLeaderGeometry)
    case _                           => None

/** Reflections used to derive the Siete variants from Siete Follower. A reflected dancer pose keeps its own (left/right
  * symmetric) body and only gets the reflected placement, so "his left shoulder of the reflected pose" is the reflection
  * of "his right shoulder of the original pose". This holds because the shoulders, arms and hip box are symmetric about
  * the dancer's centre line and the static pelvis sits on it (tests check the resulting poses joint by joint).
  */
object PairMirror:
  /** A point reflected across the yellow line (world z = 0). */
  def acrossLine(v: Vec3): Vec3 = Vec3(v.x, v.y, -v.z)
  /** A dancer pose reflected across the yellow line (placement only). */
  def acrossLine(p: DancerPose): DancerPose = p.copy(placement = Position.acrossLine(p.placement))
  /** A point reflected across Open's mirror plane x = OpenCentreX (perpendicular to the yellow line). */
  def acrossOpenCentre(v: Vec3): Vec3 = Vec3(2 * Position.OpenCentreX - v.x, v.y, v.z)
  /** A direction reflected across that plane. */
  def acrossOpenCentreDir(v: Vec3): Vec3 = Vec3(-v.x, v.y, v.z)
  /** A dancer pose reflected across that plane (placement only: east and west swap). */
  def acrossOpenCentre(p: DancerPose): DancerPose = p.copy(placement = Position.acrossOpenCentre(p.placement))

/** False Siete Follower (Marko, 2026-12-12 18:10): the exact mirror image of Siete Follower across the yellow line.
  * His right hand and her left hand meet at shoulder height, ShoulderForward in front of his right shoulder; his left hand
  * holds her right hand on her LEFT hip behind her back. Everything is derived from SieteFollowerGeometry: reflect the
  * scene, take the Siete pair with the other leader hand, reflect the point back. Pure.
  */
object FalseSieteFollowerGeometry extends PairGeometry:
  import PairMirror.*

  def meeting(leaderHand: Hand, leader: DancerPose, follower: DancerPose): Vec3 =
    acrossLine(SieteFollowerGeometry.meeting(leaderHand.other, acrossLine(leader), acrossLine(follower)))

  def poleWorld(hand: HandRef): Vec3 =
    acrossLine(SieteFollowerGeometry.poleWorld(hand.copy(hand = hand.hand.other)))

  /** His right hand with her left hand: at shoulder height, in front of his right shoulder. */
  def shoulderHand(leader: DancerPose, follower: DancerPose): Vec3 = meeting(Hand.Right, leader, follower)
  /** His left hand with her right hand: on her left hip, behind her torso centre. */
  def hipHand(leader: DancerPose, follower: DancerPose): Vec3 = meeting(Hand.Left, leader, follower)

/** Siete Follower's geometry as a PairGeometry (SieteFollowerGeometry itself is not changed). */
private object SieteFollowerAsPair extends PairGeometry:
  def meeting(leaderHand: Hand, leader: DancerPose, follower: DancerPose): Vec3 = SieteFollowerGeometry.meeting(leaderHand, leader, follower)
  def poleWorld(hand: HandRef): Vec3 = SieteFollowerGeometry.poleWorld(hand)

/** A geometry with the roles swapped and mirrored across the cross line (x = Position.OpenCentreX, Open's centre plane):
  * the new leader is the mirror image of the base's follower, the new follower the mirror image of the base's leader.
  * A reflection swaps left and right, so the new leader's hand h is the image of the base follower's hand h.other, and
  * the base pair (leader hand lh, follower hand) becomes the pair (new leader hand lh, new follower hand): the new
  * leader hand keeps its name. Elbow hints are mirrored with the dancer and hand swapped. Nothing is added to the base.
  */
class RoleSwappedGeometry(base: PairGeometry) extends PairGeometry:
  import PairMirror.*

  def meeting(leaderHand: Hand, leader: DancerPose, follower: DancerPose): Vec3 =
    acrossOpenCentre(base.meeting(leaderHand, acrossOpenCentre(follower), acrossOpenCentre(leader)))

  def poleWorld(hand: HandRef): Vec3 =
    acrossOpenCentreDir(base.poleWorld(HandRef(hand.dancer.other, hand.hand.other)))

/** Siete Leader (Marko, 2026-12-12 18:18): Siete Follower with the roles reversed. His left hand and her right hand meet at
  * shoulder height 0.27 m in front of HER right shoulder; his right hand behind his back on his left hip, held by her left
  * hand. Derived from SieteFollowerGeometry. */
object SieteLeaderGeometry extends RoleSwappedGeometry(SieteFollowerAsPair)

/** False Siete Leader: False Siete Follower with the roles reversed (all of Siete Leader mirrored across the yellow line). */
object FalseSieteLeaderGeometry extends RoleSwappedGeometry(FalseSieteFollowerGeometry)
