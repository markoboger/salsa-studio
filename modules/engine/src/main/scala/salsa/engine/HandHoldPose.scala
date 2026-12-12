package salsa.engine

import salsa.dsl.*

/** The arms of both dancers for the chosen "Handhaltung" (hand hold) in the Open position. Pure.
  *
  * The first word of an option is the leader's hand, the second the follower's hand:
  *  - LeftRight (links-rechts): leader left + follower right; RightLeft: leader right + follower left;
  *    RightRight (rechts-rechts) and LeftLeft (links-links): the same hand of both.
  *  - BothHands (beide Hände): both pairs, leader left + follower right and leader right + follower left.
  *  - CrossHandsRightUp / CrossHandsLeftUp (über Kreuz rechts / links oben): crossed, leader right + follower right and
  *    leader left + follower left; the right (left) pair lies above the other (HoldSolver.LayerLift each way).
  *
  * The connected hands are solved by the existing HoldSolver (the holds below), so they meet exactly (hand-to-hand
  * holds, the Hip plane of the Open position; the crossed pairs at the solver's own meeting height, lower chest, with
  * the over / under lift). Every hand that holds nothing gets a relaxed target in front of the dancer's own solar plexus,
  * slightly towards its own side, and the same arm IK (ArmSolver) with its default elbow hint. Only the Open position
  * is affected; the poses (feet, hips, torso) are never changed, only the arms.
  */
object HandHoldPose:

  /** A free hand is this far to its own side of the body's mid line (m): left hand left, right hand right. */
  val FreeHandSideOffset: Double = 0.07
  /** A free hand is this far in front of the torso surface (m, hand centre). */
  val FreeHandClearance: Double = 0.12
  /** A free hand is at the solar plexus level (HandPlane.SolarPlexus). */
  val FreeHandPlane: HandPlane = HandPlane.SolarPlexus

  /** The hold of the hand-hold choice only drives the arms in these positions. */
  def applies(position: Position): Boolean = position == Position.Open

  /** The holds the choice stands for. planes: the leader's hand planes chosen in the UI; the plain holds default to the
    * Hip plane like Open, the crossed holds to none (the solver's own height, so that the over / under lift shows).
    */
  def holds(choice: HandHold, planes: HandPlanes = HandPlanes.Auto): Holds = choice match
    case HandHold.CrossHandsRightUp =>
      Holds(Set(HandHold.RightRight, HandHold.LeftLeft), Set.empty, Some(ArmOrder.RightOver), None, planes)
    case HandHold.CrossHandsLeftUp =>
      Holds(Set(HandHold.RightRight, HandHold.LeftLeft), Set.empty, Some(ArmOrder.LeftOver), None, planes)
    case h =>
      val hip = Position.Open.defaultPlanes
      Holds(Set(h), Set.empty, None, None, HandPlanes(planes.left.orElse(hip.left), planes.right.orElse(hip.right)))

  /** The hands that hold each other for the choice (the free ones are all the others). */
  def connected(choice: HandHold): Set[HandRef] = holds(choice).handholds.flatMap(_.hands)

  /** The target of a free hand, dancer-local: in front of the solar plexus, FreeHandSideOffset to the hand's own side. */
  def freeHandTarget(pose: DancerPose, dancer: Dancer, hand: Hand): Vec3 =
    pose.pelvis + Vec3(
      hand.lateralSign * FreeHandSideOffset,
      FreeHandPlane.height - Proportions.PelvisHeight,
      TorsoShape.of(dancer).halfDepth + FreeHandClearance
    )

  private def freeArm(pose: DancerPose, dancer: Dancer, hand: Hand): ArmPose =
    ArmSolver.solve(BodyAnchors.shoulderLocal(pose, hand), freeHandTarget(pose, dancer, hand), hand)

  private def complete(pair: ArmPair, pose: DancerPose, dancer: Dancer): ArmPair =
    ArmPair(
      pair.left.orElse(Some(freeArm(pose, dancer, Hand.Left))),
      pair.right.orElse(Some(freeArm(pose, dancer, Hand.Right)))
    )

  /** The arms of both dancers: the connected hands from HoldSolver, the free hands in front of the solar plexus. */
  def arms(choice: HandHold, leader: DancerPose, follower: DancerPose, planes: HandPlanes = HandPlanes.Auto): HoldArms =
    val held = HoldSolver.solve(holds(choice, planes), Position.Open.followerRule, leader, follower)
    HoldArms(complete(held.leader, leader, Dancer.Leader), complete(held.follower, follower, Dancer.Follower), held.adjustments)

  /** The world position every hand ends at (the hand point of its arm). */
  def targets(arms: HoldArms, leader: DancerPose, follower: DancerPose): Map[HandRef, Vec3] =
    (for
      (d, pose) <- List(Dancer.Leader -> leader, Dancer.Follower -> follower)
      h         <- List(Hand.Left, Hand.Right)
      a         <- arms.of(d)(h)
    yield HandRef(d, h) -> Vec3.toWorld(pose.placement, a.hand)).toMap

  /** The arms for the dropdown's choice, in the position it applies to; otherwise the position's own holds (None). */
  def armsIn(position: Position, choice: Option[HandHold], leader: DancerPose, follower: DancerPose, planes: HandPlanes = HandPlanes.Auto): Option[HoldArms] =
    choice.filter(_ => applies(position)).map(arms(_, leader, follower, planes))
