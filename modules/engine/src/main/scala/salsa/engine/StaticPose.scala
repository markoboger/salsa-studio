package salsa.engine

import salsa.dsl.*

/** Both dancers standing still in a position. */
final case class StaticScene(
    position: Position,
    leader: DancerPose,
    follower: DancerPose,
    /** What the chosen hand planes did to the leader's hands (empty without planes). */
    adjustments: List[PlaneAdjustment] = Nil
):
  def dancer(d: Dancer): DancerPose = if d == Dancer.Leader then leader else follower

/** A neutral standing pose for a position: both dancers at the position's placement (anchor and yaw), feet
  * together, weight centred, no step. The arms follow the position's default holds (arm IK), so a held hand
  * has an arm pose and a free hand has none. Pure.
  */
object StaticPose:
  private val solver = SimpleBodySolver()

  def of(position: Position, dancer: Dancer): DancerPose = of(position).dancer(dancer)

  def of(position: Position): StaticScene = of(position, HandPlanes.Auto)

  /** The position with the leader's hands moved to the chosen planes (HandPlanes.Auto: the plain position). */
  def of(position: Position, planes: HandPlanes): StaticScene = of(position, planes, None)

  /** As of(position, planes); in Open the arms follow the chosen hand hold (HandHoldPose), other positions are unchanged. */
  def of(position: Position, planes: HandPlanes, handHold: Option[HandHold]): StaticScene =
    val s  = unshifted(position, planes, handHold)
    val by = CoupleShift.offset(position)
    if by == Vec2.Zero then s
    else StaticScene(position, CoupleShift.shift(s.leader, by), CoupleShift.shift(s.follower, by), s.adjustments)

  /** The pose before the couple shift. */
  def unshifted(position: Position): StaticScene = unshifted(position, HandPlanes.Auto)

  /** The feet of a dancer standing in the position (before the couple shift): the start of a dance from it. */
  def footPose(position: Position, d: Dancer): FootPose =
    FootPose(
      position.placement(d),
      Vec3.floor(Timeline.home(Foot.Left) + position.footOffset(d)),
      Vec3.floor(Timeline.home(Foot.Right) + position.footOffset(d)),
      0.5,
      position.footOffset(d).x,
      position.torsoShift(d)
    )

  def unshifted(position: Position, planes: HandPlanes): StaticScene = unshifted(position, planes, None)

  /** As unshifted, but in Open with a chosen hand hold the arms follow it (HandHoldPose); other positions are unchanged. */
  def unshifted(position: Position, planes: HandPlanes, handHold: Option[HandHold]): StaticScene =
    def standing(d: Dancer) = solver.solve(footPose(position, d))
    val leader   = standing(Dancer.Leader)
    val follower = standing(Dancer.Follower)
    val arms     = HandHoldPose.armsIn(position, handHold, leader, follower, planes).getOrElse(HoldSolver.solve(position.defaults.copy(planes = HandPlanes(
      planes.left.orElse(position.defaultPlanes.left), planes.right.orElse(position.defaultPlanes.right))), position.followerRule, leader, follower, position.highArms, position.relaxedJoinedHold, position.cuddleEmbrace, position.sweetheartEmbrace, position.sieteFollowerHold, PairGeometry.of(position)))
    StaticScene(position, leader.withArms(arms.leader), follower.withArms(arms.follower), arms.adjustments)

  /** The position with chosen hand planes and heel states per foot and dancer (default: flat heels). */
  def of(position: Position, planes: HandPlanes, heels: CoupleHeels): StaticScene = of(position, planes, heels, None)

  /** As above with the chosen hand hold (arms only, Open only). */
  def of(position: Position, planes: HandPlanes, heels: CoupleHeels, handHold: Option[HandHold]): StaticScene =
    val s = of(position, planes, handHold)
    StaticScene(s.position, s.leader.copy(heels = heels.leader), s.follower.copy(heels = heels.follower), s.adjustments)
