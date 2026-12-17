package salsa.engine

import salsa.dsl.{Dancer, Foot, Placement, Position, Timeline}

/** One dancer of the video-driven Basic Step: the captured GVHMR cycle (VideoCaptureProfile), where the dancer stands
  * (placement, Salsa Studio world) and the DSL edits: one FootOffset per count and foot, a hip offset and how much the
  * DSL's own upper body (hand holds) overrides the video's.
  */
final case class VideoDancerSteps(dancer: Dancer, skeleton: SmplxSkeleton, profile: VideoCaptureProfile,
    placement: Placement, left: Vector[FootOffset], right: Vector[FootOffset], hipOffset: Vec3 = Vec3.Zero,
    upperBodyDsl: Double = 0.0):

  private def edits(foot: Foot): Vector[FootOffset] = if foot == Foot.Left then left else right
  private def withEdits(foot: Foot, e: Vector[FootOffset]): VideoDancerSteps =
    if foot == Foot.Left then copy(left = e) else copy(right = e)
  private def checkCount(count: Int): Unit =
    require(count >= 1 && count <= VideoCaptureProfile.Counts, "count " + count + " is not 1..8")

  /** The foot placements as danced now (capture plus edits), counts 1..8, left then right per count. */
  def footPlacements: Vector[VideoFootPlacement] =
    for c <- (1 to VideoCaptureProfile.Counts).toVector; f <- Vector(Foot.Left, Foot.Right) yield footAt(c, f)

  /** One foot's placement on a count as danced now (dancer frame). */
  def footAt(count: Int, foot: Foot): VideoFootPlacement =
    checkCount(count)
    val e = edits(foot)(count - 1)
    profile.foot(count, foot).moved(e.dx, e.dz, e.dyaw)

  /** The counts on which this foot stands on the same captured spot as on count (cyclic, consecutive, within
    * VideoBasicStep.StanceTolerance): count 1's L forward is also count 2's. Editing a foot moves the whole stance.
    */
  def stanceCounts(count: Int, foot: Foot): Vector[Int] =
    checkCount(count)
    val home = profile.foot(count, foot).position
    def same(c: Int) = (profile.foot(c, foot).position - home).length <= VideoBasicStep.StanceTolerance
    def wrapC(c: Int) = ((c - 1 + 8) % 8) + 1
    val after  = Iterator.iterate(count)(c => wrapC(c + 1)).drop(1).take(7).takeWhile(same).toVector
    val before = Iterator.iterate(count)(c => wrapC(c - 1)).drop(1).take(7 - after.size).takeWhile(same).toVector
    (before.reverse ++ Vector(count) ++ after).distinct

  /** Moves a foot by (dx, dz) metres and turns it by dyaw on its whole stance (stanceCounts). */
  def moveFoot(count: Int, foot: Foot, dx: Double = 0.0, dz: Double = 0.0, dyaw: Double = 0.0): VideoDancerSteps =
    stanceCounts(count, foot).foldLeft(this)((d, c) => d.moveFootAt(c, foot, dx, dz, dyaw))

  /** Moves a foot on this count only (the foot slides there between its neighbouring counts). */
  def moveFootAt(count: Int, foot: Foot, dx: Double = 0.0, dz: Double = 0.0, dyaw: Double = 0.0): VideoDancerSteps =
    checkCount(count)
    val e = edits(foot)
    withEdits(foot, e.updated(count - 1, e(count - 1) + FootOffset(dx, dz, dyaw)))

  /** Puts a foot at (x, z) of the dancer frame with yaw (default: keep its yaw) on its whole stance. */
  def withFoot(count: Int, foot: Foot, x: Double, z: Double, yaw: Option[Double] = None): VideoDancerSteps =
    val now = footAt(count, foot)
    moveFoot(count, foot, x - now.x, z - now.z, yaw.fold(0.0)(_ - now.yaw))

  /** Puts a foot at (x, z) with yaw on this count only. */
  def withFootAt(count: Int, foot: Foot, x: Double, z: Double, yaw: Option[Double] = None): VideoDancerSteps =
    val now = footAt(count, foot)
    moveFootAt(count, foot, x - now.x, z - now.z, yaw.fold(0.0)(_ - now.yaw))

  /** Moves a foot along the dancer's facing (forward > 0) and sideways (to the left > 0) in DSL grid cells
    * (Timeline.CellSize), on its whole stance: the units of BasicStep's table.
    */
  def moveFootCells(count: Int, foot: Foot, forward: Double, left: Double = 0.0): VideoDancerSteps =
    moveFoot(count, foot, left * Timeline.CellSize, forward * Timeline.CellSize)

  def withHipOffset(offset: Vec3): VideoDancerSteps = copy(hipOffset = offset)
  def withUpperBodyDslOverride(weight: Double): VideoDancerSteps = copy(upperBodyDsl = math.max(0.0, math.min(1.0, weight)))
  def at(p: Placement): VideoDancerSteps = copy(placement = p)
  def resetEdits: VideoDancerSteps = copy(left = VideoDancerSteps.NoEdits, right = VideoDancerSteps.NoEdits, hipOffset = Vec3.Zero)
  def edited: Boolean = (left ++ right).exists(!_.isZero) || hipOffset.length > 1e-12

  /** The retargeted frame at a count position (0 = count 1, cyclic). dslPose: the DSL-driven SMPL-X pose of the same
    * moment (SmplxRetarget.retarget), blended into the upper body by upperBodyDsl.
    */
  def frame(position: Double, dslPose: Option[SmplxPose] = None): VideoDrivenFrame =
    val f = VideoDrivenRetarget.retarget(skeleton, profile, placement, position, left, right, hipOffset)
    dslPose match
      case Some(d) if upperBodyDsl > 0 => f.copy(pose = VideoDrivenRetarget.blendUpperBody(skeleton, f.pose, d, upperBodyDsl))
      case _                           => f

  /** The frame at a figure count (1.0 = count 1, 8.5 = 8-and; cyclic). */
  def frameAtCount(count: Double, dslPose: Option[SmplxPose] = None): VideoDrivenFrame = frame(count - 1.0, dslPose)

object VideoDancerSteps:
  val NoEdits: Vector[FootOffset] = Vector.fill(VideoCaptureProfile.Counts)(FootOffset.Zero)

  /** A dancer as captured (no edits), at the video's own placement. */
  def capture(dancer: Dancer): VideoDancerSteps = dancer match
    case Dancer.Leader   => VideoDancerSteps(dancer, SmplxNeutral.Leader, VideoBasicStepCapture.Leader, VideoBasicStepCapture.Leader.placement, NoEdits, NoEdits)
    case Dancer.Follower => VideoDancerSteps(dancer, SmplxNeutral.Follower, VideoBasicStepCapture.Follower, VideoBasicStepCapture.Follower.placement, NoEdits, NoEdits)

/** The Basic Step driven by the GVHMR capture video, editable in the DSL. The hips, spine, arms, legs and feet move like
  * the dancers in the video; the foot placements of counts 1..8 come from the video and can be moved (per stance or per
  * count, in metres or grid cells), and the bodies follow (VideoDrivenRetarget).
  *
  * {{{
  * val step = VideoBasicStep.default
  *   .moveLeaderFootCells(1, Foot.Left, forward = 0.5)        // count 1 (and 2): L half a cell further forward
  *   .withFollowerFoot(5, Foot.Left, x = 0.10, z = 0.30)       // her L on count 5 (and its stance) to (0.10, 0.30)
  *   .withHipOffset(Dancer.Leader, Vec3(0, -0.02, 0))          // leader 2 cm lower
  *   .inPosition(Position.Closed)                              // the studio's closed placements instead of the video's
  * val (leader, follower) = step.frames(countPosition)         // SmplxPose + placement per dancer
  * }}}
  */
final case class VideoBasicStep(leader: VideoDancerSteps, follower: VideoDancerSteps):
  def apply(d: Dancer): VideoDancerSteps = if d == Dancer.Leader then leader else follower
  def update(d: Dancer, f: VideoDancerSteps => VideoDancerSteps): VideoBasicStep =
    if d == Dancer.Leader then copy(leader = f(leader)) else copy(follower = f(follower))

  def leaderFootPlacements: Vector[VideoFootPlacement] = leader.footPlacements
  def followerFootPlacements: Vector[VideoFootPlacement] = follower.footPlacements

  def withLeaderFoot(count: Int, foot: Foot, x: Double, z: Double, yaw: Option[Double] = None): VideoBasicStep =
    copy(leader = leader.withFoot(count, foot, x, z, yaw))
  def withFollowerFoot(count: Int, foot: Foot, x: Double, z: Double, yaw: Option[Double] = None): VideoBasicStep =
    copy(follower = follower.withFoot(count, foot, x, z, yaw))
  def moveLeaderFoot(count: Int, foot: Foot, dx: Double = 0.0, dz: Double = 0.0, dyaw: Double = 0.0): VideoBasicStep =
    copy(leader = leader.moveFoot(count, foot, dx, dz, dyaw))
  def moveFollowerFoot(count: Int, foot: Foot, dx: Double = 0.0, dz: Double = 0.0, dyaw: Double = 0.0): VideoBasicStep =
    copy(follower = follower.moveFoot(count, foot, dx, dz, dyaw))
  def moveLeaderFootCells(count: Int, foot: Foot, forward: Double, left: Double = 0.0): VideoBasicStep =
    copy(leader = leader.moveFootCells(count, foot, forward, left))
  def moveFollowerFootCells(count: Int, foot: Foot, forward: Double, left: Double = 0.0): VideoBasicStep =
    copy(follower = follower.moveFootCells(count, foot, forward, left))

  /** Several edits at once: (dancer, count, foot, offset), each on its foot's whole stance. */
  def withFootOverrides(edits: (Dancer, Int, Foot, FootOffset)*): VideoBasicStep =
    edits.foldLeft(this) { case (s, (d, c, f, o)) => s.update(d, _.moveFoot(c, f, o.dx, o.dz, o.dyaw)) }

  def withHipOffset(d: Dancer, offset: Vec3): VideoBasicStep = update(d, _.withHipOffset(offset))
  def withUpperBodyDslOverride(d: Dancer, weight: Double): VideoBasicStep = update(d, _.withUpperBodyDslOverride(weight))
  def withUpperBodyDslOverride(weight: Double): VideoBasicStep =
    copy(leader = leader.withUpperBodyDslOverride(weight), follower = follower.withUpperBodyDslOverride(weight))

  /** Both dancers at explicit placements (Salsa Studio world). */
  def at(leaderPlacement: Placement, followerPlacement: Placement): VideoBasicStep =
    copy(leader = leader.at(leaderPlacement), follower = follower.at(followerPlacement))
  /** Both dancers at a DSL position's placements (e.g. Position.Closed) instead of where they stood in the video. */
  def inPosition(p: Position): VideoBasicStep = at(p.placement(Dancer.Leader), p.placement(Dancer.Follower))

  /** Both dancers' frames at a count position (0 = count 1, cyclic). */
  def frames(position: Double, dsl: Option[(SmplxPose, SmplxPose)] = None): (VideoDrivenFrame, VideoDrivenFrame) =
    (leader.frame(position, dsl.map(_._1)), follower.frame(position, dsl.map(_._2)))

object VideoBasicStep:
  /** How close (m) a foot's captured placements on neighbouring counts must be to count as one stance. */
  val StanceTolerance: Double = 0.06

  /** Both dancers exactly as captured, at the video's placements. */
  val default: VideoBasicStep = VideoBasicStep(VideoDancerSteps.capture(Dancer.Leader), VideoDancerSteps.capture(Dancer.Follower))

  /** The captured foot placements, counts 1..8 (left then right per count, dancer frame). */
  def leaderFootPlacements: Vector[VideoFootPlacement] = default.leaderFootPlacements
  def followerFootPlacements: Vector[VideoFootPlacement] = default.followerFootPlacements

  def withLeaderFoot(count: Int, foot: Foot, x: Double, z: Double, yaw: Option[Double] = None): VideoBasicStep =
    default.withLeaderFoot(count, foot, x, z, yaw)
  def withFollowerFoot(count: Int, foot: Foot, x: Double, z: Double, yaw: Option[Double] = None): VideoBasicStep =
    default.withFollowerFoot(count, foot, x, z, yaw)
  def withFootOverrides(edits: (Dancer, Int, Foot, FootOffset)*): VideoBasicStep = default.withFootOverrides(edits*)

  /** The cycle's count position of a time in the capture video (seconds): 0 at the first count 1. */
  def positionAtVideoSeconds(t: Double): Double =
    (t - VideoBasicStepCapture.CountOneSeconds) / VideoBasicStepCapture.SecondsPerCount
