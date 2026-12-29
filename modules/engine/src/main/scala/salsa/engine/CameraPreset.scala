package salsa.engine

import salsa.dsl.{Dancer, Placement, Vec2}

/** A camera position and the point it looks at (world, metres; y up). */
final case class CameraPose(position: Vec3, target: Vec3)

/** The camera presets of the "Ansicht" dropdown in the top bar. Free: the camera stays where the user put it. The others
  * are computed from the couple's placements on screen (pose), so they frame the couple wherever it is; the camera then
  * follows a travelling couple like every view (Main.followTravel moves camera and target with the travel).
  *
  * Top looks straight down on the floor: while the camera looks straight down (looksStraightDown, also when the user
  * orbits there) both mannequins are hidden and only the footprints show; the visible-dancers filter is not changed, so
  * leaving the top view restores it (showsMannequin).
  */
enum CameraPreset(val label: String):
  /** The free camera after a manual orbit / zoom: no radio button is selected. */
  case Free           extends CameraPreset("Free")
  case Front          extends CameraPreset("Standard")
  case Top            extends CameraPreset("Top")
  case Side           extends CameraPreset("Side")
  case BehindLeader   extends CameraPreset("Leader")
  case BehindFollower extends CameraPreset("Follower")
  /** Looks straight at the video wall, far enough away that the whole video fits the screen. */
  case Video          extends CameraPreset("Video")
  /** Looks straight at the Leaderboard whiteboard wing to the left of the video wall. */
  case Leaderboard    extends CameraPreset("Leaderboard")
  /** Looks straight at the Followerboard whiteboard wing to the right of the video wall. */
  case Followerboard  extends CameraPreset("Followerboard")

object CameraPreset:
  /** Margin around the video in the Video view (1.0 = the video touches the screen edges). */
  val VideoMargin: Double = 1.06

  /** The camera straight in front of the video wall (along its normal), looking at its centre, at the distance where
    * the whole video fits the view: vertically (fovDegrees) and horizontally (aspect = width / height of the canvas).
    */
  def videoPose(wall: VideoWallLayout, fovDegrees: Double, aspect: Double): CameraPose =
    val vHalf = math.toRadians(fovDegrees) / 2
    val hHalf = math.atan(math.tan(vHalf) * math.max(0.1, aspect))
    val dist  = VideoMargin * math.max((wall.height / 2) / math.tan(vHalf), (wall.width / 2) / math.tan(hHalf))
    val n     = wall.normal
    CameraPose(Vec3(wall.center.x + n.x * dist, wall.center.y, wall.center.z + n.z * dist), wall.center)
  /** Margin around the whiteboard in the Leaderboard view (1.0 = the board touches the screen edges). */
  val LeaderboardMargin: Double = 1.12

  /** The camera straight in front of the Leaderboard whiteboard (along its normal), looking at its centre, far enough
    * away that the whole whiteboard fits vertically and horizontally.
    */
  def leaderboardPose(board: LeaderboardLayout, fovDegrees: Double, aspect: Double): CameraPose =
    val vHalf = math.toRadians(fovDegrees) / 2
    val hHalf = math.atan(math.tan(vHalf) * math.max(0.1, aspect))
    val dist  = LeaderboardMargin * math.max((board.height / 2) / math.tan(vHalf), (board.width / 2) / math.tan(hHalf))
    val n     = board.normal
    CameraPose(Vec3(board.center.x + n.x * dist, board.center.y, board.center.z + n.z * dist), board.center)

  val Choices: Vector[CameraPreset] = values.toVector

  /** The radio buttons of the top bar, in one row (Free has none: a manual camera move deselects them all). */
  val Radios: Vector[CameraPreset] = Vector(Front, Top, Side, BehindLeader, BehindFollower, Video, Leaderboard, Followerboard)

  /** Which radio button is selected for a preset (none in the free state). */
  def selected(p: CameraPreset): Option[CameraPreset] = Some(p).filter(Radios.contains)

  def parse(s: String): Option[CameraPreset] = values.find(_.toString == s)

  /** Height of the top view camera (m) and its tiny forward offset (OrbitControls needs a direction off the pole). */
  val TopHeight: Double = 1.7
  val TopOffset: Double = 0.002
  /** The side view: distance from the couple's centre (m), camera height and look-at height. */
  val SideDistance: Double = 3.0
  val SideHeight: Double   = 1.25
  val LookHeight: Double   = 0.85
  /** The over-the-shoulder views: behind the near dancer, to the side, at about head height, looking at the partner. */
  val ShoulderBack: Double   = 2.0
  val ShoulderSide: Double   = 0.6
  val ShoulderHeight: Double = 1.95
  val PartnerLook: Double    = 0.7
  /** Within this angle (radians) of straight down the view counts as the top view (mannequins hidden). */
  val TopTilt: Double = math.toRadians(4.0)

  /** The couple's centre and axis: the midpoint of the two dancers and the unit direction from leader to follower (the
    * leader's facing when they stand on one spot); the side normal points to +z (the default camera's side).
    */
  def frame(leader: Placement, follower: Placement): (Vec2, Vec2, Vec2) =
    val c   = (leader.anchor + follower.anchor) * 0.5
    val d   = follower.anchor - leader.anchor
    val u   = if d.length > 0.05 then d * (1.0 / d.length) else Vec2(0, 1).rotated(leader.yaw)
    val n0  = u.rotated(math.Pi / 2)
    val n   = if n0.z < 0 || (math.abs(n0.z) < 1e-9 && n0.x < 0) then n0 * -1.0 else n0
    (c, u, n)

  /** The camera pose of a preset for the couple's placements (world); None for Free. */
  def pose(preset: CameraPreset, leader: Placement, follower: Placement, aspect: Double = RearAspect): Option[CameraPose] =
    val (c, u, n) = frame(leader, follower)
    def at(p: Vec2, y: Double) = Vec3(p.x, y, p.z)
    preset match
      case Free  => None
      case Front => Some(CameraPose(Vec3(c.x + 0.4, 1.9, c.z + 3.6), Vec3(c.x, 0.9, c.z)))
      case Top   => Some(CameraPose(Vec3(c.x, TopHeight, c.z + TopOffset), Vec3(c.x, 0.0, c.z)))
      case Side  => Some(CameraPose(at(c + n * SideDistance, SideHeight), at(c, LookHeight)))
      case BehindLeader   => Some(rearPose(leaderSide = true))
      case BehindFollower => Some(rearPose(leaderSide = false))
      case Video         => None // see videoPose
      case Leaderboard   => None // see leaderboardPose
      case Followerboard => None // see leaderboardPose

  /** Leader and Follower views: behind the dancer, at the same distance from the origin (3.91 m) and the same height as
    * before, rotated further around behind the dancer (Leader toward -x, Follower toward +x), looking at the couple.
    */
  val RearAspect: Double       = 1440.0 / 900.0
  val RearCameraHeight: Double = 1.16
  val RearLookHeight: Double   = 0.96
  val RearCameraX: Double      = -1.85
  val RearCameraZ: Double      = 3.45

  def rearPose(leaderSide: Boolean): CameraPose =
    val x = if leaderSide then RearCameraX else -RearCameraX
    CameraPose(Vec3(x, RearCameraHeight, RearCameraZ), Vec3(0, RearLookHeight, 0))

  /** Does the camera look (almost) straight down? */
  def looksStraightDown(position: Vec3, target: Vec3): Boolean =
    val d = target - position
    d.y < 0 && math.atan2(math.hypot(d.x, d.z), -d.y) <= TopTilt

  /** Is a mannequin drawn: the visible-dancers filter, but none in the top view (only the footprints). */
  def showsMannequin(visibility: DancerVisibility, dancer: Dancer, topDown: Boolean): Boolean =
    !topDown && visibility.shows(dancer)
