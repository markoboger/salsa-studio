package salsa.engine

/** Timing of the capture's source video against its captured clip: the clip has one key per video frame at clipFps
  * (the GVHMR clip: 340 frames at 29.97 fps, 11.3113 s), the video file has the same frames at videoFps (GVHMR's
  * input.mp4: 340 frames at 30 fps, 11.3333 s). Clip frame n is video frame n, so a clip time maps to the middle of the
  * same frame in the video (seeking to a frame's middle shows exactly that frame).
  */
final case class VideoWallTiming(clipFps: Double, videoFps: Double, frames: Int):
  require(clipFps > 0 && videoFps > 0 && frames > 0, "fps and frames must be positive")

  def videoDuration: Double = frames / videoFps

  /** The clip frame shown at a clip time (nearest key, clamped to the clip). */
  def frameAt(clipTime: Double): Int =
    if clipTime.isNaN then 0 else math.max(0, math.min(frames - 1, math.round(clipTime * clipFps).toInt))

  /** The video time that shows the clip's frame at this clip time (the middle of that video frame). */
  def videoTimeOf(clipTime: Double): Double = (frameAt(clipTime) + 0.5) / videoFps

  /** The video frame a video time shows. */
  def videoFrameAt(videoTime: Double): Int =
    if videoTime.isNaN then 0 else math.max(0, math.min(frames - 1, math.floor(videoTime * videoFps).toInt))

  /** The clip time for a procedural DSL beat on the capture's count schedule: count 1 at firstCountAt, one count every
    * secondsPerCount, the DSL's 8-count bar looping over counts 1-8 of the capture (beat b shows the video at
    * firstCountAt + (b mod 8) * secondsPerCount), so the wall dances the basic step in time behind any DSL figure.
    */
  def beatClipTime(beat: Double, firstCountAt: Double, secondsPerCount: Double): Double =
    val b = if beat.isNaN then 0.0 else ((beat % 8.0) + 8.0) % 8.0
    firstCountAt + b * secondsPerCount

  /** The clip time of a video time (the inverse mapping, on frames). */
  def clipTimeOfVideo(videoTime: Double): Double = videoFrameAt(videoTime) / clipFps

object VideoWallTiming:
  /** GVHMR's input.mp4 (projects/basic): 1280x720, 340 frames at 30 fps, for the 29.97 fps GVHMR clip. */
  val GvhmrInput: VideoWallTiming = VideoWallTiming(clipFps = 30000.0 / 1001.0, videoFps = 30.0, frames = 340)

  /** GVHMR's input.mp4 of projects/crossbody_lead: 1280x720, 379 frames at 30 fps (12.633 s), for the 29.97 fps
    * Crossbody Lead clip (12.6126 s).
    */
  val GvhmrCrossbodyLead: VideoWallTiming = VideoWallTiming(clipFps = 30000.0 / 1001.0, videoFps = 30.0, frames = 379)

  /** Source video of projects/spot_turn: 1280x720, 265 frames at 29.97 fps, for the 29.97 fps Spot Turn clip. */
  val GvhmrSpotTurn: VideoWallTiming = VideoWallTiming(clipFps = 30000.0 / 1001.0, videoFps = 30000.0 / 1001.0, frames = 265)

  /** Source video of projects/she_goes: 1280x720, 317 frames at 30 fps, for the 29.97 fps She Goes clip. */
  val GvhmrSheGoes: VideoWallTiming = VideoWallTiming(clipFps = 30000.0 / 1001.0, videoFps = 30.0, frames = 317)

  /** Source video of projects/behind_the_back: 1280x720, 362 frames at 30 fps, for the 29.97 fps Behind-the-Back clip. */
  val GvhmrBehindTheBackSpotTurn: VideoWallTiming = VideoWallTiming(clipFps = 30000.0 / 1001.0, videoFps = 30.0, frames = 362)

  /** Source video of projects/inside_turn: 1280x720, 373 frames at 29.97 fps, for the 29.97 fps Inside Turn clip. */
  val GvhmrInsideTurn: VideoWallTiming = VideoWallTiming(clipFps = 30000.0 / 1001.0, videoFps = 30000.0 / 1001.0, frames = 373)

  /** The video timing of a take. */
  def of(take: CaptureTake): VideoWallTiming = take match
    case CaptureTake.BasicStep             => GvhmrInput
    case CaptureTake.CrossbodyLead         => GvhmrCrossbodyLead
    case CaptureTake.SpotTurn              => GvhmrSpotTurn
    case CaptureTake.SheGoes               => GvhmrSheGoes
    case CaptureTake.BehindTheBackSpotTurn => GvhmrBehindTheBackSpotTurn
    case CaptureTake.InsideTurn            => GvhmrInsideTurn

/** How the browser's video element is kept on the capture clock: the video never plays by itself (no autoplay, no
  * rate fighting); every frame the target video time is computed from the clip time, and the element is sought only
  * when it shows another frame than the target and no seek is in flight. The sync error is measured in frames.
  */
object VideoWallSync:
  /** Seek when the shown video frame differs from the target frame (and the element is not already seeking). */
  def needsSeek(timing: VideoWallTiming, currentVideoTime: Double, clipTime: Double, seeking: Boolean): Boolean =
    !seeking && timing.videoFrameAt(currentVideoTime) != timing.frameAt(clipTime)

  /** |current video time - target video time| in seconds. */
  def syncError(timing: VideoWallTiming, currentVideoTime: Double, clipTime: Double): Double =
    math.abs(currentVideoTime - timing.videoTimeOf(clipTime))

  /** The shown frame is the target frame. */
  def inSync(timing: VideoWallTiming, currentVideoTime: Double, clipTime: Double): Boolean =
    timing.videoFrameAt(currentVideoTime) == timing.frameAt(clipTime)

/** The source video's audio track (the take's music, extracted from the original source video, whose timeline is the
  * capture clip's: clip frame n = source frame n at 29.97 fps, audio starting at 0) played with the wall: the audio
  * plays while the clock runs, at playbackRate = bpm / the dancers' tempo in the video (pitch preserved), and is put
  * back on the clip time whenever it drifts more than ResyncSeconds (loops, seeks, tempo changes). Tempos outside the
  * browsers' safe rate range [MinRate, MaxRate] keep the audio paused instead of stuttering.
  */
object VideoAudioSync:
  val MinRate: Double       = 0.5
  val MaxRate: Double       = 2.0
  val ResyncSeconds: Double = 0.08

  /** The audio time for a clip time (the source timeline). */
  def audioTimeOf(clipTime: Double): Double = if clipTime.isNaN then 0.0 else math.max(0.0, clipTime)

  /** The playback rate for a tempo (unclamped). */
  def rawRate(bpm: Double, sourceBpm: Double): Double = bpm / sourceBpm

  /** The playback rate clamped to the safe range. */
  def rate(bpm: Double, sourceBpm: Double): Double = math.max(MinRate, math.min(MaxRate, rawRate(bpm, sourceBpm)))

  /** The tempo can be played by the audio element without drifting. */
  def playableAt(bpm: Double, sourceBpm: Double): Boolean =
    val r = rawRate(bpm, sourceBpm)
    r >= MinRate - 1e-9 && r <= MaxRate + 1e-9

  /** The audio should be playing: clock running, wall shown, audio switched on, tempo playable. */
  def shouldPlay(clockRunning: Boolean, wallShown: Boolean, audioOn: Boolean, bpm: Double, sourceBpm: Double): Boolean =
    clockRunning && wallShown && audioOn && playableAt(bpm, sourceBpm)

  def drift(currentAudioTime: Double, clipTime: Double): Double = math.abs(currentAudioTime - audioTimeOf(clipTime))

  /** Put the audio back on the clock. */
  def needsResync(currentAudioTime: Double, clipTime: Double): Boolean = drift(currentAudioTime, clipTime) > ResyncSeconds

/** Where the video wall stands: a vertical plane behind the couple, parallel to the slot line at the dancers' feet
  * (Main: the yellow slot runs along the world x axis at z = 0, centred on x = 0), facing +z towards the dancers and
  * the default camera, with its bottom edge on the floor, sized to the video's aspect ratio.
  *
  * center: the plane's centre (world), yaw: Three.js rotation.y of the plane (0 = parallel to the slot, normal +z).
  */
final case class VideoWallLayout(center: Vec3, yaw: Double, width: Double, height: Double):
  /** The plane's normal (towards the dancers and the camera). */
  def normal: Vec3 = Vec3(math.sin(yaw), 0, math.cos(yaw))
  /** The direction of the plane's horizontal edges (the slot's direction for the default wall). */
  def edge: Vec3 = Vec3(math.cos(yaw), 0, -math.sin(yaw))
  def bottom: Double = center.y - height / 2

object VideoWallLayout:
  /** The studio's default camera (Main: camera (0.4, 1.9, 3.6) looking at (0, 0.9, 0)). */
  val DefaultCamera: CameraPose = CameraPose(Vec3(0.4, 1.9, 3.6), Vec3(0, 0.9, 0))
  val DefaultHeight: Double   = 2.8
  val DefaultDistance: Double = 3.2
  /** The slot line at the dancers' feet: along the world x axis, through the origin. */
  val SlotDirection: Vec3 = Vec3(1, 0, 0)

  /** The default wall: parallel to the slot line, distance metres behind it (at z = -distance), centred on the
    * couple's slot (x = 0), facing +z, height metres tall.
    */
  def parallelToSlot(aspect: Double = 16.0 / 9.0, height: Double = DefaultHeight,
      distance: Double = DefaultDistance): VideoWallLayout =
    VideoWallLayout(Vec3(0, height / 2, -distance), 0.0, height * aspect, height)

  val Default: VideoWallLayout = parallelToSlot()

  /** A wall facing a camera instead: distance metres beyond the camera target (horizontally, away from the camera). */
  def behind(camera: CameraPose = DefaultCamera, aspect: Double = 16.0 / 9.0, height: Double = DefaultHeight,
      distance: Double = DefaultDistance): VideoWallLayout =
    val away0 = camera.target - camera.position
    val away  = Vec3(away0.x, 0, away0.z).normalized
    val base  = camera.target + away * distance
    val center = Vec3(base.x, height / 2, base.z)
    val toCam = camera.position - center
    VideoWallLayout(center, math.atan2(toCam.x, toCam.z), height * aspect, height)

  /** The horizontal distance of a point from the camera along the view direction (for "behind the dancers" checks). */
  def depth(camera: CameraPose, p: Vec3): Double =
    val d = camera.target - camera.position
    val away = Vec3(d.x, 0, d.z).normalized
    (p - camera.position).copy(y = 0).dot(away)
