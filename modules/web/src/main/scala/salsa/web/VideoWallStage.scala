package salsa.web

import org.scalajs.dom
import org.scalajs.dom.html
import salsa.engine.{CaptureTake, VideoAudioSync, VideoWallLayout, VideoWallSync, VideoWallTiming}
import salsa.web.three.*
import scala.scalajs.js
import scala.scalajs.js.Dynamic.literal

/** The capture's source video (GVHMR's input.mp4, symlinked to the ignored web/public/mocap) on a wall behind the
  * dancers, on the count clock, with the take's own music (the source video's AAC track, extracted to
  * salsa_basic_gvhmr_audio.m4a). The video element never plays by itself: it is muted, inline, preloaded and paused,
  * and every frame its currentTime is set to the video frame of the clip time (VideoWallTiming) whenever it shows
  * another frame and no seek is in flight (VideoWallSync); the texture is marked for upload after every seek and on
  * loadeddata, so a paused, sought video never leaves a black rectangle. The audio plays while the clock runs, at
  * bpm / the video's tempo (pitch preserved), and is put back on the clip time beyond 80 ms of drift (VideoAudioSync).
  * Mirrored flips the wall horizontally like the capture GLB. The wall stands parallel to the slot line at the dancers'
  * feet (VideoWallLayout.Default).
  */
final class VideoWallStage(scene: Scene):
  private var take: CaptureTake      = CaptureTake.BasicStep
  private var src: String            = VideoWallStage.videoOf(take)
  private var audioSrc: String       = VideoWallStage.audioOf(take)
  private var timing: VideoWallTiming = VideoWallTiming.of(take)
  private val video = dom.document.createElement("video").asInstanceOf[html.Video]
  video.muted = true
  video.asInstanceOf[js.Dynamic].defaultMuted = true
  video.loop = false
  video.preload = "auto"
  video.asInstanceOf[js.Dynamic].playsInline = true
  video.setAttribute("playsinline", "")
  video.setAttribute("muted", "")

  private val audio = dom.document.createElement("audio").asInstanceOf[html.Audio]
  audio.preload = "auto"
  audio.loop = false
  audio.asInstanceOf[js.Dynamic].preservesPitch = true
  audio.asInstanceOf[js.Dynamic].webkitPreservesPitch = true

  private val texture = VideoTexture(video)
  texture.colorSpace = "srgb" // THREE.SRGBColorSpace
  private val material = MeshBasicMaterial(literal(map = texture, side = 2 /* THREE.DoubleSide */, toneMapped = false))
  private val mesh = Mesh(PlaneGeometry(1, 1), material)
  mesh.name = "VideoWall"
  mesh.visible = false
  mesh.asInstanceOf[js.Dynamic].renderOrder = -1
  scene.add(mesh)

  private var layout   = VideoWallLayout.Default
  private var loaded   = false
  private var error    = ""
  private var audioError = ""
  private var mirrored = false
  private var target   = 0.0 // clip time
  private var seeks    = 0
  private var uploads  = 0 // texture.needsUpdate after seeked / loadeddata
  private var audioResyncs = 0
  private var presentedTime = Double.NaN // mediaTime of the last frame the video presented (requestVideoFrameCallback)
  private var presentedFrames = 0
  private var audioWanted = false
  private var playError = "" // the last rejected play() (e.g. no user gesture yet); retried on the next frame
  private var playRequested = false

  place()

  private def place(): Unit =
    mesh.position.set(layout.center.x, layout.center.y, layout.center.z)
    mesh.rotation.y = layout.yaw
    mesh.scale.set(if mirrored then -layout.width else layout.width, layout.height, 1)

  private def watchFrames(): Unit =
    val v = video.asInstanceOf[js.Dynamic]
    if !js.isUndefined(v.requestVideoFrameCallback) then
      lazy val onFrame: js.Function2[Double, js.Dynamic, Unit] = (_: Double, meta: js.Dynamic) =>
        presentedTime = meta.mediaTime.asInstanceOf[Double]
        presentedFrames += 1
        v.requestVideoFrameCallback(onFrame)
      v.requestVideoFrameCallback(onFrame)

  private def upload(): Unit =
    texture.asInstanceOf[js.Dynamic].needsUpdate = true
    uploads += 1

  private def load(): Unit =
    loaded = true
    video.addEventListener("loadedmetadata", (_: dom.Event) =>
      if video.videoWidth > 0 && video.videoHeight > 0 then
        layout = VideoWallLayout.parallelToSlot(aspect = video.videoWidth.toDouble / video.videoHeight)
        place()
    )
    // a paused video only gets a new frame through a seek: upload it to the texture (Safari and Chrome alike)
    video.addEventListener("loadeddata", (_: dom.Event) => upload())
    video.addEventListener("seeked", (_: dom.Event) => upload())
    video.addEventListener("error", (_: dom.Event) =>
      error = Option(video.error).fold("video error")(e => "video error " + e.code))
    audio.addEventListener("error", (_: dom.Event) =>
      audioError = Option(audio.error).fold("audio error")(e => "audio error " + e.code))
    watchFrames()
    video.src = src
    video.load()
    audio.src = audioSrc
    audio.load()

  /** The take whose video and music the wall shows (the Basic Step or the Crossbody Lead, with its own frame count). */
  def useTake(t: CaptureTake): Unit =
    if t != take then
      take = t
      src = VideoWallStage.videoOf(t)
      audioSrc = VideoWallStage.audioOf(t)
      timing = VideoWallTiming.of(t)
      error = ""
      audioError = ""
      presentedTime = Double.NaN
      if loaded then
        pauseAudio()
        video.src = src
        video.load()
        audio.src = audioSrc
        audio.load()

  /** Shows or hides the wall; on first show video and audio start loading. */
  /** The wall mesh draws nothing but still writes depth while a YouTube clip is laid behind the transparent canvas,
    * so dancers and boards in front of the wall occlude the clip like they occlude the wall.
    */
  private var occluderOnly = false
  def setOccluderOnly(on: Boolean): Unit =
    if on != occluderOnly then
      occluderOnly = on
      material.asInstanceOf[js.Dynamic].colorWrite = !on

  def show(on: Boolean): Unit =
    if on && !loaded then load()
    mesh.visible = on && (error.isEmpty || occluderOnly)
    if !mesh.visible then pauseAudio()

  private def ready: Int = video.readyState.asInstanceOf[Int]
  private def audioReady: Int = audio.readyState.asInstanceOf[Int]

  private def pauseAudio(): Unit =
    audioWanted = false
    if !audio.paused then audio.pause()

  /** One frame: the video at the frame of this clip time, flipped when mirrored; the audio playing with the clock
    * (running) at the tempo's rate, muted unless audioOn.
    */
  def update(clipTime: Double, mirror: Boolean, running: Boolean = false, bpm: Double = 0, sourceBpm: Double = 1,
      audioOn: Boolean = true): Unit =
    if mirror != mirrored then { mirrored = mirror; place() }
    target = clipTime
    if mesh.visible && ready >= 1 && VideoWallSync.needsSeek(timing, video.currentTime, clipTime, video.seeking) then
      video.currentTime = timing.videoTimeOf(clipTime)
      seeks += 1
    syncAudio(clipTime, running, bpm, sourceBpm, audioOn)

  private def syncAudio(clipTime: Double, running: Boolean, bpm: Double, sourceBpm: Double, audioOn: Boolean): Unit =
    audio.muted = !audioOn
    val play = VideoAudioSync.shouldPlay(running, mesh.visible, audioOn = true, bpm, sourceBpm) && audioError.isEmpty
    // muted audio keeps running so unmuting is instant and in sync
    if !play then
      pauseAudio()
      if loaded && audioReady >= 1 && VideoAudioSync.needsResync(audio.currentTime, clipTime) then
        audio.currentTime = VideoAudioSync.audioTimeOf(clipTime)
    else if audioReady >= 1 then
      val rate = VideoAudioSync.rate(bpm, sourceBpm)
      if math.abs(audio.playbackRate - rate) > 1e-6 then audio.playbackRate = rate
      if VideoAudioSync.needsResync(audio.currentTime, clipTime) && !audio.seeking then
        audio.currentTime = VideoAudioSync.audioTimeOf(clipTime)
        audioResyncs += 1
      audioWanted = true
      if audio.paused && !playRequested then
        playRequested = true
        audio.play().asInstanceOf[js.Promise[Unit]].toFuture.recover { case e => playError = "" + e }(scala.concurrent.ExecutionContext.global)
          .onComplete(_ => playRequested = false)(scala.concurrent.ExecutionContext.global)

  def visible: Boolean = mesh.visible
  /** Where the wall stands and how big it is (camera preset Video). */
  def wallLayout: VideoWallLayout = layout

  /** World points on the wall's inner area (a grid of n x n), for sampling the rendered pixels in headless checks. */
  def samplePoints(n: Int): js.Array[js.Array[Double]] =
    val ex = layout.edge.x; val ez = layout.edge.z
    val out = js.Array[js.Array[Double]]()
    for i <- 0 until n; j <- 0 until n do
      val u = (i + 0.5) / n - 0.5; val v = (j + 0.5) / n - 0.5
      val x = layout.center.x + ex * u * layout.width * 0.85
      val z = layout.center.z + ez * u * layout.width * 0.85
      out.push(js.Array(x, layout.center.y + v * layout.height * 0.85, z))
    out

  def status: js.Dynamic =
    val p = mesh.position
    literal(
      visible = mesh.visible, loaded = loaded, take = take.id, frames = timing.frames, error = error, src = video.currentSrc, readyState = ready,
      videoWidth = video.videoWidth, videoHeight = video.videoHeight, duration = video.duration,
      currentTime = video.currentTime, seeking = video.seeking, paused = video.paused, muted = video.muted,
      playsInline = video.asInstanceOf[js.Dynamic].playsInline, preload = video.preload,
      targetClipTime = target, targetVideoTime = timing.videoTimeOf(target),
      targetFrame = timing.frameAt(target), shownFrame = timing.videoFrameAt(video.currentTime),
      syncErrorSeconds = VideoWallSync.syncError(timing, video.currentTime, target),
      inSync = VideoWallSync.inSync(timing, video.currentTime, target),
      presentedTime = presentedTime, presentedFrames = presentedFrames, seeks = seeks, textureUploads = uploads,
      planePosition = js.Array(p.x, p.y, p.z), planeYaw = layout.yaw,
      planeSize = js.Array(layout.width, layout.height), planeBottom = layout.bottom,
      mirrored = mesh.scale.x < 0,
      audioUrl = audio.currentSrc, audioReady = audioReady >= 2, audioReadyState = audioReady, audioError = audioError, audioPlayError = playError,
      audioMuted = audio.muted, audioPlaying = !audio.paused, audioWanted = audioWanted,
      audioCurrentTime = audio.currentTime, audioTargetTime = VideoAudioSync.audioTimeOf(target),
      audioPlaybackRate = audio.playbackRate, audioPreservesPitch = audio.asInstanceOf[js.Dynamic].preservesPitch,
      audioDriftSeconds = VideoAudioSync.drift(audio.currentTime, target), audioResyncs = audioResyncs)

object VideoWallStage:
  def videoOf(t: CaptureTake): String = t match
    case CaptureTake.BasicStep             => Asset
    case CaptureTake.CrossbodyLead         => "mocap/salsa_crossbody_lead_gvhmr_video.mp4"
    case CaptureTake.SpotTurn              => "mocap/salsa_spot_turn_gvhmr_video.mp4"
    case CaptureTake.SheGoes               => "mocap/salsa_she_goes_gvhmr_video.mp4"
    case CaptureTake.BehindTheBackSpotTurn => "mocap/salsa_behind_the_back_gvhmr_video.mp4"
    case CaptureTake.InsideTurn            => "mocap/salsa_inside_turn_gvhmr_video.mp4"
  def audioOf(t: CaptureTake): String = t match
    case CaptureTake.BasicStep             => AudioAsset
    case CaptureTake.CrossbodyLead         => "mocap/salsa_crossbody_lead_gvhmr_audio.m4a"
    case CaptureTake.SpotTurn              => "mocap/salsa_spot_turn_gvhmr_audio.m4a"
    case CaptureTake.SheGoes               => "mocap/salsa_she_goes_gvhmr_audio.m4a"
    case CaptureTake.BehindTheBackSpotTurn => "mocap/salsa_behind_the_back_gvhmr_audio.m4a"
    case CaptureTake.InsideTurn            => "mocap/salsa_inside_turn_gvhmr_audio.m4a"
  /** GVHMR's input video of projects/basic, symlinked into the ignored web/public/mocap. */
  val Asset: String = "mocap/salsa_basic_gvhmr_video.mp4"
  /** The take's music: the AAC track of the source video oz96GcLCAs8.mp4 (GVHMR's input.mp4 has no audio). */
  val AudioAsset: String = "mocap/salsa_basic_gvhmr_audio.m4a"
