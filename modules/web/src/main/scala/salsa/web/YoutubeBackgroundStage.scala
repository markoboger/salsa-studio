package salsa.web

import org.scalajs.dom
import org.scalajs.dom.html
import salsa.web.three.Vector3
import salsa.engine.{VideoWallLayout, YoutubeClipLoop, YoutubeClockSync, YoutubeTrainingClip}
import scala.scalajs.js

/** A YouTube training clip shown on the 3D Video Wall screen. The studio scene (floor, dancers, Video Wall,
  * Leaderboard, Followerboard) stays as in normal 3D mode; the YouTube iframe is laid over the wall's screen by
  * projecting the wall's four corners through the camera every frame and mapping the iframe box onto them with a CSS
  * matrix3d homography. Uses the YouTube IFrame Player API (enablejsapi=1, start, end, rel=0, modestbranding=1,
  * playsinline=1). The clip loops on [startSec, endSec]: when the player reaches endSec (or reports ENDED) it seeks
  * back to startSec; when the studio's figure repeats or playback (re)starts, Main calls restart(). Leaving the clip
  * hides and pauses the player. The overlay ignores pointer events (OrbitControls keep working); a small badge links
  * directly to the clip on YouTube (https://youtu.be/<id>?t=<startSec>).
  */
final class YoutubeBackgroundStage(container: dom.HTMLElement):
  import YoutubeBackgroundStage.*

  private val layer = dom.document.createElement("div").asInstanceOf[html.Div]
  layer.id = "youtube-background"
  layer.className = "youtube-background"
  layer.style.display = "none"
  private val host = dom.document.createElement("div").asInstanceOf[html.Div]
  host.className = "youtube-background-host"
  host.style.visibility = "hidden"
  private val badge = dom.document.createElement("div").asInstanceOf[html.Div]
  badge.className = "youtube-background-badge"
  private val caption = dom.document.createElement("span").asInstanceOf[html.Span]
  caption.className = "youtube-background-caption"
  private val link = dom.document.createElement("a").asInstanceOf[html.Anchor]
  link.className = "youtube-background-link"
  link.target = "_blank"
  link.rel = "noopener noreferrer"
  link.textContent = "Auf YouTube \u00f6ffnen"
  badge.append(caption, link)
  layer.append(host)
  // the badge lives outside the layer (which sits behind the canvas) so it stays visible and clickable
  badge.style.display = "none"
  container.appendChild(badge)
  container.insertBefore(layer, container.firstChild)

  private var clip: Option[YoutubeTrainingClip] = None
  private var player: js.Dynamic                = null
  private var playerReady                       = false
  private var loadedVideoId                     = ""
  private var wantPlaying                       = false
  private var loops                             = 0
  private var restarts                          = 0
  private var lastTime                          = Double.NaN
  private var apiRequested                      = false
  private var previewing                        = false
  private var loadGen                           = 0
  private var overlayVisible                    = false
  private var lastTransform                     = ""
  private var projectedCorners: js.Array[Double] = js.Array()

  def activeClip: Option[YoutubeTrainingClip] = clip
  def visible: Boolean                       = clip.isDefined

  /** Shows a clip (from its startSec) or, with None, hides and pauses the YouTube player. */
  def show(next: Option[YoutubeTrainingClip]): Unit =
    if next != clip then
      loadGen += 1
      clip = next
      lastCorrectionMs = Double.NegativeInfinity
      next match
        case Some(c) =>
          lastTarget = c.startSec
          lastTime = Double.NaN
          layer.style.display = "block"
          badge.style.display = "none" // metadata moved to the second header row (VideoInfoRow)
          container.classList.add("youtube-active")
          caption.textContent = s"${c.author} \u00b7 ${c.onScreenLabel} (${fmt(c.startSec)}\u2013${fmt(c.endSec)} s)"
          link.href = c.youtubeUrl
          ensureApi()
          if playerReady then loadClip(c)
        case None =>
          layer.style.display = "none"
          badge.style.display = "none"
          container.classList.remove("youtube-active")
          host.style.visibility = "hidden"
          overlayVisible = false
          previewing = false
          if playerReady then call("pauseVideo")

  /** Studio playback state: playing starts the clip, pausing pauses it (position kept). */
  def setPlaying(playing: Boolean): Unit =
    if playing != wantPlaying then
      wantPlaying = playing
      if clip.isDefined && playerReady then
        if playing then call("playVideo")
        else if !previewing then call("pauseVideo")

  private var lastCorrectionMs = Double.NegativeInfinity
  private var corrections      = 0
  private var currentRate      = 1.0
  private var lastTarget       = Double.NaN

  /** Couples the player to the 3D mocap clock: target = clip start + mocap clip time (YoutubeClockSync.targetTime).
    * Sets the playback rate to the supported rate closest to the figure's speed while playing, and seeks to the target
    * when the drift exceeds the threshold (bounded by a cooldown while playing; at once while paused / scrubbing or
    * right after a loop seam).
    */
  def syncTo(target: Double, playing: Boolean, speedFactor: Double, seam: Boolean): Unit =
    if clip.isEmpty || !playerReady || previewing || target.isNaN then return
    if playing then
      val avail = availableRates()
      val rate  = YoutubeClockSync.closestRate(speedFactor, avail)
      if math.abs(rate - currentRate) > 1e-6 then
        call("setPlaybackRate", rate)
        currentRate = rate
    val now = dom.window.performance.now()
    val yt  = currentTime()
    val since = (now - lastCorrectionMs) / 1000.0
    if YoutubeClockSync.needsSeek(yt, target, immediate = !playing || seam, secondsSinceLastSeek = since) then
      seek(target)
      corrections += 1
      lastCorrectionMs = now
    lastTarget = target
    lastTime = currentTime()

  private def availableRates(): Vector[Double] =
    try
      val r = player.getAvailablePlaybackRates()
      if js.isUndefined(r) || r == null then YoutubeClockSync.SupportedRates
      else r.asInstanceOf[js.Array[Double]].toVector.filter(_ > 0)
    catch case _: Throwable => YoutubeClockSync.SupportedRates

  /** The figure (re)starts or repeats: back to the clip's startSec. */
  def restart(): Unit =
    clip.foreach { c =>
      restarts += 1
      if playerReady then
        seek(c.startSec)
        if wantPlaying then call("playVideo")
    }

  /** Places the iframe on the Video Wall: projects the wall's four screen corners (top-left, top-right, bottom-right,
    * bottom-left) through the camera and maps the iframe box onto them. Hidden when the wall is behind the camera.
    */
  def placeOnWall(layout: VideoWallLayout, camera: js.Dynamic, mirrored: Boolean): Unit =
    if clip.isEmpty then return
    val canvas = container.querySelector("canvas")
    if canvas == null then return
    val rect = canvas.getBoundingClientRect()
    val vw = rect.width; val vh = rect.height
    camera.asInstanceOf[js.Dynamic].updateMatrixWorld()
    val e = layout.edge
    val hw = layout.width / 2; val hh = layout.height / 2
    // mirrored wall: the horizontal axis flips like the wall's texture (mesh.scale.x < 0)
    val sx = if mirrored then -1.0 else 1.0
    val corners = Seq((-hw * sx, hh), (hw * sx, hh), (hw * sx, -hh), (-hw * sx, -hh)).map {
      case (u, v) => (layout.center.x + e.x * u, layout.center.y + v, layout.center.z + e.z * u)
    }
    // corners order: TL, TR, BR, BL
    val ordered = Seq(corners(0), corners(1), corners(2), corners(3))
    val projected = ordered.map { (x, y, z) => project(x, y, z, camera) }
    if projected.exists(_._3) then // behind the camera / clipped
      host.style.visibility = "hidden"; overlayVisible = false
    else
      val screen = projected.map { (nx, ny, _) => (rect.left + (nx + 1) / 2 * vw, rect.top + (1 - ny) / 2 * vh) }
      projectedCorners = js.Array(screen.flatMap((x, y) => Seq(x, y))*)
      val w = BaseWidth; val h = BaseWidth * layout.height / layout.width
      host.style.width = s"${w}px"; host.style.height = s"${h}px"
      val m = homography(w, h, screen)
      host.style.transform = m
      lastTransform = m
      host.style.visibility = "visible"
      overlayVisible = true

  /** (ndcX, ndcY, behindCamera) */
  private def project(x: Double, y: Double, z: Double, camera: js.Dynamic): (Double, Double, Boolean) =
    val v = js.Dynamic.newInstance(js.constructorOf[Vector3])(x, y, z)
    // camera-space depth: in front of the camera means negative z in view space
    val view = js.Dynamic.newInstance(js.constructorOf[Vector3])(x, y, z)
    view.applyMatrix4(camera.matrixWorldInverse)
    val behind = view.z.asInstanceOf[Double] >= -0.01
    v.project(camera)
    (v.x.asInstanceOf[Double], v.y.asInstanceOf[Double], behind)

  private def fmt(s: Double): String = f"$s%.2f"

  private def call(method: String, args: js.Any*): Unit =
    if playerReady && !js.isUndefined(player) && player != null then
      val f = player.selectDynamic(method)
      if js.typeOf(f) == "function" then player.applyDynamic(method)(args*)

  private def seek(t: Double): Unit = call("seekTo", t, true)

  private def ensureApi(): Unit =
    if !apiRequested then
      apiRequested = true
      val w = dom.window.asInstanceOf[js.Dynamic]
      if !js.isUndefined(w.YT) && w.YT != null && js.typeOf(w.YT.Player) == "function" then createPlayer()
      else
        val previous = w.onYouTubeIframeAPIReady
        w.onYouTubeIframeAPIReady = (() => {
          if js.typeOf(previous) == "function" then previous()
          createPlayer()
        }): js.Function0[Unit]
        val s = dom.document.createElement("script").asInstanceOf[html.Script]
        s.src = "https://www.youtube.com/iframe_api"
        s.async = true
        dom.document.head.appendChild(s)

  private def createPlayer(): Unit =
    clip.foreach { c =>
      val mount = dom.document.createElement("div")
      host.appendChild(mount)
      val self = this
      player = js.Dynamic.newInstance(dom.window.asInstanceOf[js.Dynamic].YT.Player)(mount, js.Dynamic.literal(
        videoId = c.videoId,
        width = "100%",
        height = "100%",
        playerVars = js.Dynamic.literal(
          enablejsapi = 1, start = math.floor(c.startSec).toInt, end = math.ceil(c.endSec).toInt,
          rel = 0, modestbranding = 1, playsinline = 1, controls = 0, disablekb = 1, fs = 0, iv_load_policy = 3,
          origin = dom.window.location.origin
        ),
        events = js.Dynamic.literal(
          onReady = ((_: js.Dynamic) => self.onReady()): js.Function1[js.Dynamic, Unit],
          onStateChange = ((e: js.Dynamic) => self.onStateChange(e.data.asInstanceOf[Int])): js.Function1[js.Dynamic, Unit]
        )
      ))
      loadedVideoId = c.videoId
    }

  private def onReady(): Unit =
    playerReady = true
    call("mute") // muted so the browser allows starting the video without an extra click
    clip.foreach { c => if loadedVideoId != c.videoId then loadClip(c) else startAtClip(c) }
    dom.window.setInterval(() => poll(), 150)

  private def loadClip(c: YoutubeTrainingClip): Unit =
    loadGen += 1
    loadedVideoId = c.videoId
    lastTarget = c.startSec
    lastCorrectionMs = Double.NegativeInfinity
    call("loadVideoById", js.Dynamic.literal(videoId = c.videoId, startSeconds = c.startSec, endSeconds = c.endSec))
    startAtClip(c)

  /** Seeks to startSec and, while the studio is paused, briefly plays muted so YouTube renders the frame at startSec
    * (a cued/paused player would otherwise show a black box or the poster), then pauses there.
    */
  private def startAtClip(c: YoutubeTrainingClip): Unit =
    val gen = loadGen
    seek(c.startSec)
    if wantPlaying then
      previewing = false
      call("playVideo")
    else
      previewing = true
      call("playVideo")
      dom.window.setTimeout(() => {
        if gen == loadGen then
          clip.foreach { now =>
            if !wantPlaying && now == c then
              call("pauseVideo")
              seek(if lastTarget.isNaN then c.startSec else lastTarget)
          }
          previewing = false
          lastCorrectionMs = Double.NegativeInfinity
      }, 350)

  private def onStateChange(state: Int): Unit =
    clip.foreach { c =>
      if state == Ended then loopBack(c)
      else if state == Paused && wantPlaying && !previewing && currentTime() >= c.endSec - 1.0 then loopBack(c)
    }

  private def currentTime(): Double =
    if !playerReady then Double.NaN
    else
      val t = player.getCurrentTime()
      if js.typeOf(t) == "number" then t.asInstanceOf[Double] else Double.NaN

  private def loopBack(c: YoutubeTrainingClip): Unit =
    loops += 1
    seek(c.startSec)
    if wantPlaying then call("playVideo")

  private def poll(): Unit =
    clip.foreach { c =>
      if playerReady && !previewing then
        val t = currentTime()
        lastTime = t
        // the mocap clock (syncTo) decides the loop seam; only jump back if the player ran clearly past the clip end
        if !t.isNaN && t >= c.endSec + 0.5 then loopBack(c)
        else if !t.isNaN && t < c.startSec - 1.5 && wantPlaying then seek(c.startSec)
      else if playerReady then lastTime = currentTime()
    }

  def status: js.Dynamic =
    js.Dynamic.literal(
      visible = visible, clip = clip.fold("")(_.id), videoId = clip.fold("")(_.videoId),
      author = clip.fold("")(_.author), label = clip.fold("")(_.onScreenLabel),
      startSec = clip.fold(0.0)(_.startSec), endSec = clip.fold(0.0)(_.endSec),
      youtubeUrl = clip.fold("")(_.youtubeUrl), ready = playerReady, wantPlaying = wantPlaying,
      currentTime = lastTime, loops = loops, restarts = restarts, targetTime = lastTarget,
      corrections = corrections, playbackRate = currentRate,
      overlayVisible = overlayVisible, transform = lastTransform, projectedCorners = projectedCorners,
      viewport = js.Array(dom.window.innerWidth, dom.window.innerHeight))

object YoutubeBackgroundStage:
  private val Ended  = 0
  private val Paused = 2
  private val BaseWidth = 1280.0

  /** CSS matrix3d of the homography mapping the rectangle (0,0),(w,0),(w,h),(0,h) onto quad (TL, TR, BR, BL). */
  def homography(w: Double, h: Double, q: Seq[(Double, Double)]): String =
    // unit square -> quad via Heckbert, then scale source rectangle to unit square
    val (x0, y0) = q(0); val (x1, y1) = q(1); val (x2, y2) = q(2); val (x3, y3) = q(3)
    val dx1 = x1 - x2; val dx2 = x3 - x2; val dx3 = x0 - x1 + x2 - x3
    val dy1 = y1 - y2; val dy2 = y3 - y2; val dy3 = y0 - y1 + y2 - y3
    val (a, b, c, d, ee, f, g, hh) =
      if math.abs(dx3) < 1e-12 && math.abs(dy3) < 1e-12 then
        (x1 - x0, x2 - x1, x0, y1 - y0, y2 - y1, y0, 0.0, 0.0)
      else
        val den = dx1 * dy2 - dx2 * dy1
        val gg = (dx3 * dy2 - dx2 * dy3) / den
        val hh2 = (dx1 * dy3 - dx3 * dy1) / den
        (x1 - x0 + gg * x1, x3 - x0 + hh2 * x3, x0, y1 - y0 + gg * y1, y3 - y0 + hh2 * y3, y0, gg, hh2)
    // source (px, py) -> unit (px/w, py/h)
    val m11 = a / w; val m12 = b / h; val m14 = c
    val m21 = d / w; val m22 = ee / h; val m24 = f
    val m41 = g / w; val m42 = hh / h
    s"matrix3d($m11, $m21, 0, $m41, $m12, $m22, 0, $m42, 0, 0, 1, 0, $m14, $m24, 0, 1)"
