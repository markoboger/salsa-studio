package salsa.web

import org.scalajs.dom
import org.scalajs.dom.{document, html}
import salsa.dsl.*
import salsa.engine.*
import salsa.figures.Figures
import salsa.web.three.*
import scala.scalajs.js

object Main:
  def main(args: Array[String]): Unit =
    if document.readyState == dom.DocumentReadyState.loading then
      document.addEventListener("DOMContentLoaded", (_: dom.Event) => App().start())
    else App().start()

final class App:
  private val saved = Option(dom.window.sessionStorage.getItem(PlaybackState.StorageKey))
    .flatMap(PlaybackState.decode)
    .getOrElse(PlaybackState.Default)

  private var bpm: Double         = saved.bpm
  private var timing: Timing      = saved.timing
  private var figure: Figure      = Figures.all.find(_.name == saved.figure).getOrElse(Figures.all.head)
  private var pausedBeat: Double  = saved.beat
  private var clock: Option[BeatClock] = None // Some while playing
  private var player: TimelinePlayer   = compile()
  private val audio                    = ClickPlayer()

  private def compile(): TimelinePlayer = TimelinePlayer(Timeline.compileOrThrow(figure, timing))

  private def currentBeat: Double = clock.fold(pausedBeat)(_.beatAt(audio.now))

  // ---------- scene ----------
  private val scene = Scene()
  scene.background = Color(0x1d2230)
  private val camera   = PerspectiveCamera(45, 1, 0.05, 100)
  private val renderer = WebGLRenderer(js.Dynamic.literal(antialias = true))
  private val controls = OrbitControls(camera, renderer.domElement)
  private val leader   = Mannequin(0x3b7be0, skirt = false)
  private val follower = Mannequin(0xe2555f, skirt = true)

  private def buildScene(): Unit =
    scene.add(HemisphereLight(0xdfe8ff, 0x3a3020, 1.6))
    val sun = DirectionalLight(0xffffff, 2.2)
    sun.position.set(3, 6, 4)
    scene.add(sun)
    val floor = Mesh(PlaneGeometry(10, 10), MeshStandardMaterial(js.Dynamic.literal(color = 0x3b3f4c, roughness = 0.9)))
    floor.rotation.x = -math.Pi / 2
    scene.add(floor)
    val grid = GridHelper(10, 20, 0x8890a8, 0x555b6e)
    grid.position.y = 0.001
    scene.add(grid)
    // the slot: the line along which salsa on1/on2 is danced (world x axis)
    val slot = Mesh(BoxGeometry(6, 0.004, 0.035), MeshStandardMaterial(js.Dynamic.literal(color = 0xf5c542, emissive = 0x6b5210)))
    slot.position.y = 0.003
    scene.add(slot)
    for x <- Seq(-3.0, 3.0) do
      val end = Mesh(BoxGeometry(0.035, 0.004, 0.4), MeshStandardMaterial(js.Dynamic.literal(color = 0xf5c542)))
      end.position.set(x, 0.003, 0)
      scene.add(end)
    scene.add(leader.root, follower.root)
    saved.camera match
      case Some(c) =>
        camera.position.set(c.position.x, c.position.y, c.position.z)
        controls.target.set(c.target.x, c.target.y, c.target.z)
      case None =>
        camera.position.set(0.4, 1.9, 3.6)
        controls.target.set(0, 0.9, 0)
    controls.enableDamping = true
    controls.update()

  // ---------- UI ----------
  private def el[T <: dom.HTMLElement](tag: String, cls: String = "", text: String = ""): T =
    val e = document.createElement(tag).asInstanceOf[T]
    if cls.nonEmpty then e.className = cls
    if text.nonEmpty then e.textContent = text
    e

  private val countView  = el[html.Div]("div", "count", "1")
  private val playButton = el[html.Button]("button", "play", "Play")
  private val bpmSlider  = el[html.Input]("input")
  private val bpmLabel   = el[html.Span]("span", "bpm")
  private val timingSel  = el[html.Select]("select")
  private val figureSel  = el[html.Select]("select")

  private def buildUi(): Unit =
    val app = document.getElementById("app")
    app.appendChild(renderer.domElement)
    val panel = el[html.Div]("div", "panel")
    val title = el[html.Div]("div", "title", "Salsa Studio")
    bpmSlider.setAttribute("type", "range")
    bpmSlider.min = Tempo.Min.toInt.toString
    bpmSlider.max = Tempo.Max.toInt.toString
    bpmSlider.value = bpm.toInt.toString
    bpmSlider.oninput = _ => setBpm(bpmSlider.value.toDouble)
    def preset(label: String, value: Double) =
      val b = el[html.Button]("button", "preset", label); b.onclick = _ => setBpm(value); b
    Timing.values.foreach { t =>
      val o = el[html.Option]("option", text = t.toString); o.value = t.toString; timingSel.appendChild(o)
    }
    timingSel.value = timing.toString
    timingSel.onchange = _ => { timing = Timing.valueOf(timingSel.value); player = compile() }
    Figures.all.foreach { f =>
      val o = el[html.Option]("option", text = f.name); o.value = f.name; figureSel.appendChild(o)
    }
    figureSel.value = figure.name
    figureSel.onchange = _ =>
      figure = Figures.all.find(_.name == figureSel.value).getOrElse(figure); player = compile()
    playButton.onclick = _ => togglePlay()
    val row1 = el[html.Div]("div", "row"); row1.append(playButton, timingSel, figureSel)
    val row2 = el[html.Div]("div", "row"); row2.append(bpmSlider, bpmLabel)
    val row3 = el[html.Div]("div", "row"); row3.append(preset("Practice 120", Tempo.Practice), preset("Salsa 180", Tempo.Default))
    panel.append(title, row1, row2, row3)
    app.append(panel, countView)
    updateBpmLabel()

  private def updateBpmLabel(): Unit = bpmLabel.textContent = s"${bpm.toInt} BPM"

  private def setBpm(value: Double): Unit =
    bpm = Tempo.clamp(value)
    bpmSlider.value = bpm.toInt.toString
    clock = clock.map(_.withBpm(bpm, audio.now))
    updateBpmLabel()

  private def togglePlay(): Unit = clock match
    case Some(c) =>
      pausedBeat = c.beatAt(audio.now)
      clock = None
      playButton.textContent = "Play"
    case None =>
      val ctx = audio.context // created on this click = user gesture
      ctx.resume()
      val start = ctx.currentTime + 0.08
      clock = Some(BeatClock.start(bpm, start, pausedBeat))
      audio.reset(start)
      playButton.textContent = "Pause"

  private def save(): Unit =
    val cam = CameraState(
      Vec3(camera.position.x, camera.position.y, camera.position.z),
      Vec3(controls.target.x, controls.target.y, controls.target.z))
    val state = PlaybackState(bpm, currentBeat, timing, figure.name, Some(cam))
    dom.window.sessionStorage.setItem(PlaybackState.StorageKey, PlaybackState.encode(state))

  private def resize(): Unit =
    val w = dom.window.innerWidth
    val h = dom.window.innerHeight
    renderer.setSize(w, h)
    camera.aspect = w / h
    camera.updateProjectionMatrix()

  private var frames = 0

  def start(): Unit =
    renderer.setPixelRatio(math.min(dom.window.devicePixelRatio, 2))
    buildScene()
    buildUi()
    resize()
    dom.window.addEventListener("resize", (_: dom.Event) => resize())
    dom.window.addEventListener("beforeunload", (_: dom.Event) => save())
    dom.window.setInterval(() => clock.foreach(audio.pump), 25)
    dom.window.setInterval(() => save(), 500)
    renderer.setAnimationLoop { (_: Double) =>
      val pose = player.poseAt(currentBeat)
      leader.update(pose.leader)
      follower.update(pose.follower)
      countView.textContent = pose.count.toString
      countView.className = if pose.count == 1 || pose.count == 5 then "count accent" else "count"
      controls.update()
      renderer.render(scene, camera)
      frames += 1
      dom.window.asInstanceOf[js.Dynamic].salsaStudio =
        js.Dynamic.literal(frames = frames, count = pose.count, figure = figure.name, timing = timing.toString)
    }
