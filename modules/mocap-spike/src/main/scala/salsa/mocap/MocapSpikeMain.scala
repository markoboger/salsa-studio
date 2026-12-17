package salsa.mocap

import org.scalajs.dom
import scala.scalajs.js
import scala.scalajs.js.Dynamic.literal
import scala.concurrent.ExecutionContext.Implicits.global
import salsa.engine.CapturePlayback

/** Spike viewer: loads the captured GLB into Three.js and drives its animations through the DSL binding
  * (CapturedFigure -> CapturePlayback), so studio tempo and counts steer the captured dancers.
  */
object MocapSpikeMain:
  def main(args: Array[String]): Unit =
    val settings = SpikeSettings.fromQuery(dom.window.location.search)
    val app      = dom.document.getElementById("mocap")
    val info     = dom.document.createElement("div").asInstanceOf[dom.html.Div]
    info.className = "mocap-info"
    app.appendChild(info)

    val renderer = WebGLRenderer(literal(antialias = true, preserveDrawingBuffer = true))
    renderer.setPixelRatio(dom.window.devicePixelRatio)
    renderer.setSize(dom.window.innerWidth, dom.window.innerHeight)
    app.appendChild(renderer.domElement)
    val scene  = Scene(); scene.background = Color("#f4f1ea")
    val camera = PerspectiveCamera(40, dom.window.innerWidth / dom.window.innerHeight, 0.05, 100)
    camera.position.set(0, 1.4, 5.5); camera.lookAt(0, 0.9, 0)
    scene.add(HemisphereLight("#ffffff", "#8a7f6a", 2.2))
    val sun = DirectionalLight("#ffffff", 1.8); sun.position.set(2, 4, 3); scene.add(sun)
    scene.add(GridHelper(8, 16))
    dom.window.addEventListener("resize", (_: dom.Event) =>
      camera.aspect = dom.window.innerWidth / dom.window.innerHeight; camera.updateProjectionMatrix()
      renderer.setSize(dom.window.innerWidth, dom.window.innerHeight)
    )

    val status = literal(loaded = false, error = null, animations = js.Array[String](), clipTime = 0.0, count = 1,
      figure = settings.captured.figure.name, bpm = settings.bpm)
    dom.window.asInstanceOf[js.Dynamic].salsaMocapSpike = status

    val playback = CapturePlayback.start(settings.captured, now(), Some(settings.bpm))
    GLTFLoader().loadAsync(settings.captured.clip.asset).toFuture.map { gltf =>
      scene.add(gltf.scene)
      val names  = gltf.animations.toSeq.map(_.name)
      val mixers = SpikeSettings.dancerAnimations(settings.captured, names).map { n =>
        val mixer = AnimationMixer(gltf.scene)
        mixer.clipAction(gltf.animations.find(_.name == n).get).play()
        mixer
      }
      status.loaded = true; status.animations = js.Array(names*)
      def frame(): Unit =
        val t        = now()
        val clipTime = settings.heldCount.fold(playback.clipTimeAt(t))(c => settings.captured.binding.clipTimeAt(c - 1))
        val count    = settings.heldCount.fold(playback.countAt(t))(_.toInt)
        mixers.foreach(_.setTime(clipTime))
        status.clipTime = clipTime; status.count = count
        info.textContent = f"${settings.captured.name} | count ${count} | ${settings.bpm}%.0f bpm | clip ${clipTime}%.2f s"
        renderer.render(scene, camera)
        dom.window.requestAnimationFrame(_ => frame())
      frame()
    }.recover { case e => status.error = e.toString; info.textContent = s"Could not load ${settings.captured.clip.asset}: ${e}" }

  private def now(): Double = dom.window.performance.now() / 1000.0
