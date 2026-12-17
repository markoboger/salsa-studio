package salsa.mocap

import org.scalajs.dom
import scala.scalajs.js
import scala.scalajs.js.Dynamic.literal
import scala.concurrent.ExecutionContext.Implicits.global
import salsa.dsl.CapturedFigure
import salsa.engine.{CaptureAudioCursor, CaptureBeatSchedule, Tempo}
import salsa.engine.music.CountLanguage
import salsa.figures.CapturedFigures

/** Spike viewer: loads the captured GLB into Three.js and drives both dancers' AnimationMixers, the count/bar display and
  * the rhythm/count voice from ONE CapturePlayback (SpikeTransport), so tempo, counts and the DSL controls (count range,
  * bar, once/looped, phase, mirror) steer picture and sound together. It opens the real GVHMR capture at 138 bpm;
  * ?clip=standin switches to the stand-in dummies. All query parameters (clip, from, to, bar, once, mirror, phase, bpm,
  * count) still work and the HUD keeps them in the URL.
  */
object MocapSpikeMain:
  private val Hud = """
    <div class="hud-row">
      <button id="play" type="button">Play</button>
      <label>BPM <input id="bpm" type="range" min="80" max="220" step="1"></label>
      <input id="bpm-value" type="number" min="80" max="220" step="1">
      <button id="bpm-default" type="button">138</button>
      <button id="bpm-video" type="button">Video</button>
      <label>Clip <select id="clip"><option value="gvhmr">GVHMR 52-bone</option><option value="standin">Stand-in</option><option value="smplx">SMPL-X Neutral</option><option value="smplh">AMASS SMPL-H Neutral</option></select></label>
    </div>
    <div class="hud-row">
      <label>Counts <select id="range"><option value="1-8">1–8</option><option value="1-4">1–4</option><option value="5-8">5–8</option><option value="custom">custom</option></select></label>
      <label>from <input id="from" type="number" min="1" max="8" step="1"></label>
      <label>to <input id="to" type="number" min="1" max="8" step="1"></label>
      <label>Bar <select id="bar"></select></label>
      <label><input id="once" type="checkbox"> once</label>
      <label>phase <input id="phase" type="number" min="-7" max="7" step="0.5"></label>
      <label><input id="mirror" type="checkbox"> mirrored</label>
    </div>
    <div class="hud-row">
      <button id="audio" type="button">Audio off</button>
      <label><input id="rhythm" type="checkbox" checked> rhythm</label>
      <label><input id="voice" type="checkbox" checked> counts</label>
      <label><select id="language"><option value="de">DE</option><option value="es">ES</option></select></label>
    </div>
    <div class="hud-row indicator" id="indicator">
      <span id="ind-bar">Bar 1</span>
      <span id="ind-cells"></span>
      <span id="ind-text"></span>
    </div>"""

  def main(args: Array[String]): Unit =
    var query    = dom.window.location.search.stripPrefix("?")
    def load(q: String) = SpikeSettings.fromQuery(q, CapturedFigures.viewerOrder, Some(CapturedFigures.viewerDefaultBpm))
    var settings = load(query)
    val app      = dom.document.getElementById("mocap")
    val info     = dom.document.createElement("div").asInstanceOf[dom.html.Div]
    info.className = "mocap-info"
    app.appendChild(info)
    val hud = dom.document.createElement("div").asInstanceOf[dom.html.Div]
    hud.className = "mocap-hud"; hud.innerHTML = Hud
    app.appendChild(hud)
    def el[T <: dom.Element](id: String): T = dom.document.getElementById(id).asInstanceOf[T]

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

    val captured0 = settings.captured
    var held      = settings.heldCount
    var transport = SpikeTransport.start(captured0, settings.bpm, now(), paused = held.isDefined)
    var cursor    = CaptureAudioCursor()
    val audio     = SpikeAudio("samples/", settings.silent)
    var lockErrors = 0
    val recent     = js.Array[js.Any]()

    val status = literal(loaded = false, error = null, animations = js.Array[String](), dancers = js.Array[String](),
      clipTime = 0.0, frame = 0, count = 1, bar = 1, pass = 1, range = "", figure = captured0.figure.name,
      clip = captured0.clip.source.id, asset = captured0.clip.asset, controls = SpikeSettings.describe(captured0),
      mirrored = captured0.controls.mirrored, bpm = settings.bpm, sourceBpm = captured0.binding.sourceBpm,
      playing = transport.playing, held = held.fold[js.Any](null)(identity),
      audio = literal(enabled = false, ready = false, gain = 0.0, scheduled = 0, lockErrors = 0, recent = recent),
      rig = literal())
    dom.window.asInstanceOf[js.Dynamic].salsaMocapSpike = status

    // --- HUD state <-> query -------------------------------------------------------------------------------------
    def captured: CapturedFigure = transport.captured
    def syncHud(): Unit =
      val c = captured; val r = c.playedCounts
      el[dom.html.Input]("bpm").value = transport.bpm.round.toString
      el[dom.html.Input]("bpm-value").value = transport.bpm.round.toString
      el[dom.html.Button]("bpm-video").textContent = s"Video ${c.binding.sourceBpm.round}"
      el[dom.html.Select]("clip").value = c.clip.source.id
      val preset = s"${r.first}-${r.last}"
      el[dom.html.Select]("range").value = if Set("1-8", "1-4", "5-8").contains(preset) then preset else "custom"
      el[dom.html.Input]("from").value = r.first.toString
      el[dom.html.Input]("to").value = r.last.toString
      val bars = el[dom.html.Select]("bar")
      bars.innerHTML = (1 to settings.barsInClip).map(b => s"<option value='${b}'>${b}</option>").mkString
      bars.value = SpikeSettings.parseQuery(query).get("bar").flatMap(_.toIntOption).filter(b => b >= 1 && b <= settings.barsInClip).getOrElse(1).toString
      el[dom.html.Input]("once").checked = !c.controls.loop
      el[dom.html.Input]("mirror").checked = c.controls.mirrored
      el[dom.html.Input]("phase").value = SpikeSettings.counts(c.controls.phaseOffset)
      el[dom.html.Button]("play").textContent = if transport.playing then "Pause" else "Play"
      el[dom.html.Button]("audio").textContent = if audio.enabled then "Audio on" else "Audio off"
      el[dom.html.Span]("ind-cells").innerHTML = (1 to c.counts).map(n =>
        s"<span class='count-cell${if r.contains(n) then " in-range" else ""}' data-count='${n}'>${n}</span>").mkString
      status.controls = SpikeSettings.describe(c); status.mirrored = c.controls.mirrored
      status.range = preset; status.bpm = transport.bpm; status.playing = transport.playing

    var gltfScene: Object3D = null
    def applyMirror(): Unit = if gltfScene != null then gltfScene.scale.set(if captured.controls.mirrored then -1 else 1, 1, 1)

    def resetAudio(): Unit = { cursor = CaptureAudioCursor(); audio.cancelPending() }

    def update(updates: (String, Option[String])*): Unit =
      val next = SpikeSettings.updatedQuery(query, updates*)
      val clipChanged = SpikeSettings.parseQuery(next).get("clip") != SpikeSettings.parseQuery(query).get("clip")
      query = next
      dom.window.history.replaceState(null, "", "?" + query)
      if clipChanged then dom.window.location.reload()
      else
        settings = load(query)
        if updates.exists(_._1 != "bpm") then
          transport = transport.withCaptured(settings.captured, now()); resetAudio()
        transport = transport.withBpm(settings.bpm, now())
        applyMirror(); syncHud()

    def onInput(id: String, event: String = "change")(f: => Unit): Unit =
      el[dom.Element](id).addEventListener(event, (_: dom.Event) => f)

    def setBpm(v: String): Unit = v.toDoubleOption.foreach(b => update("bpm" -> Some(Tempo.clamp(b).round.toString)))
    def togglePlay(): Unit =
      if held.isDefined && !transport.playing then
        held = None; status.held = null
        query = SpikeSettings.updatedQuery(query, "count" -> None); dom.window.history.replaceState(null, "", "?" + query)
      transport = transport.toggle(now()); resetAudio(); syncHud()
    onInput("play", "click")(togglePlay())
    onInput("bpm", "input")(setBpm(el[dom.html.Input]("bpm").value))
    onInput("bpm-value")(setBpm(el[dom.html.Input]("bpm-value").value))
    onInput("bpm-default", "click")(setBpm(CapturedFigures.viewerDefaultBpm.toString))
    onInput("bpm-video", "click")(setBpm(captured.binding.sourceBpm.toString))
    onInput("clip")(update("clip" -> Some(el[dom.html.Select]("clip").value)))
    onInput("range") {
      el[dom.html.Select]("range").value.split("-") match
        case Array(a, b) => update("from" -> Some(a), "to" -> Some(b))
        case _           => ()
    }
    onInput("from")(update("from" -> Some(el[dom.html.Input]("from").value)))
    onInput("to")(update("to" -> Some(el[dom.html.Input]("to").value)))
    onInput("bar")(update("bar" -> Some(el[dom.html.Select]("bar").value)))
    onInput("once")(update("once" -> Option.when(el[dom.html.Input]("once").checked)("1")))
    onInput("mirror")(update("mirror" -> Option.when(el[dom.html.Input]("mirror").checked)("1")))
    onInput("phase")(update("phase" -> el[dom.html.Input]("phase").value.toDoubleOption.filter(_ != 0.0).map(SpikeSettings.counts)))
    onInput("audio", "click") {
      if audio.enabled then audio.disable() else audio.enable().foreach(_ => syncHud())
      resetAudio(); syncHud()
    }
    onInput("rhythm")(audio.rhythm = el[dom.html.Input]("rhythm").checked)
    onInput("voice")(audio.voice = el[dom.html.Input]("voice").checked)
    onInput("language")(CountLanguage.fromCode(el[dom.html.Select]("language").value).foreach(l => audio.language = l))
    dom.document.addEventListener("keydown", (e: dom.KeyboardEvent) =>
      if e.key == " " && !e.target.isInstanceOf[dom.html.Input] then { e.preventDefault(); togglePlay() }
    )
    syncHud()

    GLTFLoader().loadAsync(captured0.clip.asset).toFuture.map { gltf =>
      gltfScene = gltf.scene
      applyMirror()
      scene.add(gltf.scene)
      val names  = gltf.animations.toSeq.map(_.name)
      // one mixer per dancer, rooted at the dancer's armature, so its tracks can only bind to its own 52 bones
      val dancerMixers = SpikeSettings.dancerAnimations(captured0, names).map { n =>
        val dancer = n.stripSuffix("Capture")
        val root   = gltf.scene.getObjectByName(dancer).getOrElse(gltf.scene)
        val clip   = gltf.animations.find(_.name == n).get
        val mixer  = AnimationMixer(root)
        mixer.clipAction(clip).play()
        (dancer, root, clip, mixer)
      }
      val mixers  = dancerMixers.map(_._4)
      val dancers = Seq("Leader", "Follower").filter(n => gltf.scene.getObjectByName(n).isDefined)
      status.loaded = true; status.animations = js.Array(names*); status.dancers = js.Array(dancers*)

      def bonesOf(root: Object3D): Seq[js.Dynamic] =
        val out = js.Array[js.Dynamic]()
        root.asInstanceOf[js.Dynamic].traverse((o: js.Dynamic) => if o.isBone.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false) then out.push(o))
        out.toSeq
      def rig(): js.Dynamic =
        val r = literal()
        dancerMixers.foreach { (dancer, root, clip, _) =>
          val bones   = bonesOf(root).map(_.name.asInstanceOf[String])
          val tracked = clip.asInstanceOf[js.Dynamic].tracks.asInstanceOf[js.Array[js.Dynamic]].toSeq
            .map(_.name.asInstanceOf[String].takeWhile(_ != '.')).toSet
          r.updateDynamic(dancer)(literal(bones = bones.size, animatedBones = bones.count(tracked.contains),
            tracks = clip.asInstanceOf[js.Dynamic].tracks.length, boneNames = js.Array(bones*)))
        }
        r
      status.rig = rig()

      def clipTimeNow(t: Double): Double =
        held.fold(transport.clipTimeAt(t))(c => captured.binding.clipTimeAt(c - 1))
      def pose(): js.Array[Double] =
        mixers.foreach(_.setTime(clipTimeNow(now())))
        val out = js.Array[Double]()
        dancerMixers.foreach { (_, root, _, _) =>
          bonesOf(root).foreach { b =>
            val q = b.quaternion
            out.push(q.x.asInstanceOf[Double], q.y.asInstanceOf[Double], q.z.asInstanceOf[Double], q.w.asInstanceOf[Double])
          }
          val hips = bonesOf(root).headOption
          hips.foreach(h => out.push(h.position.x.asInstanceOf[Double], h.position.y.asInstanceOf[Double], h.position.z.asInstanceOf[Double]))
        }
        out
      dom.window.asInstanceOf[js.Dynamic].salsaMocapSpikeTest = literal(
        seek = (p: Double) => { held = None; status.held = null; transport = transport.seek(p, now()); resetAudio(); syncHud(); frame(false) },
        pose = () => pose(),
        rig = () => rig(),
        positionNow = () => transport.positionAt(now())
      )

      def frame(loop: Boolean = true): Unit =
        val t        = now()
        val clipTime = clipTimeNow(t)
        val count    = held.fold(transport.countAt(t))(_.toInt)
        mixers.foreach(_.setTime(clipTime))
        val (next, ticks) = if audio.enabled then cursor.pump(transport.activePlayback, t) else (CaptureAudioCursor(), Vector.empty)
        cursor = next
        val scheduled = audio.schedule(ticks, t)
        scheduled.foreach { (tick, file) =>
          // the sound's count must be the count the same playback shows at that instant
          if transport.playback.countAt(tick.time + 1e-6) != tick.figureCount then lockErrors += 1
          if recent.length >= 48 then recent.shift()
          recent.push(literal(time = tick.time, position = tick.position, count = tick.figureCount, step = tick.step, file = file))
        }
        val bar  = settings.barAt(clipTime)
        val pass = transport.passAt(t)
        status.clipTime = clipTime; status.count = count; status.frame = captured.clip.frameAt(clipTime)
        status.bar = bar; status.pass = pass; status.playing = transport.playing
        status.audio = literal(enabled = audio.enabled, ready = audio.ready, gain = audio.gain,
          scheduled = audio.scheduledCount, lockErrors = lockErrors, recent = recent)
        el[dom.html.Span]("ind-bar").textContent = s"Bar ${bar}"
        val cells = dom.document.querySelectorAll(".count-cell")
        (0 until cells.length).foreach(i => cells(i).classList.toggle("active", i + 1 == count))
        el[dom.html.Span]("ind-text").textContent =
          f"Count ${count} | counts ${captured.playedCounts.first}-${captured.playedCounts.last} | pass ${pass} | ${transport.bpm}%.0f bpm (video ${captured.binding.sourceBpm}%.1f) | clip ${clipTime}%.2f s | frame ${captured.clip.frameAt(clipTime)}"
        info.textContent = f"${captured.name} | ${SpikeSettings.describe(captured)} | count ${count} | ${transport.bpm}%.0f bpm | clip ${clipTime}%.2f s"
        renderer.render(scene, camera)
        if loop then dom.window.requestAnimationFrame(_ => frame())
      frame()
    }.recover { case e => status.error = e.toString; info.textContent = s"Could not load ${captured0.clip.asset}: ${e}" }

  private def now(): Double = dom.window.performance.now() / 1000.0
