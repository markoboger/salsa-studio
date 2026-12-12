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
  private val storedState = Option(dom.window.sessionStorage.getItem(PlaybackState.StorageKey))
  private val saved = storedState
    .flatMap(PlaybackState.decode)
    .getOrElse(PlaybackState.Default)

  private var bpm: Double         = saved.bpm
  private var timing: Timing      = saved.timing
  private var figure: Figure      = Figures.byName(saved.figure).getOrElse(Figures.all.head)
  /** Fresh start: the closed stance (lead-in beat -1), slider 0. */
  private var pausedBeat: Double  = if storedState.isDefined then saved.beat else -1.0
  /** The position chosen in the dropdown (None: "Play figure"). It stays selected while the dance plays. */
  private var selectedPosition: Option[Position] = saved.position
  /** A static position shown instead of the figure (None: the figure plays). */
  private var staticPosition: Option[Position] = saved.position
  /** The pure model of the panel selections (UiState), kept in sync for the transitions and tests. */
  private var ui: UiState = UiState(position = saved.position)
  /** Which mannequins are shown (visibility only). */
  private var visibility: DancerVisibility = saved.visibility
  /** Planes of the leader's left and right hand; the static position's solver moves the hands to them. */
  private var planes: HandPlanes = saved.planes
  /** Heel states per foot and dancer (rendering only). */
  private var heels: CoupleHeels = saved.heels
  /** The hold chosen in the "Handhaltung" dropdown (selection only; usable only while Position is Open). */
  private var handHold: HandHold = saved.handHold
  /** The direction chosen in the "Richtung" dropdown (usable only while the Step is Koordination). */
  private var travel: CoordinationTravel = saved.travel
  /** The figure option chosen in the Figur dropdown (FigureTree; danced only in Open). */
  private var figureVariant: FigureVariant = saved.variant
  /** Figure/posture dropdowns changed while playing wait for the next bar boundary (BarSwitch); paused: applied at once. */
  private var barSwitch: BarSwitch = BarSwitch(Selection(saved.timing, Figures.byName(saved.figure).getOrElse(Figures.all.head).name, saved.position, saved.handHold, saved.travel, saved.variant))
  /** The static position the current dance was started from (None: the figure plays on its own). Stop returns to it. */
  private var clock: Option[BeatClock] = None // Some while playing
  private var player: TimelinePlayer   = compile()
  private val audio                    = ClickPlayer()
  /** The rhythm section (instrument strip on the right edge), on the same audio clock as the click track. */
  private val band                     = InstrumentPlayer(audio)
  private val bandStrip                = InstrumentStrip(band)

  /** Danced from the retained static pose when there is one (position, planes, heels), else the figure as defined. */
  /** The position the dance is danced from: the start pose's position, also after a reload while dancing. */
  private def dancePosition: Option[Position] = if staticPosition.isDefined then None else selectedPosition

  /** Every dance gets the lead-in from the closed stance (beat -1), so the scrubber can show the opening half step;
    * from beat 0 on the poses are those of the plain figure (see PlayStart).
    */
  private def compile(): TimelinePlayer =
    val startPosition = dancePosition.orElse(figure.segments.headOption.map(_.position))
    val danced        = Koordination.withTravel(figure, travel) // the Koordination travels forward / backward with "Richtung"
    startPosition.flatMap(p => PlayStart.player(danced, timing, p, planes, heels).toOption)
      .getOrElse(TimelinePlayer(Timeline.compileOrThrow(danced, timing)))

  /** What the audio device adds between the scheduled time and the sound leaving it (AudioContext.outputLatency; 0 where
    * the browser does not report it).
    */
  private def outputLatency: Double =
    if !audio.started then 0.0
    else audio.context.asInstanceOf[js.Dynamic].outputLatency.asInstanceOf[js.UndefOr[Double]].toOption.getOrElse(0.0)

  /** The beat on screen: the beat that is being heard now (Transport.visualBeat), so the foot lands when the click sounds. */
  private def currentBeat: Double = clock.fold(pausedBeat)(c => Transport.visualBeat(c, audio.now, outputLatency))

  // ---------- scene ----------
  private val scene = Scene()
  scene.background = Color(0x1d2230)
  private val camera   = PerspectiveCamera(45, 1, 0.05, 100)
  private val renderer = WebGLRenderer(js.Dynamic.literal(antialias = true))
  private val controls = OrbitControls(camera, renderer.domElement)
  private val leader   = Mannequin(0x3b7be0, skirt = false)
  private val follower = Mannequin(0xe2555f, skirt = true, salsa.engine.TorsoShape.Follower)
  /** Foot waves (rings on the floor on the counts the feet take the weight), a view of the beat; see FootWaveView. */
  private val footWaves = FootWaveView(leader.root, follower.root)

  /** The parquet floor; it follows a travelling dance in whole checkerboard periods (TravelView). */
  private lazy val floorMesh = ParquetFloorView.mesh(FloorGrid.default)
  /** The travel offset the camera and floor currently follow (TravelView); zero unless the Koordination travels. */
  private var shownTravel: Vec2 = Vec2(0, 0)

  /** Moves camera and target with the couple's travel, and the floor in whole periods (TravelView). */
  private def followTravel(now: Vec2): Unit =
    val d = TravelView.cameraDelta(shownTravel, now)
    if d.length > 1e-9 then
      camera.position.x = camera.position.x + d.x
      camera.position.z = camera.position.z + d.z
      controls.target.x = controls.target.x + d.x
      controls.target.z = controls.target.z + d.z
      shownTravel = now
      val f = TravelView.floorOffset(now)
      floorMesh.position.x = f.x
      floorMesh.position.z = f.z

  private def buildScene(): Unit =
    scene.add(HemisphereLight(0xdfe8ff, 0x3a3020, 1.6))
    val sun = DirectionalLight(0xffffff, 2.2)
    sun.position.set(3, 6, 4)
    scene.add(sun)
    // wooden parquet checkerboard on the 0.24 m grid cells (ParquetFloorView / engine ParquetFloor)
    scene.add(floorMesh)
    // same extent and centre as before; cell = one foot length, orientation only; feet are not aligned to lines
    val gridSpec = FloorGrid.default
    val grid = GridHelper(gridSpec.size, gridSpec.divisions, 0x8890a8, 0x555b6e)
    grid.position.y = 0.001
    grid.visible = false // the parquet cell seams mark the grid lines; the yellow slot line stays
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
  private val stopButton = el[html.Button]("button", "preset", "Stop")
  private val bpmSlider  = el[html.Input]("input")
  private val bpmLabel   = el[html.Span]("span", "bpm")
  private val timingSel  = el[html.Select]("select")
  private val figureSel  = el[html.Select]("select")
  private val positionSel = el[html.Select]("select")
  /** "Handhaltung": between the Position and the Step selector; disabled unless Position is Open. */
  private val handHoldSel = el[html.Select]("select")
  /** "Richtung": right after the Step selector; disabled unless the Step is Koordination. */
  private val travelSel = el[html.Select]("select")
  /** Figur: right after Handhaltung; options from the FigureTree; disabled unless Position is Open. */
  private val variantSel = el[html.Select]("select")
  /** Segmented group of three toggle buttons (Both, Leader, Follower); exactly one is active. */
  private val visibilityGroup = el[html.Div]("div", "segmented")
  private val visibilityButtons: Map[DancerVisibility, html.Button] =
    DancerVisibility.values.map(v => v -> el[html.Button]("button", "segment", v.label)).toMap
  // ---------- transport bar (bottom edge): Play, beats 1-8, scrubber ----------
  private val transportBar   = el[html.Div]("div", "transport")
  private val transportPlay  = el[html.Button]("button", "play", "Play")
  /** Small play icon in the top bar (triangle only); it clicks the same Play button as the bottom bar. */
  private val topPlayButton  = el[html.Button]("button", "top-play")
  private val beatButtons: Vector[html.Button] =
    Vector.tabulate(Transport.Counts)(i => el[html.Button]("button", "beat", (i + 1).toString))
  private val scrubber       = el[html.Input]("input", "scrubber")
  private val scrubberReadout = el[html.Span]("span", "readout", Transport.readout(0.0))
  /** Speed control right of the scrubber: one button per preset in Transport.BpmPresets. */
  private val tempoGroup = el[html.Div]("div", "segmented tempo")
  private val tempoButtons: Vector[(Double, html.Button)] =
    Transport.BpmPresets.map(p => p -> el[html.Button]("button", "segment", p.toInt.toString))

  private def applyTempoButtons(): Unit =
    tempoButtons.foreach { (p, b) =>
      val active = p == bpm
      b.className = if active then "segment active" else "segment"
      b.setAttribute("aria-pressed", active.toString)
    }
  private var shownActiveCount: Option[Int] = None

  private val AutoValue = "auto"

  private def applyVisibility(): Unit =
    leader.root.visible = visibility.shows(Dancer.Leader)
    follower.root.visible = visibility.shows(Dancer.Follower)
    visibilityButtons.foreach { (v, b) =>
      val active = v == visibility
      b.className = if active then "segment active" else "segment"
      b.setAttribute("aria-pressed", active.toString)
    }

  /** The holds shown for the current selection: the static position's default holds carrying the chosen planes
    * (model state for display; the pose is still solved from the position's own defaults).
    */
  private def displayedHolds: Option[Holds] = staticPosition.map(_.defaults.copy(planes = planes))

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
    Timing.values.foreach { t =>
      val o = el[html.Option]("option", text = t.toString); o.value = t.toString; timingSel.appendChild(o)
    }
    timingSel.value = timing.toString
    timingSel.onchange = _ => changeSelection { timing = Timing.valueOf(timingSel.value); player = compile() }
    Figures.all.foreach { f =>
      val o = el[html.Option]("option", text = f.name); o.value = f.name; figureSel.appendChild(o)
    }
    figureSel.value = figure.name
    figureSel.onchange = _ => changeSelection {
      figure = Figures.all.find(_.name == figureSel.value).getOrElse(figure); player = compile()
    }
    val none = el[html.Option]("option", text = "\u2014 Play figure \u2014"); none.value = ""; positionSel.appendChild(none)
    Position.values.foreach { p =>
      val o = el[html.Option]("option", text = p.toString); o.value = p.toString; positionSel.appendChild(o)
    }
    positionSel.value = selectedPosition.fold("")(_.toString)
    positionSel.onchange = _ => changeSelection(selectPosition(Position.values.find(_.toString == positionSel.value)))
    HandHoldChoice.Options.foreach { (h, label) =>
      val o = el[html.Option]("option", text = label); o.value = HandHoldChoice.value(h); handHoldSel.appendChild(o)
    }
    handHoldSel.value = HandHoldChoice.value(handHold)
    handHoldSel.onchange = _ => changeSelection(HandHoldChoice.parse(handHoldSel.value).foreach(h => handHold = h))
    FigureTree.Default.options(handHold).foreach { n =>
      val o = el[html.Option]("option", text = n.label); o.value = FigureTree.value(n.variant); variantSel.appendChild(o)
    }
    variantSel.value = FigureTree.value(figureVariant)
    variantSel.onchange = _ => changeSelection(FigureTree.parse(variantSel.value).foreach(v => figureVariant = v))
    applyHandHoldAvailability()
    TravelChoice.Options.foreach { (t, label) =>
      val o = el[html.Option]("option", text = label); o.value = TravelChoice.value(t); travelSel.appendChild(o)
    }
    travelSel.value = TravelChoice.value(travel)
    travelSel.onchange = _ => changeSelection { TravelChoice.parse(travelSel.value).foreach(t => travel = t); player = compile() }
    applyTravelAvailability()
    visibilityGroup.setAttribute("role", "group")
    visibilityGroup.setAttribute("aria-label", "Visible dancers")
    DancerVisibility.values.foreach { v =>
      val b = visibilityButtons(v)
      b.setAttribute("type", "button")
      b.onclick = _ => { visibility = v; applyVisibility() }
      visibilityGroup.appendChild(b)
    }
    applyVisibility()
    playButton.onclick = _ =>
      // Play from a displayed static pose keeps it as the start pose; Play after Pause just resumes.
      staticPosition.foreach(p => if clock.isEmpty then startFromStatic(p))
      ui = UiState.play(ui)
      togglePlay()
    stopButton.onclick = _ => stop()
    // Play, Stop and the tempo controls live in the bottom bar now; the top panel keeps timing, figure and the rest.
    // One horizontal row (TopBar.Items): Salsa Studio, On One (timing), Position, Step (figure), play icon, Lieder (visibility).
    // The hand plane and heel controls were only for testing and are gone; planes and heels keep their saved values.
    val topBarElements: Map[TopBar.Item, html.Element] = Map(
      TopBar.Item.Title      -> title,
      TopBar.Item.Timing     -> timingSel,
      TopBar.Item.Position   -> positionSel,
      TopBar.Item.HandHold   -> handHoldSel,
      TopBar.Item.Variation  -> variantSel,
      TopBar.Item.Figure     -> figureSel,
      TopBar.Item.Travel     -> travelSel,
      TopBar.Item.Play       -> topPlayButton,
      TopBar.Item.Visibility -> visibilityGroup)
    timingSel.setAttribute("aria-label", TopBar.Item.Timing.label)
    positionSel.setAttribute("aria-label", TopBar.Item.Position.label)
    figureSel.setAttribute("aria-label", TopBar.Item.Figure.label)
    handHoldSel.setAttribute("aria-label", TopBar.Item.HandHold.label)
    handHoldSel.title = TopBar.Item.HandHold.label
    travelSel.setAttribute("aria-label", TopBar.Item.Travel.label)
    travelSel.title = TopBar.Item.Travel.label
    variantSel.setAttribute("aria-label", TopBar.Item.Variation.label)
    variantSel.title = TopBar.Item.Variation.label
    panel.classList.add("topbar")
    TopBar.Items.foreach(i => panel.appendChild(topBarElements(i)))
    buildTransport()
    app.append(panel, countView, transportBar)
    app.appendChild(bandStrip.element)
    updateBpmLabel()

  /** Wires the bottom bar. Play is the panel's Play button (same behaviour, resumes from the shown beat); a beat
    * button or the scrubber pauses at that beat's exact pose (Transport).
    */
  private def buildTransport(): Unit =
    transportBar.setAttribute("role", "group")
    transportBar.setAttribute("aria-label", "Playback controls")
    transportPlay.setAttribute("type", "button")
    transportPlay.onclick = _ => playButton.click()
    topPlayButton.setAttribute("type", "button")
    topPlayButton.setAttribute("aria-label", TopBar.Item.Play.label)
    topPlayButton.title = TopBar.Item.Play.label
    topPlayButton.onclick = _ => playButton.click() // exactly the action of the bottom Play button
    transportBar.appendChild(transportPlay)
    stopButton.setAttribute("type", "button")
    transportBar.appendChild(stopButton)
    val beatGroup = el[html.Div]("div", "segmented beats")
    beatButtons.zipWithIndex.foreach { (b, i) =>
      val count = i + 1
      b.setAttribute("type", "button")
      b.setAttribute("data-count", count.toString)
      b.title = s"Pause at count $count"
      b.onclick = _ => goToBeat(Transport().goToCount(count))
      beatGroup.appendChild(b)
    }
    transportBar.appendChild(beatGroup)
    scrubber.setAttribute("type", "range")
    scrubber.setAttribute("aria-label", "Position in the 8-count")
    scrubber.min = "0"
    scrubber.max = Transport.SliderMax.toString
    scrubber.step = "1"
    scrubber.value = Transport.sliderOfBeat(pausedBeat).toString
    // grabbing the slider pauses a running dance right where it is
    scrubber.addEventListener("pointerdown", (_: dom.Event) => if clock.isDefined then pauseHere())
    scrubber.oninput = _ => goToBeat(Transport().scrubTo(scrubber.value.toDouble))
    scrubber.setAttribute("aria-valuemin", "0")
    scrubber.setAttribute("aria-valuemax", Transport.Counts.toString)
    val scrubStart = el[html.Span]("span", "scale-label", "0")
    val scrubEnd   = el[html.Span]("span", "scale-label", Transport.Counts.toString)
    tempoGroup.setAttribute("role", "group")
    tempoGroup.setAttribute("aria-label", "Tempo in BPM")
    tempoButtons.foreach { (p, b) =>
      b.setAttribute("type", "button")
      b.title = s"${p.toInt} BPM"
      b.onclick = _ => setBpm(p) // keeps the current beat: setBpm re-anchors the clock
      tempoGroup.appendChild(b)
    }
    bpmSlider.className = "bpm-slider"
    bpmSlider.setAttribute("aria-label", "Tempo in BPM")
    transportBar.append(scrubStart, scrubber, scrubEnd, scrubberReadout, el[html.Span]("span", "tempo-label", "BPM"), tempoGroup, bpmSlider, bpmLabel)
    applyTempoButtons()

  /** Pauses a running dance at the beat it has reached (the ending, if any, stays pending). */
  private def pauseHere(): Unit =
    ui = UiState.pause(ui)
    if clock.isDefined then togglePlay()

  /** Applies a paused transport position: shows that beat's pose. A pending Stop ending is cancelled (press Stop again),
    * and from a displayed static position the dance starts from it, paused, as Play would start it.
    */
  private def goToBeat(t: Transport): Unit =
    endAt = None
    staticPosition.foreach(p => startFromStatic(p))
    ui = UiState.pause(ui)
    if clock.isDefined then togglePlay()
    pausedBeat = t.beat
    player = player.withOrigin(0.0) // a beat button / the scrubber shows the first bar: the travel starts over

  /** Keeps the bottom bar in step with the dance: Play label, scrubber position, readout, highlighted count. */
  private def updateTransport(): Unit =
    if transportPlay.textContent != playButton.textContent then transportPlay.textContent = playButton.textContent
    val beat = if staticPosition.isDefined then -1.0 else currentBeat // the static pose is the closed stance: slider 0
    // leave the slider alone while it already shows this beat (beat 8 and beat 0 are the same pose)
    if Transport.sliderOfBeat(Transport.beatOfSlider(scrubber.value.toDouble)) != Transport.sliderOfBeat(beat) then
      scrubber.value = Transport.sliderOfBeat(beat).toString
    val shown = Transport.beatOfSlider(scrubber.value.toDouble)
    val text = Transport.readout(Transport.positionOfSlider(scrubber.value.toDouble)) // slider position 0 to 8
    if scrubberReadout.textContent != text then scrubberReadout.textContent = text
    val active = if staticPosition.isDefined then None else Transport.countAt(beat)
    if active != shownActiveCount then
      shownActiveCount = active
      beatButtons.zipWithIndex.foreach { (b, i) =>
        val on = active.contains(i + 1)
        b.className = if on then "beat active" else "beat"
        b.setAttribute("aria-pressed", on.toString)
      }

  private def updateBpmLabel(): Unit = bpmLabel.textContent = s"${bpm.toInt} BPM"

  private def setBpm(value: Double): Unit =
    bpm = Tempo.clamp(value)
    bpmSlider.value = bpm.toInt.toString
    clock = clock.map(_.withBpm(bpm, audio.now))
    updateBpmLabel()
    applyTempoButtons()

  /** Shows a static position (pausing playback) or, with None, returns to the figure. */
  private def selectPosition(p: Option[Position]): Unit =
    endAt = None
    if p.isDefined && clock.isDefined then togglePlay()
    ui = UiState.selectPosition(ui, p)
    selectedPosition = p
    staticPosition = p
    player = compile()
    positionSel.value = p.fold("")(_.toString)
    applyHandHoldAvailability()

  // ---------- deferred apply of the figure/posture dropdowns (BarSwitch) ----------
  // Included: On One (timing), Position, Handhaltung and Step (figure): they change what is danced. Not included:
  // Lieder / visible dancers (view only), tempo, the sound switches, the play/transport buttons.

  /** The selection the dance runs with now. */
  private def appliedSelection: Selection = Selection(timing, figure.name, selectedPosition, handHold, travel, figureVariant)

  /** The selection the four dropdowns show now. */
  private def shownSelection: Selection = Selection(
    Timing.valueOf(timingSel.value), figureSel.value,
    Position.values.find(_.toString == positionSel.value),
    HandHoldChoice.parse(handHoldSel.value).getOrElse(handHold),
    TravelChoice.parse(travelSel.value).getOrElse(travel),
    FigureTree.parse(variantSel.value).getOrElse(figureVariant))

  /** A dropdown changed. Playing: the choice becomes the pending selection, applied at the next bar boundary (the
    * dropdown already shows it). Not playing: applied at once (immediate), as before.
    */
  private def changeSelection(immediate: => Unit): Unit =
    if clock.isDefined then
      barSwitch = barSwitch.withApplied(appliedSelection).choose(shownSelection, playing = true)
    else
      immediate
      barSwitch = BarSwitch(appliedSelection)
    showPending()

  private def showPending(): Unit =
    val a = barSwitch.applied
    val p = barSwitch.pending
    PendingSelectionView.mark(timingSel, p.exists(_.timing != a.timing))
    PendingSelectionView.mark(figureSel, p.exists(_.figure != a.figure))
    PendingSelectionView.mark(positionSel, p.exists(_.position != a.position))
    PendingSelectionView.mark(handHoldSel, p.exists(_.handHold != a.handHold))
    PendingSelectionView.mark(travelSel, p.exists(_.travel != a.travel))
    PendingSelectionView.mark(variantSel, p.exists(_.variant != a.variant))
    applyHandHoldAvailability()
    applyTravelAvailability()

  /** Switches the dance to the selection at the bar boundary: only the player is replaced; the clock, the beat, the music
    * and the count voice are not touched (every figure is a function of the beat, which is count 1 here).
    */
  private def applyAtBar(s: Selection): Unit =
    timing = s.timing
    figure = Figures.all.find(_.name == s.figure).getOrElse(figure)
    handHold = s.handHold
    travel = s.travel
    figureVariant = s.variant
    selectedPosition = s.position
    staticPosition = None
    // a travelling Koordination counts its bars from this bar: it starts travelling from where the couple stands
    player = compile().withOrigin(math.floor(currentBeat / Transport.Counts) * Transport.Counts)

  /** Feeds the beat on screen to the BarSwitch (every frame and every 25 ms, so a hidden tab switches too). */
  private def tickBarSwitch(): Unit =
    if clock.isDefined then
      val (next, applied) = barSwitch.withApplied(appliedSelection).tick(currentBeat)
      barSwitch = next
      applied.foreach { s => applyAtBar(s); showPending() }

  /** Pause or Stop: a pending selection is applied at once, as for a change made while paused. */
  private def flushPending(): Unit =
    val (_, flushed) = barSwitch.withApplied(appliedSelection).paused
    flushed.foreach { s =>
      timing = s.timing
      figure = Figures.all.find(_.name == s.figure).getOrElse(figure)
      handHold = s.handHold
      travel = s.travel
      figureVariant = s.variant
      if s.position != selectedPosition then selectPosition(s.position) else player = compile()
    }
    barSwitch = BarSwitch(appliedSelection)
    showPending()

  /** Enables "Richtung" only while the Step dropdown shows Koordination; the chosen direction is kept while disabled. */
  private def applyTravelAvailability(): Unit =
    travelSel.disabled = TravelChoice.isDisabled(if clock.isDefined then barSwitch.shown.figure else figure.name)

  /** Enables "Handhaltung" only while the Position dropdown shows Open; the chosen hold is kept while disabled. */
  private def applyHandHoldAvailability(): Unit =
    handHoldSel.disabled = HandHoldChoice.isDisabled(if clock.isDefined then barSwitch.shown.position else selectedPosition)
    variantSel.disabled = FigureTree.isDisabled(if clock.isDefined then barSwitch.shown.position else selectedPosition) // Figur: like Handhaltung

  /** The displayed static pose becomes the start pose of the dance: one lead-in beat (beat -1 shows the pose
    * exactly) leads into the first step. Planes, heels and visibility stay as they are.
    */
  private def startFromStatic(p: Position): Unit =
    endAt = None
    selectedPosition = Some(p)
    staticPosition = None
    player = compile()
    pausedBeat = if player.leadIn.isDefined then -player.LeadInBeats else 0.0
    // the dropdown keeps showing the position the dance starts from
    applyHandHoldAvailability()

  /** Stop: halts playback and returns to the start pose (the static view of the position the dance began from);
    * without such a start the figure rewinds to beat 0. Pause (the Play button while playing) keeps the beat.
    */
  private def stop(): Unit =
    val beat = currentBeat
    // only a dance started from a static position ends with the closing step; the plain figure rewinds as before
    if clock.isDefined && dancePosition.isDefined && player.leadIn.isDefined && endAt.isEmpty && beat >= -player.LeadInBeats then
      // a dance from a static pose ends with its 8-count, then the closing half step back to the closed stance
      endAt = Some(player.endBeatAfter(math.max(beat, 0.0)))
    else finishStop()

  /** The beat on which the closing step back to the start pose begins (Stop pressed while dancing); None: not ending. */
  private var endAt: Option[Double] = None

  private def finishStop(): Unit =
    endAt = None
    if clock.isDefined then togglePlay()
    ui = UiState.stop(ui)
    dancePosition match
      case Some(p) => selectPosition(Some(p))
      case None    => pausedBeat = -1.0 // back to the closed stance, slider 0

  private def togglePlay(): Unit = clock match
    case Some(c) =>
      pausedBeat = currentBeat // the beat on screen, so pausing does not jump
      clock = None
      playButton.textContent = "Play"
      band.countVoice.restart() // Pause: pending words stop now; the next Play continues with the beat it resumes on
      flushPending()
    case None =>
      val ctx = audio.context // created on this click = user gesture
      ctx.resume()
      val start = ctx.currentTime + 0.08
      clock = Some(BeatClock.start(bpm, start, pausedBeat))
      audio.reset(start)
      barSwitch = barSwitch.started // the bars are counted from this Play's first beat; the count voice just follows the clock
      playButton.textContent = "Pause"

  private def save(): Unit =
    val cam = CameraState(
      Vec3(camera.position.x, camera.position.y, camera.position.z),
      Vec3(controls.target.x, controls.target.y, controls.target.z))
    val state = PlaybackState(bpm, currentBeat, timing, figure.name, Some(cam), selectedPosition, visibility, planes, heels, handHold, travel, figureVariant)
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
    dom.window.setInterval(() => { band.pump(clock); bandStrip.publish() }, 25) // silent while paused (clock None)
    dom.window.setInterval(() => tickBarSwitch(), 25)
    dom.window.setInterval(() => save(), 500)
    renderer.setAnimationLoop { (_: Double) =>
      val (count, shownFigure) = staticPosition match
        case Some(p) =>
          val scene = StaticPose.of(p, planes, heels, Some(handHold)) // in Open the hand hold drives the arms
          leader.update(scene.leader)
          follower.update(scene.follower)
          footWaves.hide()
          followTravel(Vec2(0, 0))
          countView.textContent = "-"
          countView.className = "count"
          (0, p.toString)
        case None =>
          tickBarSwitch() // a pending figure change switches here, at the bar boundary, before this frame's pose is computed
          if Transport.endingDone(endAt, currentBeat, player.EndBeats) then finishStop() // only an explicit Stop ends the dance
          val pose = player.poseAt(currentBeat, endAt, heels, Some(handHold), figureVariant) // the chosen heels, with the planted back foot raised on forward steps
          leader.update(pose.leader)
          follower.update(pose.follower)
          footWaves.show(player, pose, currentBeat, endAt)
          followTravel(player.travelAt(currentBeat, endAt)) // Adelante / Atras: camera and floor follow the couple
          countView.textContent = pose.count.toString
          countView.className = if pose.count == 1 || pose.count == 5 then "count accent" else "count"
          (pose.count, figure.name)
      controls.update()
      updateTransport()
      renderer.render(scene, camera)
      frames += 1
      dom.window.asInstanceOf[js.Dynamic].salsaStudio =
        js.Dynamic.literal(
          frames = frames, beat = currentBeat, playing = clock.isDefined, count = count, figure = shownFigure, timing = timing.toString,
          position = selectedPosition.fold("")(_.toString),
          staticView = staticPosition.fold("")(_.toString),
          pendingFigure = barSwitch.pending.fold("")(_.figure),
          pendingTiming = barSwitch.pending.fold("")(_.timing.toString),
          pendingPosition = barSwitch.pending.flatMap(_.position).fold("")(_.toString),
          pendingHandHold = barSwitch.pending.fold("")(p => HandHoldChoice.value(p.handHold)),
          visibility = visibility.toString,
          handHold = HandHoldChoice.value(handHold),
          handHoldDisabled = handHoldSel.disabled,
          travel = TravelChoice.value(travel),
          travelDisabled = travelSel.disabled,
          variant = FigureTree.value(figureVariant),
          variantDisabled = variantSel.disabled,
          pendingVariant = barSwitch.pending.fold("")(p => FigureTree.value(p.variant)),
          pendingTravel = barSwitch.pending.fold("")(p => TravelChoice.value(p.travel)),
          leftPlane = displayedHolds.flatMap(_.plane(Hand.Left)).fold(AutoValue)(_.toString),
          rightPlane = displayedHolds.flatMap(_.plane(Hand.Right)).fold(AutoValue)(_.toString))
    }
