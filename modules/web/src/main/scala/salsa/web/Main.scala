package salsa.web

import org.scalajs.dom
import org.scalajs.dom.{document, html}
import salsa.dsl.*
import salsa.engine.*
import salsa.engine.music.{ClipAudioManifest, MusicMode, MusicSync, SongCatalog}
import salsa.figures.{CapturedFigures, Figures}
import salsa.web.three.*
import scala.scalajs.js

object Main:
  def main(args: Array[String]): Unit =
    if document.readyState == dom.DocumentReadyState.loading then
      document.addEventListener("DOMContentLoaded", (_: dom.Event) => App().start())
    else App().start()

final class App:
  // older playback keys (FlowHMR as former default) are dropped; only the current v4 key is read
  PlaybackState.LegacyStorageKeys.foreach(k => dom.window.sessionStorage.removeItem(k))
  private val storedState = Option(dom.window.sessionStorage.getItem(PlaybackState.StorageKey))
  /** Stored state under the current (v4) key, or a fresh start; always with Body = PromptHMR (PlaybackState.startup). */
  private val saved = PlaybackState.startup(storedState)

  /** Startup body: always PromptHMR (Marko, 2026-12-27), also after a reload, unless the URL picks a body. */
  private val initialCapture: CaptureSettings =
    CaptureSettings.withQueryOverride(saved.capture, dom.window.location.search)
  private var bpm: Double         =
    if storedState.isDefined then saved.bpm
    else if initialCapture.active then CaptureSettings.EntryBpm
    else saved.bpm
  private var timing: Timing      = saved.timing
  private var figure: Figure      = Figures.byName(saved.figure).getOrElse(Figures.all.head)
  /** Fresh start: count 1 (beat 0) for capture models, or closed stance (lead-in beat -1) for procedural models. */
  private var pausedBeat: Double  =
    if storedState.isDefined then saved.beat
    else if initialCapture.active then 0.0
    else -1.0
  /** Body model and capture controls (Transport.capture, CaptureSettings): FlowHMR (Clothed, Capture) by default.
    * A capture model replaces the procedural dancers with its GLB, driven by the same beat clock as band and count voice.
    */
  private var transport: Transport = Transport(capture = initialCapture)
  private def capture: CaptureSettings = transport.capture
  /** Available generated GVHMR training mocap GLBs keyed by YoutubeTrainingClip.id, loaded from /mocap/training/index.json. */
  private var trainingMocapIndex: Map[String, TrainingMocapEntry] = Map.empty
  /** Available converted PromptHMR training mocap GLBs keyed by YoutubeTrainingClip.id, from /mocap/training_prompthmr/index.json. */
  private var promptHmrTrainingIndex: Map[String, TrainingMocapEntry] = Map.empty
  /** Per-clip Takt calibration (music tempo + Count 1 on the leader's left-foot break), from /mocap/clip_takt.json. */
  private var clipTakts: Map[String, ClipTakt] = Map.empty

  /** Dance Dojo / further Library of Dance clips exist only as PromptHMR GLBs: they show those under every capture
    * body model (fallback), even under a procedural body model such as SMPL-X Neutral (Clothed).
    */
  private def showsExtraClip(c: YoutubeTrainingClip, s: CaptureSettings): Boolean =
    ExtraTrainingClips.isExtraClipId(c.id) && (s.model.isCapture || s.model == BodyModel.SmplxClothed)

  private def capturedOf(s: CaptureSettings): Option[CapturedFigure] =
    Option(youtubeClip).flatten match
      case Some(c) =>
        if s.model.isCapture || showsExtraClip(c, s) then
          PromptHmrTrainingIndex.entryFor(c.id, s.model, trainingMocapIndex, promptHmrTrainingIndex).map { entry =>
            val base = ClipTakt.applyTo(
              TrainingMocapIndex.toCapturedFigureCoveringClip(c, entry, Figures.basicStep),
              clipTakts.get(c.id)
            )
            if s.mirrored then base.mirrored else base
          }
        else None
      case None =>
        s.model.source.map(src => s.applyTo(CapturedFigures.forTake(src, s.take.id)))
  /** The captured figure shown (None: procedural dancers). */
  private var captured: Option[CapturedFigure] = capturedOf(initialCapture)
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
  private val renderer = WebGLRenderer(js.Dynamic.literal(antialias = true, alpha = true))
  private val controls = OrbitControls(camera, renderer.domElement)
  private val leader   = Mannequin(0x3b7be0, skirt = false)
  private val follower = Mannequin(0xe2555f, skirt = true, salsa.engine.TorsoShape.Follower)
  /** Foot waves (rings on the floor on the counts the feet take the weight), a view of the beat; see FootWaveView. */
  private val footWaves = FootWaveView(leader.root, follower.root)
  /** The footprints of the figure on screen: flat marks on the floor, planned and danced steps of the 8-count for leader
    * and follower (engine Footprints, drawn by FootprintView).
    */
  private val footprintRoot = Group()
  private val footprintView = FootprintView(footprintRoot)
  /** The footprint edit mode ("Edit" button): footprints can be dragged and turned on the floor (FootprintEditor). */
  private var editMode: Boolean = false
  /** Where "Speichern" keeps the footprint edits (localStorage, one versioned entry per figure); loaded on startup. */
  private val footprintStore: FootprintEditStore = LocalStorageFootprintEditStore()
  /** The footprint edits as last saved / loaded (to show unsaved changes on the "Speichern" button). */
  private var savedFootprintEdits: FootprintEdits =
    footprintStore.loadAll(Figures.all.map(_.name) ++ CaptureTake.values.map(_.label))
  /** The edit-mode overrides of the footprints: dancer-local deltas by figure, timing, variant, dancer and beat of the cycle
    * (FootprintEdits). The dance follows them live (dancePlayer): the mannequins step onto the edited spots with the edited
    * foot turn. The figure's own data (DSL) stays as written. Unsaved until "Speichern".
    */
  private var footprintEdits: FootprintEdits = savedFootprintEdits
  private var footprintEditor: Option[FootprintEditor] = None
  private var footprintCache: Option[(Any, Vector[Footprint])] = None

  private var dancePlayerCache: Option[(TimelinePlayer, FootprintEdits, String, TimelinePlayer)] = None
  /** The player that dances: the figure's player with the footprint edits (TimelinePlayer.withFootprintEdits), rebuilt
    * whenever the player, the edits or the figure variant change, so every edit changes the dance immediately.
    */
  private def dancePlayer: TimelinePlayer = dancePlayerCache match
    case Some((p, e, v, d)) if (p eq player) && (e eq footprintEdits) && v == footprintVariant => d
    case _ =>
      val d = player.withFootprintEdits(footprintEdits, footprintVariant)
      dancePlayerCache = Some((player, footprintEdits, footprintVariant, d))
      d
  /** The scene on screen now (for automated checks of where the feet are). */
  private var lastPose: Option[ScenePose] = None

  /** The footprints at a beat; recomputed only when the landed count, the player, the edits or the pose inputs change. */
  private def footprintsAt(beat: Double): Vector[Footprint] =
    val shownBeat = if beat < 0 then -1.0 else math.floor(beat + 1e-9)
    val dp        = dancePlayer
    val key       = (dp, shownBeat, heels, handHold, figureVariant)
    footprintCache match
      case Some((k, prints)) if k == key => prints
      case _ =>
        val prints = Footprints.at(dp, shownBeat, k => dp.poseAt(k.toDouble, None, heels, Some(handHold), figureVariant))
        footprintCache = Some((key, prints))
        prints

  /** The figure variant in the footprint keys: "" unless a figure option (e.g. the Damenrechtsdrehung) is danced in Open. */
  private def footprintVariant: String =
    if FigureTree.isDisabled(selectedPosition) || figureVariant == FigureVariant.NoFigure then "" else FigureTree.value(figureVariant)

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
    // the slot line writes no depth, so the footprints (FootprintLayer, just above the floor) show on it; the mannequins
    // still cover it (it is depth-tested)
    val slot = Mesh(BoxGeometry(6, 0.004, 0.035), MeshStandardMaterial(js.Dynamic.literal(color = 0xf5c542, emissive = 0x6b5210, depthWrite = false)))
    slot.position.y = 0.003
    slot.asInstanceOf[js.Dynamic].renderOrder = 1 // after the floor (it writes no depth, the floor must not overdraw it)
    scene.add(slot)
    for x <- Seq(-3.0, 3.0) do
      val end = Mesh(BoxGeometry(0.035, 0.004, 0.4), MeshStandardMaterial(js.Dynamic.literal(color = 0xf5c542, depthWrite = false)))
      end.position.set(x, 0.003, 0)
      end.asInstanceOf[js.Dynamic].renderOrder = 1
      scene.add(end)
    scene.add(leader.root, follower.root)
    scene.add(footprintRoot) // flat footprints on the floor (FootprintView)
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

  /** The large step counter in the top right is the single play/pause toggle (StepCounterToggle): a play triangle or
    * two pause bars before the count number. Its children are the icon and the number, so the number is written to
    * countNumber (never textContent of the button, which would drop the icon).
    */
  private val countView   = el[html.Button]("button", "count")
  private val countIcon   = el[html.Span]("span", "count-icon")
  private val countNumber = el[html.Span]("span", "count-number", "1")

  /** Writes the shown count (or "-" for a static position) and its accent (counts 1 and 5). */
  private def showCount(text: String, accent: Boolean): Unit =
    if countNumber.textContent != text then countNumber.textContent = text
    countView.classList.toggle("accent", accent)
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
  /** "Edit" (footprint edit mode) and, while it is on, "Zurücksetzen" (drops this figure's footprint edits). */
  private val editGroup  = el[html.Div]("div", "edit-group")
  private val editReset  = el[html.Button]("button", "edit-reset", "Zur\u00fccksetzen")
  /** "Fu\u00dfspuren verschieben" on/off switch directly in the Controls bar (replaces the former "Edit" button). */
  private val footprintMoveBar    = el[html.Div]("div", "edit-align-bar footprint-move-bar")
  private val footprintMoveToggle = el[html.Button]("button", "edit-align-switch", ControlsPanel.moveFootprintsLabel(false))
  private val footprintMoveReset  = el[html.Button]("button", "edit-align-reset footprint-move-reset", "Zur\u00fccksetzen")
  /** "Learn": unifies 3D footprint/pivot edits + board edits into the ML Active-Learning loop (POST /api/ml/retrain). */
  private val saveButton = el[html.Button]("button", "edit-save edit-learn", "Learn")
  private val editPivotBar    = el[html.Div]("div", "edit-pivot-bar")
  private val editPivotTarget = el[html.Span]("span", "edit-pivot-target", "Pivot: \u2014")
  private val editPivotInput  = el[html.Input]("input", "edit-pivot-input")
  private val editPivotBtns   = Vector(-360, -180, -90, 0, 90, 180, 360).map { deg =>
    val lbl = if deg > 0 then "+" + deg + "\u00b0" else deg.toString + "\u00b0"
    val b   = el[html.Button]("button", "edit-pivot-btn", lbl)
    b.setAttribute("type", "button")
    b.setAttribute("data-pivot-deg", deg.toString)
    b
  }
  private val editPivotClear = el[html.Button]("button", "edit-pivot-btn edit-pivot-clear", "Clear")

  /** Persistent per-capture Leader/Follower floor alignment shifts (structured JSON in localStorage). */
  private var dancerAlignments: DancerAlignments =
    try Option(dom.window.localStorage.getItem(DancerAlignmentCodec.StorageKey))
      .flatMap(t => DancerAlignmentCodec.decode(t).toOption).getOrElse(DancerAlignments.Empty)
    catch case _: Throwable => DancerAlignments.Empty
  private var selectedAlignDancer: Dancer = Dancer.Leader
  private lazy val dancerAlignView = DancerAlignView(scene)
  private var dancerAlignEditor: Option[DancerAlignEditor] = None

  private var alignGizmo: AlignGizmoToggle = AlignGizmoToggle.Off

  /** Manual elbow / hand corrections (8 control spheres), per figure, arm and beat; kept in localStorage. */
  private var armEdits: ArmEdits =
    try Option(dom.window.localStorage.getItem(ArmEditCodec.StorageKey)).flatMap(t => ArmEditCodec.decode(t).toOption).getOrElse(ArmEdits.Empty)
    catch case _: Throwable => ArmEdits.Empty
  /** The Edit-mode on/off switch of the arm spheres (same pattern as "Figur verschieben"). */
  private var armToggle: ArmEditToggle = ArmEditToggle.Off
  private val editArmsBar = el[html.Div]("div", "edit-align-bar")
  private val editArmsToggle = el[html.Button]("button", "edit-align-switch", "Edit Arms: Off")
  private val editArmsControls = el[html.Span]("span", "edit-align-controls")
  private val editArmsResetCount = el[html.Button]("button", "edit-align-reset", "Reset Count")
  private val editArmsResetFigure = el[html.Button]("button", "edit-align-reset", "Reset Figure")
  private val editArmsStatus = el[html.Span]("span", "edit-align-label", "")
  private var armEditView: Option[ArmEditView] = None

  /** Magnetic hold attractors: pull palms onto partner's shoulder, shoulder blade, or palms via 2-bone arm IK. */
  private var magnetSettings: MagnetSettings =
    try Option(dom.window.localStorage.getItem(MagnetSettingsCodec.StorageKey)).flatMap(t => MagnetSettingsCodec.decode(t).toOption).getOrElse(MagnetSettings.Default)
    catch case _: Throwable => MagnetSettings.Default
  private var magnetBlend: MagnetBlendState = MagnetBlendState.Empty
  private var lastMagnetTickMs: Double = 0.0
  private var magnetSnapNext: Boolean = true
  private var liveHoldTracker: LiveHoldTracker = LiveHoldTracker.Empty
  private var lastLiveHold: LiveHoldDetection = LiveHoldDetection.Invalid
  private var lastLiveClipKey: String = ""
  private var lastLiveBeat: Double = Double.NaN
  private var lastPainClipKey: String = ""
  private var lastPainResult: PainOptimizationResult = PainOptimizationResult.Empty

  private def staticPainOffsetActive: Boolean =
    staticPosition.isEmpty && capture.active && magnetSettings.autoSpacing && lastPainResult.hasResult

  private def updateCapturePainOptimization(): Unit =
    captured match
      case Some(c) if staticPosition.isEmpty && capture.active && captureStage.ready =>
        val bars    = math.max(1, activeClipBars)
        val painKey = c.clip.asset + "|" + capture.mirrored + "|" + activeFigureName + "|" + bars + "|" + barHoldLabels.hashCode
        if painKey != lastPainClipKey then
          val totalBeats = bars * BarButton.CountsPerBar
          val step       = if totalBeats <= 40 then 0.5 else 1.0
          val nSteps     = math.max(1, math.floor(totalBeats / step).toInt)
          val beats      = Vector.tabulate(nSteps)(i => i * step)
          val times      = beats.map(b => c.clipTimeAt(b))
          captureStage.samplePainPoseFrames(times) match
            case Some(frames) =>
              val tableOpt = lastLeaderTable
              val samples = beats.zip(frames).map { case (b, (t, sites, lTorso, fTorso)) =>
                val idx   = math.max(0, math.floor(b).toInt)
                val bar   = (idx / BarButton.CountsPerBar) + 1
                val count = (idx % BarButton.CountsPerBar) + 1
                val (tPos, tHh) = tableOpt.map(tbl => HoldAttractors.detectHoldAt(tbl, bar, count)).getOrElse((None, None))
                val (pairs, pos) =
                  if ClipHoldAnnotation.applies(activeFigureName) then
                    (ClipHoldAnnotation.pairsFor(activeFigureName, tPos.orElse(Some(Position.Open)), tHh), tPos.orElse(Some(Position.Open)))
                  else CouplePainOptimizer.activePairsForSample(sites, tPos, tHh)
                PainSample(t, sites, pairs, lTorso, fTorso, pos)
              }
              lastPainResult = CouplePainOptimizer.optimize(samples)
              lastPainClipKey = painKey
            case None => ()
        captureStage.setPainOffset(if staticPainOffsetActive then lastPainResult.offset else CoupleOffset.Zero)
      case _ =>
        if lastPainClipKey.nonEmpty then
          lastPainClipKey = ""
          lastPainResult = PainOptimizationResult.Empty
        captureStage.setPainOffset(CoupleOffset.Zero)
  private val magnetWrap       = el[html.Span]("span", "magnet-control-wrap")
  private val magnetToggleBtn  = el[html.Button]("button", "edit-align-switch magnet-toggle-btn", "Magnets: On")
  private val magnetMenuBtn    = el[html.Button]("button", "edit-align-reset magnet-menu-btn", "▾")
  private val magnetPopover    = el[html.Div]("div", "magnet-popover")
  private var magnetPopoverOpen = false
  private val magnetStatusLine = el[html.Div]("div", "magnet-status")
  private val magnetAutoBox    = el[html.Input]("input", "magnet-auto")
  private val magnetMarkersBox = el[html.Input]("input", "magnet-markers")
  private val magnetSpacingBox = el[html.Input]("input", "magnet-spacing")
  private val magnetStrengthIn = el[html.Input]("input", "magnet-strength")
  private val magnetStrengthVal = el[html.Span]("span", "magnet-strength-val", "100%")
  private val magnetResetBtn   = el[html.Button]("button", "edit-align-reset", "Reset")
  private val magnetPairBtns   = scala.collection.mutable.Map.empty[MagnetPair, html.Button]

  private def tableHold(): (Option[Position], Option[HandHold]) =
    lastLeaderTable.map(HoldAttractors.detectHold).getOrElse((None, None))

  private def alignedLivePairs(): Set[MagnetPair] =
    val (tablePos, tableHh) = tableHold()
    LiveHoldDetector.alignWithTable(lastLiveHold.pairs, lastLiveHold.position, tablePos, tableHh)

  private def spotTurnAnnotatedHold: Boolean =
    capture.active && staticPosition.isEmpty && ClipHoldAnnotation.applies(activeFigureName)

  private def detectedHoldState(): (Option[Position], Option[HandHold]) =
    staticPosition match
      case Some(pos) =>
        val hh = if pos == Position.Open then Some(handHold) else None
        (Some(pos), hh)
      case None if spotTurnAnnotatedHold =>
        tableHold()
      case None if capture.active && lastLiveHold.valid =>
        val pairs = alignedLivePairs()
        if pairs == lastLiveHold.pairs then (lastLiveHold.position, lastLiveHold.handHold)
        else LiveHoldDetector.summarizeHold(pairs, Map.empty, None, lastLiveHold.position)
      case None =>
        tableHold()

  private def detectedAutoPairs(): Set[MagnetPair] =
    if spotTurnAnnotatedHold then
      val (pos, hh) = tableHold()
      ClipHoldAnnotation.pairsFor(activeFigureName, pos.orElse(Some(Position.Open)), hh)
    else if staticPosition.isEmpty && capture.active && lastLiveHold.valid then alignedLivePairs()
    else
      val (pos, hh) = detectedHoldState()
      HoldAttractors.pairsFor(pos, hh)

  private def detectionSourceLabel(): String =
    if staticPosition.isDefined then "static"
    else if capture.active && lastLiveHold.valid then "live-3d"
    else "table"


  private def persistMagnetSettings(next: MagnetSettings, snap: Boolean = true): Unit =
    magnetSettings = next
    if snap then magnetSnapNext = true
    try dom.window.localStorage.setItem(MagnetSettingsCodec.StorageKey, MagnetSettingsCodec.encode(next))
    catch case _: Throwable => ()
    syncMagnetUi()

  private def syncMagnetUi(): Unit =
    val (pos, hh) = detectedHoldState()
    val autoPairs = detectedAutoPairs()
    val effective = magnetSettings.effectivePairsFromAuto(autoPairs)
    magnetToggleBtn.textContent = if magnetSettings.enabled then s"Magnets: On (${effective.size})" else "Magnets: Off"
    magnetToggleBtn.className = if magnetSettings.enabled then "edit-align-switch magnet-toggle-btn active" else "edit-align-switch magnet-toggle-btn"
    magnetToggleBtn.setAttribute("aria-pressed", magnetSettings.enabled.toString)
    magnetAutoBox.checked = magnetSettings.autoFromHold
    magnetMarkersBox.checked = magnetSettings.showMarkers
    magnetSpacingBox.checked = magnetSettings.autoSpacing
    val pct = math.rint(magnetSettings.clampedStrength * 100.0).toInt
    magnetStrengthIn.value = pct.toString
    magnetStrengthVal.textContent = s"$pct%"
    magnetResetBtn.disabled = magnetSettings.pairOverrides.isEmpty
    val holdLabel = Vector(pos.map(_.toString), hh.map(HandHoldChoice.label)).flatten.mkString(", ")
    val detText = if holdLabel.isEmpty then "None" else holdLabel
    val liveStats = armEditView.map(_.magnetStatus())
    val painPart =
      if staticPainOffsetActive then
        val bCm = math.rint(lastPainResult.beforeAvgPainCm * 10.0) / 10.0
        val aCm = math.rint(lastPainResult.afterAvgPainCm * 10.0) / 10.0
        s" · Pain $bCm→$aCm cm"
      else ""
    val activeSummary =
      if !magnetSettings.enabled then s"Detected: $detText · Off$painPart"
      else if effective.isEmpty then s"Detected: $detText · 0 active$painPart"
      else s"Detected: $detText · ${effective.size} active$painPart"
    magnetStatusLine.textContent = activeSummary
    MagnetPair.All.foreach { pair =>
      magnetPairBtns.get(pair).foreach { btn =>
        // turquoise = switched on automatically by Auto from hold, yellow = manually overridden by hand
        val visual = magnetSettings.visualState(pair, autoPairs)
        btn.className = ("magnet-pair-pill " + visual.cssClass).trim
        btn.dataset("magnetState") = visual.toString
        btn.title = visual match
          case MagnetVisualState.AutoOn    => pair.label + " · auto from hold"
          case MagnetVisualState.ManualOn  => pair.label + " · manual override: on"
          case MagnetVisualState.ManualOff => pair.label + " · manual override: off"
          case MagnetVisualState.Off       => pair.label
        btn.setAttribute("aria-pressed", visual.isOn.toString)
      }
    }
    // the magnet settings are shown inline in the Controls bar (no popover any more)
    if magnetPopover.classList.contains("magnet-inline") then magnetPopover.style.display = ""
    else magnetPopover.style.display = if magnetPopoverOpen then "block" else "none"
    val _ = liveStats

  /** Learned hold poses per (Position, Handhold), kept in localStorage. */
  private var learnedHolds: LearnedHoldLibrary =
    try Option(dom.window.localStorage.getItem(LearnedHoldCodec.StorageKey)).flatMap(t => LearnedHoldCodec.decode(t).toOption).getOrElse(LearnedHoldLibrary.Empty)
    catch case _: Throwable => LearnedHoldLibrary.Empty
  private val holdPositionSel = el[html.Select]("select", "edit-hold-select")
  private val holdHandHoldSel = el[html.Select]("select", "edit-hold-select")
  private val learnHoldBtn = el[html.Button]("button", "edit-align-reset", "Learn Hold")
  private val applyHoldBtn = el[html.Button]("button", "edit-align-reset", "Apply Hold")
  private val deleteHoldBtn = el[html.Button]("button", "edit-align-reset", "Delete Hold")
  private val exportHoldBtn = el[html.Button]("button", "edit-align-reset", "Export JSON")
  private val holdStatus = el[html.Span]("span", "edit-align-label", "")
  private var holdSelectionTouched = false
  private var holdMessage = ""

  /** Bar headers ("<Position>, <Handhold>") set by Learn Hold / Apply Hold, kept in localStorage. */
  private var barHoldLabels: BarHoldLabels =
    try Option(dom.window.localStorage.getItem(BarHoldLabelCodec.StorageKey)).flatMap(t => BarHoldLabelCodec.decode(t).toOption).getOrElse(BarHoldLabels.Empty)
    catch case _: Throwable => BarHoldLabels.Empty

  private def persistBarHoldLabels(next: BarHoldLabels): Unit =
    if next != barHoldLabels then
      barHoldLabels = next
      try dom.window.localStorage.setItem(BarHoldLabelCodec.StorageKey, BarHoldLabelCodec.encode(next))
      catch case _: Throwable => ()
      leaderboard.forceRebuild()
      followerboard.forceRebuild()

  /** The figure name and bar the Leaderboard / Followerboard show for the current beat. */
  private def currentBoardBar: Option[(String, Int)] =
    lastLeaderTable.map(t => (t.figureName, t.activeBar))

  private def resetArmCount(): Unit =
    persistArmEdits(armEdits.resetBeat(activeFigureName, currentBeat))
    currentBoardBar.foreach((fig, _) => persistBarHoldLabels(barHoldLabels.resetBeat(fig, currentBeat)))

  private def resetArmFigure(): Unit =
    persistArmEdits(armEdits.resetFigure(activeFigureName))
    persistBarHoldLabels(barHoldLabels.resetFigure(currentBoardBar.map(_._1).getOrElse(activeFigureName)))

  private def snapshotJson(s: DancerArmSnapshot): js.Dynamic =
    def v(p: Vec3) = js.Array(p.x, p.y, p.z)
    js.Dynamic.literal(
      leftShoulder = v(s.left.shoulder), leftElbow = v(s.left.elbow), leftHand = v(s.left.hand),
      rightShoulder = v(s.right.shoulder), rightElbow = v(s.right.elbow), rightHand = v(s.right.hand),
      frameOrigin = v(s.frame.origin))

  private def persistLearnedHolds(next: LearnedHoldLibrary): Unit =
    learnedHolds = next
    try dom.window.localStorage.setItem(LearnedHoldCodec.StorageKey, LearnedHoldCodec.encode(next))
    catch case _: Throwable => ()
    syncHoldUi()

  private def selectedHoldKey: Option[HoldKey] =
    Position.values.find(_.toString == holdPositionSel.value).map(p => HoldKey.of(p, HandHoldChoice.parse(holdHandHoldSel.value)))

  /** Pre-fills the hold selectors with the current bar's Position & Handhold until Marko picks something else. */
  private def prefillHoldSelectors(): Unit =
    if !holdSelectionTouched then
      selectedPosition.foreach(p => holdPositionSel.value = p.toString)
      holdHandHoldSel.value = HandHoldChoice.value(handHold)

  private def syncHoldUi(): Unit =
    prefillHoldSelectors()
    val key = selectedHoldKey
    holdHandHoldSel.disabled = !Position.values.find(_.toString == holdPositionSel.value).exists(HoldKey.usesHandHold)
    applyHoldBtn.disabled = !key.exists(k => learnedHolds.get(k).isDefined)
    deleteHoldBtn.disabled = applyHoldBtn.disabled
    exportHoldBtn.disabled = learnedHolds.holds.isEmpty
    val list = learnedHolds.keys.map(_.label).mkString(", ")
    holdStatus.textContent = (if learnedHolds.holds.isEmpty then "no learned holds" else s"learned (${learnedHolds.holds.size}): $list") +
      (if holdMessage.nonEmpty then " · " + holdMessage else "")

  private def learnCurrentHold(): Boolean =
    val res = for
      v <- armEditView
      k <- selectedHoldKey
      l <- v.snapshot(Dancer.Leader)
      f <- v.snapshot(Dancer.Follower)
    yield
      val hold = LearnedHoldPoses.capture(l, f, activeFigureName, currentBeat)
      holdMessage = "learned " + k.label + (if hold.contacts.isEmpty then "" else s" (${hold.contacts.size} contacts)")
      persistLearnedHolds(learnedHolds.learn(k, hold))
      // a hold chosen differently from the bar's current header also relabels the bar
      for (fig, bar) <- currentBoardBar; t <- lastLeaderTable do
        val next = barHoldLabels.learn(fig, bar, k, beat = currentBeat, shownPosition = t.barStartPosition(bar), shownHandHold = t.barStartHandHold(bar))
        if next != barHoldLabels then holdMessage += " · phrase " + bar + ": " + k.position.toString
        persistBarHoldLabels(next)
      true
    res.getOrElse(false)

  private def applyLearnedHold(): Boolean =
    val res = for
      v <- armEditView
      k <- selectedHoldKey
      hold <- learnedHolds.get(k)
      l <- v.snapshot(Dancer.Leader)
      f <- v.snapshot(Dancer.Follower)
    yield
      if clock.isDefined then pauseHere()
      val fig = activeFigureName
      val t   = currentBeat
      var next = armEdits
      for (d, own, partner) <- Seq((Dancer.Leader, l, f), (Dancer.Follower, f, l)) do
        val targets = LearnedHoldPoses.applyTo(hold, d, own, partner, s => v.sourceChain(d, s).getOrElse(own.chain(s)))
        targets.foreach((side, target) => next = next.set(fig, ArmKey(d, side), t, target))
      holdMessage = "applied " + k.label
      persistArmEdits(next)
      // the bar header of both boards shows the applied Position (and Handhold when Open)
      currentBoardBar.foreach { (fig, bar) =>
        persistBarHoldLabels(barHoldLabels.set(fig, bar, k, currentBeat))
        holdMessage += " · phrase " + bar + ": " + k.position.toString
      }
      true
    res.getOrElse(false)

  private def exportLearnedHolds(): String =
    val json = LearnedHoldCodec.encode(learnedHolds)
    try dom.window.navigator.clipboard.writeText(json)
    catch case _: Throwable => ()
    try
      val blob = new dom.Blob(js.Array(json), js.Dynamic.literal(`type` = "application/json").asInstanceOf[dom.BlobPropertyBag])
      val a = document.createElement("a").asInstanceOf[html.Anchor]
      a.href = dom.URL.createObjectURL(blob)
      a.download = "salsa-studio-learned-holds.json"
      a.click()
    catch case _: Throwable => ()
    holdMessage = "JSON copied / downloaded"
    syncHoldUi()
    json

  private def persistArmEdits(next: ArmEdits): Unit =
    armEdits = next
    try dom.window.localStorage.setItem(ArmEditCodec.StorageKey, ArmEditCodec.encode(next))
    catch case _: Throwable => ()
    syncEditArmsUi()

  private def syncEditArmsUi(): Unit =
    editArmsBar.style.display = ""
    editArmsToggle.textContent = if armToggle.on then "Edit Arms: On" else "Edit Arms: Off"
    editArmsToggle.className = if armToggle.on then "edit-align-switch active" else "edit-align-switch"
    editArmsToggle.setAttribute("aria-pressed", armToggle.on.toString)
    editArmsControls.style.display = ""
    val f = activeFigureName
    editArmsResetCount.disabled = !armEdits.hasCorrectionAt(f, currentBeat)
    editArmsResetFigure.disabled = armEdits.forFigure(f).isEmpty
    val n = armEdits.forFigure(f).values.map(_.size).sum
    editArmsStatus.textContent = if n == 0 then "" else n.toString + (if n == 1 then " arm keyframe" else " arm keyframes")
  private val editAlignToggle = el[html.Button]("button", "edit-align-switch", ControlsPanel.moveFigureLabel(false))
  private val editAlignControls = el[html.Span]("span", "edit-align-controls")
  private val editAlignBar            = el[html.Div]("div", "edit-align-bar")
  private val editAlignLeaderBtn      = el[html.Button]("button", "edit-align-chip leader active", "Leader 0.0 / 0.0 cm")
  private val editAlignLeaderReset    = el[html.Button]("button", "edit-align-reset", "\u21ba")
  private val editAlignFollowerBtn    = el[html.Button]("button", "edit-align-chip follower", "Follower 0.0 / 0.0 cm")
  private val editAlignFollowerReset  = el[html.Button]("button", "edit-align-reset", "\u21ba")
  private val editAlignResetBoth      = el[html.Button]("button", "edit-pivot-btn edit-align-reset-both", "Reset Both")
  private val editAlignNudgeBtns: Seq[(AlignDirection, html.Button)] = Seq(
    AlignDirection.Forward  -> el[html.Button]("button", "edit-pivot-btn edit-align-nudge", "\u2191"),
    AlignDirection.Backward -> el[html.Button]("button", "edit-pivot-btn edit-align-nudge", "\u2193"),
    AlignDirection.Left     -> el[html.Button]("button", "edit-pivot-btn edit-align-nudge", "\u2190"),
    AlignDirection.Right    -> el[html.Button]("button", "edit-pivot-btn edit-align-nudge", "\u2192")
  )

  /** The dancer alignment applies to the video captures and to the video-driven BasicStep. */
  private def dancerAlignSupported: Boolean = DancerAlignSupport.supported(capture.active, videoDrivenActive)

  private def alignmentKey: Option[String] =
    DancerAlignSupport.storageKey(activeFigureName, capture.active, videoDrivenActive)

  private def currentCaptureAlignment: CaptureAlignment =
    DancerAlignSupport.alignmentOf(dancerAlignments, activeFigureName, capture.active, videoDrivenActive)

  private def applyDancerAlignment(): Unit =
    val a = currentCaptureAlignment
    captureStage.setAlignment(if capture.active then a else CaptureAlignment.Zero)
    val v = if !capture.active && videoDrivenActive then a else CaptureAlignment.Zero
    smplxClothedStage.setAlignment(v)

  private def persistDancerAlignments(next: DancerAlignments): Unit =
    dancerAlignments = next
    try dom.window.localStorage.setItem(DancerAlignmentCodec.StorageKey, DancerAlignmentCodec.encode(next))
    catch case _: Throwable => ()
    applyDancerAlignment()
    syncEditAlignUi()

  private def shiftCaptureDancer(dancer: Dancer, delta: Vec2): Unit =
    alignmentKey.foreach(k => persistDancerAlignments(dancerAlignments.update(k, dancer)(_ + delta)))

  private def nudgeCaptureDancer(dancer: Dancer, dir: AlignDirection, fine: Boolean = false): Unit =
    if dancerAlignSupported then
      val yaw = dancerAlignView.currentPoses.find(_.dancer == dancer).map(_.yaw).getOrElse(0.0)
      val step = if fine then DancerAlignGizmo.FineNudgeStepMeters else DancerAlignGizmo.NudgeStepMeters
      shiftCaptureDancer(dancer, dir.worldUnit(yaw) * step)

  private def resetCaptureDancer(dancer: Dancer): Unit =
    alignmentKey.foreach(k => persistDancerAlignments(dancerAlignments.resetDancer(k, dancer)))

  private def resetCaptureAlignment(): Unit =
    alignmentKey.foreach(k => persistDancerAlignments(dancerAlignments.resetFigure(k)))

  private def alignWorldCenter(d: Dancer): Option[Vec3] =
    if capture.active then captureStage.dancerWorldCenter(d) else smplxDsl.dancerWorldCenter(d)

  private def fmtCm(m: Double): String =
    val tenths = math.round(m * 1000.0)
    val sign   = if tenths > 0 then "+" else if tenths < 0 then "-" else ""
    val absT   = math.abs(tenths)
    sign + (absT / 10).toString + "." + (absT % 10).toString

  private def syncEditAlignUi(): Unit =
    // "Figur verschieben" lives directly in the Controls bar (no Edit button any more)
    val show = dancerAlignSupported
    editAlignBar.style.display = if show then "" else "none"
    editAlignToggle.textContent = ControlsPanel.moveFigureLabel(alignGizmo.on)
    editAlignToggle.className = if alignGizmo.on then "edit-align-switch active" else "edit-align-switch"
    editAlignToggle.setAttribute("aria-pressed", alignGizmo.on.toString)
    editAlignControls.style.display = if ControlsPanel.moveButtonsVisible(alignGizmo.on, dancerAlignSupported) then "" else "none"
    if show then
      val a = currentCaptureAlignment
      editAlignLeaderBtn.textContent = "Leader " + fmtCm(a.leader.dx) + " / " + fmtCm(a.leader.dz) + " cm"
      editAlignFollowerBtn.textContent = "Follower " + fmtCm(a.follower.dx) + " / " + fmtCm(a.follower.dz) + " cm"
      editAlignLeaderBtn.className = if selectedAlignDancer == Dancer.Leader then "edit-align-chip leader active" else "edit-align-chip leader"
      editAlignFollowerBtn.className = if selectedAlignDancer == Dancer.Follower then "edit-align-chip follower active" else "edit-align-chip follower"
      editAlignLeaderReset.disabled = a.leader.isZero
      editAlignFollowerReset.disabled = a.follower.isZero
      editAlignResetBoth.disabled = a.isZero

  /** Figures whose edits differ from what is stored (kept for backward compatibility; edits auto-persist now). */
  private def unsavedFigures: Set[String] =
    (footprintEdits.figures ++ savedFootprintEdits.figures).filter(f => footprintEdits.forFigure(f) != savedFootprintEdits.forFigure(f))

  private def updateSaveButton(): Unit = refreshMlButtons()

  /** Persists footprint & pivot edits automatically as structured data in localStorage and refreshes Learn count + HUD. */
  private def setFootprintEdits(e: FootprintEdits): Unit =
    val changed = (e.figures ++ footprintEdits.figures ++ savedFootprintEdits.figures)
      .filter(f => e.forFigure(f) != savedFootprintEdits.forFigure(f))
    footprintEdits = e
    changed.foreach(f => footprintStore.save(f, footprintEdits))
    savedFootprintEdits = footprintEdits
    refreshMlButtons()
    syncEditPivotUi()
    syncFootprintMoveUi()

  /** Stores the edits of every figure that changed (also called on demand). */
  private def saveFootprintEdits(): Unit =
    unsavedFigures.foreach(f => footprintStore.save(f, footprintEdits))
    savedFootprintEdits = footprintEdits
    refreshMlButtons()

  /** "Zurücksetzen": drops this figure's edits (DSL or capture), in memory and in the store. */
  private def resetFootprintEdits(): Unit =
    val f = activeFigureName
    footprintStore.clear(f)
    savedFootprintEdits = savedFootprintEdits.resetFigure(f)
    setFootprintEdits(footprintEdits.resetFigure(f))

  /** The footprint targeted by the inline Pivot editor: selected footprint, else current stance footprint. */
  private def activePivotTargetFootprint: Option[Footprint] =
    footprintEditor.flatMap(_.selectedFootprint)
      .orElse(footprintView.baseCurrent.find(_.stance))
      .orElse(footprintView.baseCurrent.headOption)

  private def rowKeyOf(fp: Footprint): LeaderboardRowKey =
    val beat  = fp.beats.headOption.orElse(fp.keys.headOption.map(_.cycleBeat)).getOrElse(0)
    val bar   = math.max(0, beat) / 8 + 1
    val count = Math.floorMod(beat, 8) + 1
    LeaderboardRowKey(bar, count)

  private def currentPivotFor(fp: Footprint): Double =
    val rk  = rowKeyOf(fp)
    val fig = activeFigureName
    val boardPivot =
      if fp.dancer == Dancer.Leader then
        leaderboardEdits.get(fig, rk).flatMap(_.pivot).flatten
          .orElse(lastLeaderTable.flatMap(_.rows.find(r => r.bar == rk.bar && r.count == rk.count)).flatMap(_.pivot))
      else
        followerboardEdits.get(fig, rk).flatMap(_.pivot).flatten
          .orElse(lastFollowerTable.flatMap(_.rows.find(r => r.bar == rk.bar && r.count == rk.count)).flatMap(_.pivot))
    footprintEdits.pivotOf(fp.keys).orElse(boardPivot).getOrElse(0.0)

  /** Updates Pivot on the targeted footprint AND bidirectionally syncs the Leaderboard / Followerboard Pivot column. */
  private def applyPivotToTarget(deg: Double): Unit =
    activePivotTargetFootprint.foreach { fp =>
      val clean  = math.rint(deg * 10.0) / 10.0
      val rk     = rowKeyOf(fp)
      val fig    = activeFigureName
      val nextFp = footprintEdits.withPivot(fp.keys, Some(clean))
      if fp.dancer == Dancer.Leader then
        val cur = leaderboardEdits.get(fig, rk).getOrElse(LeaderboardRowEdit.Empty)
        saveLeaderboardEdits(leaderboardEdits.set(fig, rk, cur.copy(pivot = Some(Some(clean)))))
        leaderboard.forceRebuild()
      else
        val cur = followerboardEdits.get(fig, rk).getOrElse(LeaderboardRowEdit.Empty)
        saveFollowerboardEdits(followerboardEdits.set(fig, rk, cur.copy(pivot = Some(Some(clean)))))
        followerboard.forceRebuild()
      setFootprintEdits(nextFp)
    }

  private def syncEditPivotUi(): Unit =
    activePivotTargetFootprint match
      case None =>
        editPivotTarget.textContent = "Pivot: \u2014"
        editPivotInput.value = "0"
        editPivotInput.disabled = true
        editPivotBtns.foreach(_.disabled = true)
        editPivotClear.disabled = true
      case Some(fp) =>
        val rk  = rowKeyOf(fp)
        val deg = currentPivotFor(fp)
        val who = if fp.dancer == Dancer.Leader then "Leader" else "Follower"
        editPivotTarget.textContent = "Pivot (" + who + " \u00b7 P" + rk.bar + " C" + rk.count + " " + Footprints.footLetter(fp.foot) + "):"
        if document.activeElement ne editPivotInput then
          editPivotInput.value = if deg == math.rint(deg) then deg.toInt.toString else deg.toString
        editPivotInput.disabled = false
        editPivotBtns.foreach { b =>
          b.disabled = false
          val bDeg = b.getAttribute("data-pivot-deg").toDoubleOption.getOrElse(0.0)
          b.className = if math.abs(deg - bDeg) < 1.0 then "edit-pivot-btn active" else "edit-pivot-btn"
        }
        editPivotClear.disabled = false
  /** The glow switches next to Edit / Speichern (FootprintGlow), both on by default, kept in localStorage. */
  private var footprintGlow: FootprintGlow =
    try Option(org.scalajs.dom.window.localStorage.getItem(FootprintGlow.StorageKey)).fold(FootprintGlow.Default)(FootprintGlow.parse)
    catch case _: Throwable => FootprintGlow.Default
  private val nextStepGlowButton = el[html.Button]("button", "edit-toggle glow-toggle", "Next Step")
  private val stepsGlowButton    = el[html.Button]("button", "edit-toggle glow-toggle", "Steps")

  private def updateGlowButtons(): Unit =
    for (b, on) <- Seq(nextStepGlowButton -> footprintGlow.nextStep, stepsGlowButton -> footprintGlow.steps) do
      b.className = if on then "edit-toggle glow-toggle active" else "edit-toggle glow-toggle"
      b.setAttribute("aria-pressed", on.toString)

  private def setFootprintGlow(g: FootprintGlow): Unit =
    footprintGlow = g
    try org.scalajs.dom.window.localStorage.setItem(FootprintGlow.StorageKey, g.encode)
    catch case _: Throwable => ()
    updateGlowButtons()

  /** Help and legend under the top bar while the edit mode is on. */
  private val editHint   = el[html.Div]("div", "edit-hint")

  private def syncFootprintMoveUi(): Unit =
    footprintMoveToggle.textContent = ControlsPanel.moveFootprintsLabel(editMode)
    footprintMoveToggle.className = if editMode then "edit-align-switch active" else "edit-align-switch"
    footprintMoveToggle.setAttribute("aria-pressed", editMode.toString)
    footprintMoveReset.style.display = if ControlsPanel.footprintResetVisible(editMode) then "" else "none"
    footprintMoveReset.disabled = footprintEdits.forFigure(activeFigureName).isEmpty

  /** Switches the footprint edit mode; a running dance pauses so the footprints hold still.
    * Unlike the former Edit button, this leaves "Figur verschieben" and "Edit Arms" as they are.
    */
  private def setEditMode(on: Boolean): Unit =
    editMode = on
    if on && clock.isDefined then pauseHere()
    editReset.style.display = if on then "" else "none"
    // the old floating edit hint stays hidden: its "Zur\u00fccksetzen" now sits in the Controls bar
    editHint.style.display = "none"
    placeEditHint()
    syncFootprintMoveUi()
    if on then { syncEditPivotUi(); syncEditAlignUi(); syncEditArmsUi() }
    else
      syncEditArmsUi()
      footprintEditor.foreach(_.selectKeys(None))
      renderer.domElement.style.cursor = ""

  /** The edit hint sits just below the top bar (which may wrap into two rows on narrow windows). */
  private def placeEditHint(): Unit =
    val bar = document.querySelector(".panel.topbar")
    if bar != null then editHint.style.top = s"${math.round(bar.getBoundingClientRect().bottom + 8)}px"

  private def buildEditUi(): Unit =
    editGroup.setAttribute("role", "group")
    editGroup.setAttribute("aria-label", "Fu\u00dfspuren")
    editReset.setAttribute("type", "button")
    editReset.title = "\u00c4nderungen an den Fu\u00dfspuren dieser Figur verwerfen"
    editReset.onclick = _ => resetFootprintEdits()
    footprintMoveBar.id = "footprint-move-bar"
    footprintMoveToggle.id = "footprint-move-toggle"
    footprintMoveToggle.setAttribute("type", "button")
    footprintMoveToggle.title = "Fu\u00dfspuren auf dem Boden ziehen: verschieben \u00b7 Griff ziehen oder Mausrad: drehen \u00b7 Doppelklick: Step/Tap/Tipp"
    footprintMoveToggle.onclick = _ => setEditMode(!editMode)
    footprintMoveReset.id = "footprint-move-reset"
    footprintMoveReset.setAttribute("type", "button")
    footprintMoveReset.title = "\u00c4nderungen an den Fu\u00dfspuren dieser Figur verwerfen"
    footprintMoveReset.onclick = _ => { resetFootprintEdits(); syncFootprintMoveUi() }
    footprintMoveBar.append(footprintMoveToggle, footprintMoveReset)
    syncFootprintMoveUi()
    saveButton.id = "edit-learn-btn"
    saveButton.setAttribute("type", "button")
    saveButton.onclick = _ => triggerActiveLearningRetrain()
    nextStepGlowButton.setAttribute("type", "button")
    nextStepGlowButton.title = "Neon-Ring um den n\u00e4chsten Schritt ein/aus"
    nextStepGlowButton.onclick = _ => setFootprintGlow(footprintGlow.copy(nextStep = !footprintGlow.nextStep))
    stepsGlowButton.setAttribute("type", "button")
    stepsGlowButton.title = "Dezenter Neon-Rand an den nummerierten Fu\u00dfspuren ein/aus"
    stepsGlowButton.onclick = _ => setFootprintGlow(footprintGlow.copy(steps = !footprintGlow.steps))
    editGroup.append(saveButton, nextStepGlowButton, stepsGlowButton)
    updateSaveButton()
    updateGlowButtons()
    editPivotBar.id = "edit-pivot-bar"
    editPivotTarget.id = "edit-pivot-target"
    editPivotInput.id = "edit-pivot-input"
    editPivotInput.setAttribute("type", "number")
    editPivotInput.setAttribute("step", "15")
    editPivotInput.setAttribute("min", "-720")
    editPivotInput.setAttribute("max", "720")
    editPivotInput.setAttribute("aria-label", "Pivot angle in degrees (+ CCW, - CW)")
    editPivotInput.title = "Supporting-foot floor pivot in degrees (+ CCW, - CW)"
    editPivotInput.onchange = _ => editPivotInput.value.trim.toDoubleOption.foreach(applyPivotToTarget)
    editPivotBtns.foreach { b =>
      val deg = b.getAttribute("data-pivot-deg").toDouble
      b.onclick = _ => applyPivotToTarget(deg)
    }
    editPivotClear.setAttribute("type", "button")
    editPivotClear.onclick = _ => applyPivotToTarget(0.0)
    editPivotBar.append(editPivotTarget)
    editPivotBtns.foreach(editPivotBar.append(_))
    editPivotBar.append(editPivotInput, editPivotClear)
    editAlignBar.id = "edit-align-bar"
    editAlignLeaderBtn.id = "edit-align-leader"
    editAlignLeaderBtn.setAttribute("type", "button")
    editAlignLeaderBtn.onclick = _ => { selectedAlignDancer = Dancer.Leader; syncEditAlignUi() }
    editAlignLeaderReset.id = "edit-align-leader-reset"
    editAlignLeaderReset.setAttribute("type", "button")
    editAlignLeaderReset.title = "Leader-Verschiebung zur\u00fccksetzen"
    editAlignLeaderReset.onclick = _ => resetCaptureDancer(Dancer.Leader)
    editAlignFollowerBtn.id = "edit-align-follower"
    editAlignFollowerBtn.setAttribute("type", "button")
    editAlignFollowerBtn.onclick = _ => { selectedAlignDancer = Dancer.Follower; syncEditAlignUi() }
    editAlignFollowerReset.id = "edit-align-follower-reset"
    editAlignFollowerReset.setAttribute("type", "button")
    editAlignFollowerReset.title = "Follower-Verschiebung zur\u00fccksetzen"
    editAlignFollowerReset.onclick = _ => resetCaptureDancer(Dancer.Follower)
    editAlignResetBoth.id = "edit-align-reset-both"
    editAlignResetBoth.setAttribute("type", "button")
    editAlignResetBoth.title = "Beide Figuren-Verschiebungen zur\u00fccksetzen"
    editAlignResetBoth.onclick = _ => resetCaptureAlignment()
    editAlignNudgeBtns.foreach { (dir, btn) =>
      btn.setAttribute("type", "button")
      btn.setAttribute("data-align-dir", dir.id)
      btn.title = dir.label + " (5 cm, Shift: 1 cm)"
      btn.onclick = (e: dom.MouseEvent) => nudgeCaptureDancer(selectedAlignDancer, dir, e.shiftKey)
    }
    editAlignToggle.id = "edit-align-toggle"
    editAlignToggle.setAttribute("type", "button")
    editAlignToggle.title = "Boden-Ring + Pfeile zum Verschieben von Leader/Follower ein-/ausblenden"
    editAlignToggle.onclick = _ => { alignGizmo = alignGizmo.toggled; syncEditAlignUi() }
    editAlignControls.append(editAlignLeaderBtn, editAlignLeaderReset, editAlignFollowerBtn, editAlignFollowerReset)
    editAlignNudgeBtns.foreach(p => editAlignControls.append(p._2))
    editAlignControls.append(editAlignResetBoth)
    editAlignBar.append(editAlignToggle, editAlignControls)

    val help = el[html.Div]("div", "edit-help",
      "Fu\u00dfspur ziehen: verschieben \u00b7 Bodenring/Pfeile um Figur: ganze Figur + Fu\u00dfspuren verschieben \u00b7 Griff ziehen: drehen \u00b7 Doppelklick: Step/Tap/Tipp \u00b7 danach Learn klicken")
    val legend = el[html.Div]("div", "edit-legend",
      "Leader blau \u00b7 Follower rot \u00b7 kr\u00e4ftig: n\u00e4chster Schritt \u00b7 immer blasser: sp\u00e4tere \u00b7 ganz blass: getanzt \u00b7 Step: ganzer Fu\u00df \u00b7 Tap: Ballen \u00b7 Tipp: Spitze \u00b7 * = bearbeitet")
    legend.title = "Sternchen (*) markiert eine bearbeitete Fu\u00dfspur (lokal gespeichert, geht beim n\u00e4chsten Learn mit)"
    editArmsBar.id = "edit-arms-bar"
    editArmsToggle.id = "edit-arms-toggle"
    editArmsToggle.setAttribute("type", "button")
    editArmsToggle.title = "Show / hide the control spheres on the elbows and hands of Leader and Follower"
    editArmsToggle.onclick = _ => { armToggle = armToggle.toggled; syncEditArmsUi() }
    editArmsResetCount.id = "edit-arms-reset-count"
    editArmsResetCount.setAttribute("type", "button")
    editArmsResetCount.title = "Drop the arm corrections of this figure at the current count"
    editArmsResetCount.onclick = _ => resetArmCount()
    editArmsResetFigure.id = "edit-arms-reset-figure"
    editArmsResetFigure.setAttribute("type", "button")
    editArmsResetFigure.title = "Drop all arm corrections of this figure"
    editArmsResetFigure.onclick = _ => resetArmFigure()
    editArmsControls.append(editArmsResetCount, editArmsResetFigure, editArmsStatus)
    def option(sel: html.Select, value: String, label: String): Unit =
      val o = el[html.Option]("option", text = label); o.value = value; sel.appendChild(o)
    holdStatus.id = "edit-hold-status"
    holdPositionSel.id = "edit-hold-position"
    holdPositionSel.title = "Position of the hold to learn / apply"
    Position.values.foreach(p => option(holdPositionSel, p.toString, p.toString))
    holdPositionSel.value = Position.Closed.toString
    holdPositionSel.onchange = _ => { holdSelectionTouched = true; holdMessage = ""; syncHoldUi() }
    holdHandHoldSel.id = "edit-hold-handhold"
    holdHandHoldSel.title = "Handhold of the hold to learn / apply (Open)"
    option(holdHandHoldSel, "", "None")
    HandHoldChoice.Options.foreach((h, l) => option(holdHandHoldSel, HandHoldChoice.value(h), l))
    holdHandHoldSel.onchange = _ => { holdSelectionTouched = true; holdMessage = ""; syncHoldUi() }
    learnHoldBtn.id = "edit-hold-learn"
    learnHoldBtn.title = "Learn the current arm pose and partner contacts as the hold for this Position / Handhold"
    learnHoldBtn.onclick = _ => learnCurrentHold()
    applyHoldBtn.id = "edit-hold-apply"
    applyHoldBtn.title = "Apply the learned hold to the current count of this figure"
    applyHoldBtn.onclick = _ => applyLearnedHold()
    deleteHoldBtn.id = "edit-hold-delete"
    deleteHoldBtn.title = "Delete the learned hold for this Position / Handhold"
    deleteHoldBtn.onclick = _ => selectedHoldKey.foreach { k => holdMessage = "deleted " + k.label; persistLearnedHolds(learnedHolds.remove(k)) }
    exportHoldBtn.id = "edit-hold-export"
    exportHoldBtn.title = "Copy the learned holds as JSON to the clipboard and download them"
    exportHoldBtn.onclick = _ => exportLearnedHolds()
    for b <- Seq(learnHoldBtn, applyHoldBtn, deleteHoldBtn, exportHoldBtn) do b.setAttribute("type", "button")
    editArmsControls.append(holdPositionSel, holdHandHoldSel, learnHoldBtn, applyHoldBtn, deleteHoldBtn, exportHoldBtn, holdStatus)
    editArmsBar.append(editArmsToggle, editArmsControls)
    // the Pivot buttons are gone from the UI (Leaderboard / Followerboard Pivot column stays)
    editHint.append(help, editAlignBar, editArmsBar, legend, editReset)
    // registered before the footprint / alignment editors so a sphere under the pointer wins the pointerdown
    armEditView = Some(ArmEditView(
      scene, renderer.domElement, camera, controls, leader.root, follower.root,
      active = () => armToggle.on,
      figure = () => activeFigureName,
      beat = () => currentBeat,
      edits = () => armEdits,
      setEdits = e => persistArmEdits(e),
      beforeEdit = () => if clock.isDefined then pauseHere()
    ))
    dom.window.asInstanceOf[js.Dynamic].salsaArmEdit = js.Dynamic.literal(
      status = () => js.Dynamic.literal(
        editMode = editMode, armsOn = armToggle.on, activeFigure = activeFigureName, beat = currentBeat,
        keyframes = armEdits.forFigure(activeFigureName).values.map(_.size).sum,
        shownArms = armEditView.map(_.shownArms()).getOrElse(0),
        spheres = armEditView.map(_.screenStatus()).getOrElse(js.Array[js.Dynamic]()),
        stored = ArmEditCodec.encode(armEdits)),
      resetCount = () => { resetArmCount(); true },
      resetFigure = () => { resetArmFigure(); true },
      learnHold = () => learnCurrentHold(),
      applyHold = () => applyLearnedHold(),
      selectHold = (p: String, h: String) => { holdPositionSel.value = p; holdHandHoldSel.value = h; holdSelectionTouched = true; syncHoldUi(); true },
      holds = () => LearnedHoldCodec.encode(learnedHolds),
      snapshot = () => js.Dynamic.literal(
        leader = armEditView.flatMap(_.snapshot(Dancer.Leader)).map(snapshotJson).getOrElse(null),
        follower = armEditView.flatMap(_.snapshot(Dancer.Follower)).map(snapshotJson).getOrElse(null))
    )
    dancerAlignEditor = Some(DancerAlignEditor(
      renderer.domElement, camera, controls, dancerAlignView,
      editMode = () => alignGizmo.on,
      captureActive = () => alignGizmo.gizmoActive(editMode = true, dancerAlignSupported),
      beforeEdit = () => if clock.isDefined then pauseHere(),
      shiftBy = (d, delta) => shiftCaptureDancer(d, delta),
      onSelectDancer = d => { selectedAlignDancer = d; syncEditAlignUi() }
    ))
    dom.window.asInstanceOf[js.Dynamic].salsaPivotDepth = () => {
      val (n, t) = footprintView.pivotDepthInfo
      js.Dynamic.literal(meshes = n, depthTested = t, materialDepthTest = footprintView.pivotMaterialDepthTest)
    }
    dom.window.asInstanceOf[js.Dynamic].salsaDancerAlign = js.Dynamic.literal(
      status = () => {
        val a = currentCaptureAlignment
        val lHip = alignWorldCenter(Dancer.Leader)
        val fHip = alignWorldCenter(Dancer.Follower)
        val gizmos = js.Array(dancerAlignView.currentPoses.map { pose =>
          val (cx, cy) = screen(pose.center)
          val (rx, ry) = screen(DancerAlignGizmo.ringPoint(pose))
          val arrows = js.Dynamic.literal()
          AlignDirection.values.foreach { dir =>
            val (ax, ay) = screen(DancerAlignGizmo.arrowCenter(pose, dir))
            arrows.updateDynamic(dir.id)(js.Dynamic.literal(x = ax, y = ay))
          }
          js.Dynamic.literal(
            dancer = pose.dancer.toString,
            worldX = pose.center.x, worldZ = pose.center.z, yaw = pose.yaw,
            centerX = cx, centerY = cy, ringX = rx, ringY = ry, arrows = arrows
          )
        }*)
        js.Dynamic.literal(
          activeFigure = activeFigureName,
          editMode = editMode,
          captureActive = capture.active,
          supported = dancerAlignSupported,
          videoDriven = videoDrivenActive,
          visible = dancerAlignView.root.visible,
          gizmoOn = alignGizmo.on,
          selectedDancer = selectedAlignDancer.toString,
          leader = js.Dynamic.literal(dx = a.leader.dx, dz = a.leader.dz,
            hipX = lHip.map(_.x).getOrElse(Double.NaN), hipZ = lHip.map(_.z).getOrElse(Double.NaN)),
          follower = js.Dynamic.literal(dx = a.follower.dx, dz = a.follower.dz,
            hipX = fHip.map(_.x).getOrElse(Double.NaN), hipZ = fHip.map(_.z).getOrElse(Double.NaN)),
          gizmos = gizmos
        )
      },
      reset = (dancerStr: String) => {
        val d = if dancerStr.equalsIgnoreCase("Follower") then Dancer.Follower else Dancer.Leader
        resetCaptureDancer(d); true
      },
      resetAll = () => { resetCaptureAlignment(); true }
    )
    footprintEditor = Some(FootprintEditor(
      renderer.domElement, camera, controls, footprintView,
      editMode = () => editMode,
      edits = () => footprintEdits,
      setEdits = e => setFootprintEdits(e),
      beforeEdit = () => if clock.isDefined then pauseHere(),
      onSelect = _ => syncEditPivotUi()))
    dom.window.asInstanceOf[js.Dynamic].salsaFootprintEdit = js.Dynamic.literal(
      select = (dancerStr: String, count: Int) => {
        val d = if dancerStr.equalsIgnoreCase("Follower") then Dancer.Follower else Dancer.Leader
        val hit = footprintView.current.find(fp => fp.dancer == d && fp.counts.contains(count))
          .orElse(footprintView.current.find(_.dancer == d))
        footprintEditor.foreach(_.selectKeys(hit.map(_.keys)))
        hit.isDefined
      },
      setPivot = (deg: Double) => { applyPivotToTarget(deg); true },
      status = () => {
        val tgt = activePivotTargetFootprint
        val corrs = ActiveLearning.collectUnified(leaderboardEdits, followerboardEdits, footprintEdits, lastLeaderTable, lastFollowerTable)
        js.Dynamic.literal(
          editMode = editMode,
          activeFigure = activeFigureName,
          selectedLabel = tgt.map(_.label).getOrElse(""),
          selectedDancer = tgt.map(_.dancer.toString).getOrElse(""),
          pivotDeg = tgt.map(currentPivotFor).getOrElse(0.0),
          footprintEditsCount = footprintEdits.forFigure(activeFigureName).size,
          unifiedCorrections = corrs.size,
          learnLabel = saveButton.textContent,
          payloadJson = ActiveLearning.toJson(corrs)
        )
      }
    )
    setEditMode(false)
    // for automated checks: the footprints' screen positions (CSS pixels)
    dom.window.asInstanceOf[js.Dynamic].salsaFootprintsScreen = () =>
      js.Array(footprintView.current.map { fp =>
        val v = Vector3(fp.center.x, 0, fp.center.z).asInstanceOf[js.Dynamic].project(camera)
        js.Dynamic.literal(label = fp.label, dancer = fp.dancer.toString, contact = Footprints.contactLabel(fp.contact),
          x = (v.x.asInstanceOf[Double] + 1) / 2 * dom.window.innerWidth, y = (1 - v.y.asInstanceOf[Double]) / 2 * dom.window.innerHeight,
          hx = screen(Footprints.handlePosition(fp))._1, hy = screen(Footprints.handlePosition(fp))._2,
          handle = footprintEditor.exists(_.handles.exists(fp.keys.contains)), wx = fp.center.x, wz = fp.center.z, yaw = fp.yaw,
          foot = fp.foot.toString, beats = js.Array(fp.beats*), stance = fp.stance)
      }*)
    // for automated checks: where the mannequins' feet are now (footprint centre of each foot, world and screen)
    dom.window.asInstanceOf[js.Dynamic].salsaFeet = () =>
      js.Array(lastPose.toSeq.flatMap { s =>
        for (d, p) <- Seq(Dancer.Leader -> s.leader, Dancer.Follower -> s.follower); f <- Seq(Foot.Left, Foot.Right) yield
          val a   = if f == Foot.Left then p.leftLeg.ankle else p.rightLeg.ankle
          val yaw = p.placement.yaw + (if f == Foot.Left then p.leftFootYaw else p.rightFootYaw)
          val c   = p.placement.toWorld(Vec2(a.x, a.z)) + Vec2(0, Footprints.CentreAhead).rotated(yaw)
          val (x, y) = screen(c)
          js.Dynamic.literal(dancer = d.toString, foot = f.toString, wx = c.x, wz = c.z, yaw = yaw, x = x, y = y)
      }*)

  private def screen(p: Vec2): (Double, Double) =
    val v = Vector3(p.x, 0, p.z).asInstanceOf[js.Dynamic].project(camera)
    ((v.x.asInstanceOf[Double] + 1) / 2 * dom.window.innerWidth, (1 - v.y.asInstanceOf[Double]) / 2 * dom.window.innerHeight)

  // ---------- transport bar (bottom edge): Play, beats 1-8, scrubber ----------
  private val transportBar   = el[html.Div]("div", "transport")
  /** Variant B ("Bar Strip with Range Bracket") before the counts 1-8: "Bar" label + compact dark rounded strip
    * holding one chip per bar (1..N), a draggable gold range bracket [from..to] with left/right handles, and a
    * live current-bar playhead ring.
    */
  private val barGroup       = el[html.Div]("div", "bar-group")
  private val barLabel       = el[html.Span]("span", "bar-label", "Phrase")
  private val barStrip       = el[html.Div]("div", "bar-strip")
  private val barBracket     = el[html.Div]("div", "bar-bracket")
  private val barHandleStart = el[html.Div]("div", "bar-handle bar-handle-start")
  private val barHandleEnd   = el[html.Div]("div", "bar-handle bar-handle-end")
  private val barButtons     = scala.collection.mutable.ArrayBuffer.empty[html.Button]
  private var shownCurrentBar: Int              = 0
  private var draggingBarHandle: Option[String] = None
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

  /** The camera preset chosen with the camera radios (CameraPreset); Free once the user moves the camera. */
  private var cameraPreset: CameraPreset = saved.cameraPreset
  /** One row of radio buttons (CameraPreset.Radios: Standard, Top, Side, Leader, Follower), styled like the band. */
  private val cameraGroup = el[html.Div]("div", "camera-radios")
  private val cameraRadios: Vector[(CameraPreset, html.Button)] = CameraPreset.Radios.map { p =>
    val b = el[html.Button]("button", "camera-radio")
    b.setAttribute("type", "button")
    b.setAttribute("role", "radio")
    b.setAttribute("data-camera", p.toString)
    b.textContent = p.label
    b.title = s"Camera: ${p.label}"
    p -> b
  }
  /** Marks the selected radio (none in the free state, after a manual camera move). */
  private def syncCameraRadios(): Unit =
    val sel = CameraPreset.selected(cameraPreset)
    cameraRadios.foreach { (p, b) =>
      val on = sel.contains(p)
      b.classList.toggle("on", on)
      b.setAttribute("aria-checked", on.toString)
      b.tabIndex = if on || (sel.isEmpty && p == CameraPreset.Radios.head) then 0 else -1
    }
  /** Does the camera look straight down (CameraPreset.looksStraightDown)? Then both mannequins are hidden. */
  private var topDown: Boolean = false
  /** The Video camera view: only the video, so the models and the footprints are hidden. */
  private def videoView: Boolean = cameraPreset == CameraPreset.Video
  /** A whiteboard camera view (Leaderboard or Followerboard): frames the angled wing straight-on. */
  private def boardView: Boolean = cameraPreset == CameraPreset.Leaderboard || cameraPreset == CameraPreset.Followerboard
  /** The couple's placements on screen now (for the camera presets). */
  private var couple: Option[(Placement, Placement)] = None

  /** Moves the camera to a preset, framing the couple where it is now; Free leaves the camera alone. */
  private def applyCameraPreset(p: CameraPreset): Unit =
    cameraPreset = p
    syncCameraRadios()
    leaderboard.setPlacement(LeaderboardEditorPlacement.of(p, Dancer.Leader))
    followerboard.setPlacement(LeaderboardEditorPlacement.of(p, Dancer.Follower))
    val specialCp =
      if p == CameraPreset.Video then Some(CameraPreset.videoPose(videoWall.wallLayout, 45.0, camera.aspect))
      else if p == CameraPreset.Leaderboard then
        leaderboard.place(LeaderboardLayout.leftWingOf(videoWall.wallLayout))
        Some(CameraPreset.leaderboardPose(leaderboard.layout, 45.0, camera.aspect))
      else if p == CameraPreset.Followerboard then
        followerboard.place(LeaderboardLayout.rightWingOf(videoWall.wallLayout))
        Some(CameraPreset.leaderboardPose(followerboard.layout, 45.0, camera.aspect))
      else None
    for cp <- specialCp.orElse(couple.flatMap((l, f) => CameraPreset.pose(p, l, f, camera.aspect))) do
      camera.position.set(cp.position.x, cp.position.y, cp.position.z)
      controls.target.set(cp.target.x, cp.target.y, cp.target.z)
      controls.update()
      updateTopDown()

  /** Hides both mannequins while the camera looks straight down (only the footprints show); the visible-dancers filter
    * itself is kept, so it is back as soon as the camera leaves the top view.
    */
  private def updateTopDown(): Unit =
    val td = CameraPreset.looksStraightDown(
      Vec3(camera.position.x, camera.position.y, camera.position.z), Vec3(controls.target.x, controls.target.y, controls.target.z))
    if td != topDown then
      topDown = td
      applyVisibility()

  private def applyVisibility(): Unit =
    val showMannequins = CaptureStagePolicy.showsProceduralMannequins(capture.model, captured.isDefined)
    leader.root.visible = showMannequins && CameraPreset.showsMannequin(visibility, Dancer.Leader, topDown)
    follower.root.visible = showMannequins && CameraPreset.showsMannequin(visibility, Dancer.Follower, topDown)
    // the same Both / Leader / Follower buttons also show or hide the SMPL-X dancers (DSL stage and capture stage)
    captureStage.setDancerVisibility(visibility.shows(Dancer.Leader), visibility.shows(Dancer.Follower))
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
      val o = el[html.Option]("option", text = TopBar.timingLabel(t)); o.value = t.toString; timingSel.appendChild(o)
    }
    timingSel.value = timing.toString
    timingSel.onchange = _ => changeSelection { timing = Timing.valueOf(timingSel.value); player = compile() }
    Figures.all.foreach { f =>
      val o = el[html.Option]("option", text = f.name); o.value = f.name; figureSel.appendChild(o)
    }
    figureSel.id = "studio-figure"
    figureSel.value = figure.name
    figureSel.onchange = _ =>
      changeSelection {
        figure = Figures.all.find(_.name == figureSel.value).getOrElse(figure); player = compile()
      }
      figureSel.blur()
    positionSel.id = "studio-position"
    val none = el[html.Option]("option", text = ClipTags.withCount(ClipTags.facetAllLabel(TagFacet.Position), tagFilteredCatalog.size)); none.value = ""; positionSel.appendChild(none)
    Position.values.foreach { p =>
      val o = el[html.Option]("option", text = StudioBarVideoFilter.withCount(p.toString, ClipTags.positionAnyCount(tagFilteredCatalog, p.toString)))
      o.value = p.toString; positionSel.appendChild(o)
    }
    positionSel.value = selectedPosition.fold("")(_.toString)
    positionSel.onchange = _ =>
      changeSelection(selectPosition(Position.values.find(_.toString == positionSel.value)))
      refreshTagUi()
      if !updatingStudioBar then studioBarParentChanged(handholdMayDefault = true) else refreshStudioBarVideos()
      showFirstMatchingVideo(keepCurrent = false)
    val allHolds = el[html.Option]("option", text = "All Handholds")
    allHolds.value = ""
    handHoldSel.appendChild(allHolds)
    HandHoldChoice.Options.foreach { (h, label) =>
      val o = el[html.Option]("option", text = label); o.value = HandHoldChoice.value(h); handHoldSel.appendChild(o)
    }
    handHoldSel.value = "" 
    handHoldSel.onchange = _ =>
      changeSelection(HandHoldChoice.parse(handHoldSel.value).foreach(h => handHold = h))
      if !updatingStudioBar then studioBarParentChanged(handholdMayDefault = false) else refreshStudioBarVideos()
      showFirstMatchingVideo(keepCurrent = false)
      highlightActiveFilters()
    FigureTree.Default.options(handHold).foreach { n =>
      val o = el[html.Option]("option", text = n.label); o.value = FigureTree.value(n.variant); variantSel.appendChild(o)
    }
    variantSel.value = FigureTree.value(figureVariant)
    variantSel.onchange = _ =>
      if updatingStudioBar then ()
      else if Option(variantSel.value).forall(_.isEmpty) then ()
      else if isVideoOption(variantSel.value) then studioBarVideoFigureChosen()
      else
        studioBarDslFigureChosen()
        changeSelection(FigureTree.parse(variantSel.value).foreach(v => figureVariant = v))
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
    cameraGroup.setAttribute("role", "radiogroup")
    cameraGroup.setAttribute("aria-label", TopBar.Item.Camera.label)
    cameraRadios.foreach { (p, b) =>
      b.onclick = _ => applyCameraPreset(p)
      cameraGroup.appendChild(b)
    }
    syncCameraRadios()
    // the user orbits, pans or zooms: the view is free again (the top view's hiding follows the real camera direction)
    controls.asInstanceOf[js.Dynamic].addEventListener("start", ((_: js.Any) => {
      if cameraPreset != CameraPreset.Free then { cameraPreset = CameraPreset.Free; syncCameraRadios(); leaderboard.setPlacement(LeaderboardEditorPlacement.SideRight) }
    }): js.Function1[js.Any, Unit])
    countView.setAttribute("type", "button")
    countIcon.setAttribute("aria-hidden", "true")
    countView.append(countIcon, countNumber)
    countView.onclick = _ => togglePlayback()
    updatePlayToggle()
    // The tempo controls live in the bottom bar; the top panel keeps timing, figure and the rest. Play/pause is the
    // step counter in the top right.
    // One horizontal row (TopBar.Items): Salsa Studio, On One (timing), Position, Step (figure), Lieder (visibility).
    // The hand plane and heel controls were only for testing and are gone; planes and heels keep their saved values.
    val topBarElements: Map[TopBar.Item, html.Element] = Map(
      TopBar.Item.Title      -> title,
      // the first slot shows the Style tag filter instead of the On1 / On2 timing selector (timingSel stays detached)
      TopBar.Item.Timing     -> tagFacetSels(TagFacet.Style),
      TopBar.Item.Position   -> positionSel,
      TopBar.Item.HandHold   -> handHoldSel,
      TopBar.Item.Variation  -> variantSel,
      TopBar.Item.Tags       -> tagFilterBtn,
      TopBar.Item.TagLevel    -> tagFacetSels(TagFacet.Level),
      TopBar.Item.TagFigure   -> tagFacetSels(TagFacet.Figure),
      TopBar.Item.TagElement  -> tagFacetSels(TagFacet.Element),
      TopBar.Item.Figure     -> figureSel,
      TopBar.Item.Travel     -> travelSel,
      TopBar.Item.Visibility -> visibilityGroup,
      TopBar.Item.Camera     -> cameraGroup,
      TopBar.Item.Edit       -> editGroup)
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
    // a small caption above the captioned controls (TopBar.caption)
    // the camera presets live in their own collapsible bar on the right side, not in the top bar
    TopBar.Items.filterNot(_ == TopBar.Item.Camera).foreach { i =>
      val e = topBarElements(i)
      TopBar.caption(i) match
        case Some(text) =>
          val field = el[html.Div]("div", "field")
          val cap   = el[html.Span]("span", "caption")
          cap.textContent = text
          field.append(cap, e)
          panel.appendChild(field)
        case None => panel.appendChild(e)
    }
    buildStudioBarAuthor(panel)
    buildMenuClear(panel)
    buildTagFilter(panel)
    buildTransport()
    buildEditUi()
    app.append(panel, countView, transportBar, editHint)
    buildCaptureBar()
    app.appendChild(captureBar)
    app.appendChild(bandStrip.element)
    setupCollapsibleBars(panel)
    buildVideoInfoRow()
    updateBpmLabel()

  private def currentStep: String =
    if capture.active && capture.take.isCaptureOnly then capture.take.label else figure.name

  private def activeBars: Int = BarButton.bars(currentStep, activeClipBars)

  /** The selected contiguous bar range [from..to] for the current step (default: full clip 1..N). */
  private def barRange: BarButton.Range =
    val bars = activeBars
    if !capture.active || (capture.fromChoice.isEmpty && capture.toChoice.isEmpty) then BarButton.Range(1, bars)
    else
      val (f, t) = capture.effectiveRange(bars)
      BarButton.rangeOfCounts(f, t, bars)


  // ---- Salsa Studio bar: the existing Position / Handholds / Figure dropdowns also reach the videos ----
  // Position (+ Handholds in Open) narrow the video figures listed in the existing Figure dropdown; the only new
  // control is the Author dropdown right after Figure. Choosing a video figure and an author opens that video.
  // The Video menu (Author -> Figure) stays the second way. Logic: salsa.engine.StudioBarVideoFilter.
  private val studioAuthorSel = el[html.Select]("select", "studio-author")
  /** "Salsa Studio": the synthesized dance (no video author). */
  private val StudioAuthorLabel = "Salsa Studio"
  private var studioBarFigureKey: Option[String] = None
  /** The Figure dropdown option ("videoclip:" + menuValue) of the individually listed video chosen last. */
  private var studioBarClipValue: Option[String] = None

  /** ArrowDown (+1) / ArrowUp (-1): open the next / previous video of the Figure dropdown's current filtered list
    * (wrapping around). Without a video shown, ArrowDown opens the first and ArrowUp the last video of the list.
    */
  private def stepFilteredVideo(delta: Int): Unit =
    refreshStudioBarVideosUnguarded()
    val list = (0 until variantSel.options.length).map(i => variantSel.options(i).asInstanceOf[html.Option])
      .filter(o => !o.disabled && o.value.startsWith(StudioBarVideoFilter.VideoClipPrefix)).map(_.value).toVector
    if list.isEmpty || variantSel.disabled then return
    val current = currentStudioVideo.map(m => StudioBarVideoFilter.VideoClipPrefix + m).filter(list.contains)
      .orElse(Option(variantSel.value).filter(list.contains))
    StudioBarVideoFilter.stepInList(list, current, delta).foreach { next =>
      variantSel.value = next
      studioBarVideoFigureChosen()
    }

  private def isVideoOption(value: String): Boolean =
    value != null && (value.startsWith(StudioBarVideoFilter.VideoClipPrefix) || value.startsWith(StudioBarVideoFilter.VideoFigurePrefix))

  private def videoOfOption(value: String): Option[StudioVideo] =
    if value != null && value.startsWith(StudioBarVideoFilter.VideoClipPrefix) then
      StudioBarVideoFilter.videoOf(value.stripPrefix(StudioBarVideoFilter.VideoClipPrefix))
    else None

  /** The option of the video of figure key by author (or the first video of that figure) among entries. */
  private def clipOptionFor(entries: Vector[StudioVideo], key: Option[String], author: Option[String]): String =
    studioBarClipValue.filter(cv => entries.exists(v => StudioBarVideoFilter.VideoClipPrefix + v.menuValue == cv && key.forall(_ == v.figureKey)))
      .orElse {
        val ofKey = entries.filter(v => key.forall(_ == v.figureKey))
        author.flatMap(a => ofKey.find(_.author.equalsIgnoreCase(a))).orElse(ofKey.headOption).map(v => StudioBarVideoFilter.VideoClipPrefix + v.menuValue)
      }.getOrElse("")
  private var studioBarAuthor: Option[String]    = None
  private var studioBarOptionKey: String         = ""
  private var studioBarSyncedVideo: Option[String] = None
  private var studioBarSyncInit = false
  /** Re-entrancy guard: while the bar updates its dropdowns programmatically, no studio-bar handler runs again. */
  private var updatingStudioBar = false
  /** Signature of the Author dropdown contents last written; the options are only rewritten when it changes. */
  private var studioBarAuthorKey = ""
  /** True while the Salsa Studio bar itself opens a video: the Position chosen there must stay selected. */
  private var studioBarOpeningVideo = false

  // ---- Tags: multi-tag filter of the whole catalog (ClipTags, /mocap/clip_tags.json) ----
  private val tagFilterBtn = el[html.Button]("button", "tag-filter-toggle", "Tags")
  private val tagPopover   = el[html.Div]("div", "tag-popover")
  private var clipTagCatalog: ClipTagCatalog = ClipTagCatalog.empty
  private var tagFilter: TagFilter           = TagFilter()
  private var tagPopoverOpen                 = false
  private var tagPopoverKey                  = ""
  private var positionCountKey               = ""

  private val dslFigureNames: Vector[String] = Figures.all.map(_.name).toVector
  private var cachedTagCatalogSrc: (ClipTagCatalog, Vector[StudioVideo]) = (null, null)
  private var cachedTagEntries: Vector[CatalogEntry] = Vector.empty
  private var cachedTagFilterKey: (ClipTagCatalog, Vector[StudioVideo], TagFilter) = (null, null, null)
  private var cachedMenuAuthor: Option[String] = None
  private var cachedTagFiltered: Vector[CatalogEntry] = Vector.empty
  private var cachedTagAllowed: Option[Set[String]] = None
  private var cachedFigureCounts: Map[String, Int] = Map.empty

  /** The catalog counted by the top bar: Video menu videos (incl. finished extra batches) + the DSL figures. */
  private def tagCatalogEntries: Vector[CatalogEntry] =
    val videos = StudioBarVideoFilter.Videos
    if !(cachedTagCatalogSrc._1 eq clipTagCatalog) || !(cachedTagCatalogSrc._2 eq videos) then
      cachedTagEntries = ClipTags.catalog(clipTagCatalog, videos, dslFigureNames)
      cachedTagCatalogSrc = (clipTagCatalog, videos)
    cachedTagEntries

  /** Author chosen in the Author dropdown while no video figure is chosen: narrows the catalog like the tag facets. */
  private var menuAuthorFilter: Option[String] = None
  private var userAuthorRestricted = false

  private def ensureTagFilterCache(): Unit =
    val videos = StudioBarVideoFilter.Videos
    if !(cachedTagFilterKey._1 eq clipTagCatalog) || !(cachedTagFilterKey._2 eq videos) || cachedTagFilterKey._3 != tagFilter ||
        cachedMenuAuthor != menuAuthorFilter then
      val entries = tagCatalogEntries
      val filtered = ClipTags.filter(entries, tagFilter, clipTagCatalog).filter(e => menuAuthorFilter.forall(_.equalsIgnoreCase(e.author)))
      cachedMenuAuthor = menuAuthorFilter
      val allowed  = ClipTags.allowedIds(entries, tagFilter, clipTagCatalog)
      val counts   = scala.collection.mutable.Map.empty[String, Int]
      filtered.foreach { e =>
        counts(e.figureKey) = counts.getOrElse(e.figureKey, 0) + 1
      }
      cachedTagFiltered = filtered
      cachedTagAllowed =
        val byAuthor = menuAuthorFilter.map(a => entries.filter(_.author.equalsIgnoreCase(a)).map(_.clipId).toSet)
        (allowed, byAuthor) match
          case (None, None)       => None
          case (Some(x), None)    => Some(x)
          case (None, Some(y))    => Some(y)
          case (Some(x), Some(y)) => Some(x.intersect(y))
      cachedFigureCounts = counts.toMap
      cachedTagFilterKey = (clipTagCatalog, videos, tagFilter)

  /** Catalog entries passing the tag selection and the search. */
  private def tagFilteredCatalog: Vector[CatalogEntry] =
    ensureTagFilterCache()
    cachedTagFiltered

  /** Clip ids passing the tag filter; None = no tag filter (nothing restricted). */
  private def tagAllowedIds: Option[Set[String]] =
    ensureTagFilterCache()
    studioBarPositionSafe match
      case None => cachedTagAllowed
      case Some(p) =>
        val byPos = tagCatalogEntries.filter(_.positions.contains(p)).map(_.clipId).toSet
        Some(cachedTagAllowed.fold(byPos)(_.intersect(byPos)))

  /** The catalog after the tag filter, the Author filter and the unified Position dropdown. */
  private def positionFilteredCatalog: Vector[CatalogEntry] =
    studioBarPositionSafe.fold(tagFilteredCatalog)(p => tagFilteredCatalog.filter(_.positions.contains(p)))

  /** studioBarPosition, also callable before the Position dropdown is filled. */
  private def studioBarPositionSafe: Option[String] = Option(positionSel.value).filter(_.nonEmpty)

  private def catalogHandholdCount(pos: Option[String], hold: String): Int =
    val es = tagFilteredCatalog
    pos match
      case Some(p) if p == StudioBarVideoFilter.Open => es.count(e => e.positions.contains(p) && e.handholds.contains(hold))
      case Some(p) => es.count(_.primaryPosition.contains(p))
      case None    => ClipTags.handholdCount(es, hold)

  private def catalogFigureCount(figureKey: String): Int =
    ensureTagFilterCache()
    cachedFigureCounts.getOrElse(figureKey, 0)

  /** Author dropdown count: clips of the author (for the chosen video figure, if any) passing the tag filter. */
  private def catalogAuthorCount(author: String): Int =
    val es = tagFilteredCatalog.filter(_.author.equalsIgnoreCase(author))
    studioBarFigureKey.fold(es)(k => es.filter(_.figureKey == k)).size

  private var clipTurnCatalog: ClipTurnCatalog = ClipTurnCatalog.Empty

  private def loadClipTurns(): Unit =
    import scala.concurrent.ExecutionContext.Implicits.global
    val init = js.Dynamic.literal(cache = "no-store").asInstanceOf[dom.RequestInit]
    dom.fetch(ClipTurnCatalog.Url, init).toFuture.foreach { resp =>
      if resp.ok then
        resp.text().toFuture.foreach { body =>
          val next = ClipTurnCatalog.decode(body)
          if next.entries.nonEmpty then
            clipTurnCatalog = next
            updateLeaderboard(currentBeat)
            syncBarButton()
        }
    }

  private def loadClipTags(): Unit =
    import scala.concurrent.ExecutionContext.Implicits.global
    val init = js.Dynamic.literal(cache = "no-store").asInstanceOf[dom.RequestInit]
    dom.fetch(ClipTags.Url, init).toFuture.foreach { resp =>
      if resp.ok then
        resp.text().toFuture.foreach { body =>
          val next = ClipTags.decode(body)
          if next.entries.nonEmpty then
            clipTagCatalog = next
            refreshTagUi()
        }
    }
    loadClipTurns()

  private def buildTagFilter(panel: html.Element): Unit =
    tagFilterBtn.id = "tag-filter-toggle"
    tagFilterBtn.setAttribute("type", "button")
    tagFilterBtn.setAttribute("aria-label", "Tags")
    tagFilterBtn.setAttribute("aria-haspopup", "dialog")
    tagFilterBtn.title = "Filter clips by tags (Style, Level, Figure, Element, Position) and search"
    ClipTags.MenuFacets.foreach { f =>
      val sel = tagFacetSels(f)
      sel.id = "tag-facet-" + f.label.toLowerCase
      sel.classList.add("tag-facet-select")
      sel.setAttribute("aria-label", f.label)
      sel.title = s"Filter clips by ${f.label} (same selection as the Tags popover)"
      sel.onchange = _ =>
        val chosen = Option(sel.value).filter(_.nonEmpty)
        tagFilter = ClipTags.withFacetChoice(tagFilter, clipTagCatalog, f, chosen)
        tagPopoverKey = ""
        refreshTagUi()
        showFirstMatchingVideo(keepCurrent = false)
        sel.blur()
    }
    tagFilterBtn.onclick = e =>
      e.stopPropagation()
      tagPopoverOpen = !tagPopoverOpen
      tagPopoverKey = ""
      refreshTagUi()
      tagFilterBtn.blur()
    tagPopover.id = "tag-popover"
    tagPopover.setAttribute("role", "dialog")
    tagPopover.setAttribute("aria-label", "Tag filter")
    tagPopover.style.display = "none"
    tagPopover.onclick = e => e.stopPropagation()
    document.body.appendChild(tagPopover)
    document.addEventListener("click", (_: dom.Event) =>
      if tagPopoverOpen then
        tagPopoverOpen = false
        refreshTagUi())
    document.addEventListener("keydown", (e: dom.Event) =>
      if tagPopoverOpen && e.asInstanceOf[dom.KeyboardEvent].key == "Escape" then
        tagPopoverOpen = false
        refreshTagUi())
    loadClipTags()

  private def tagButtonText: String =
    val n = tagFilter.selected.size
    if n == 0 && tagFilter.query.trim.isEmpty then "Tags" else s"Tags ($n) \u00b7 ${tagFilteredCatalog.size}"

  private def setTagFilter(f: TagFilter): Unit =
    tagFilter = f
    tagPopoverKey = ""
    refreshTagUi()

  /** Position dropdown counts: every catalog entry once (its primary position), after the tag filter. */
  private def refreshPositionCounts(): Unit =
    val es = tagFilteredCatalog
    val key = es.size.toString + "#" + tagFilter.toString + "#" + clipTagCatalog.entries.size + "#" + YoutubeTrainingClips.catalog.size
    if key != positionCountKey then
      positionCountKey = key
      (0 until positionSel.options.length).map(i => positionSel.options(i).asInstanceOf[html.Option]).find(_.value == "").foreach { o =>
        val text = ClipTags.withCount(ClipTags.facetAllLabel(TagFacet.Position), es.size)
        if o.text != text then o.text = text
      }
      Position.values.foreach { p =>
        (0 until positionSel.options.length).map(i => positionSel.options(i).asInstanceOf[html.Option]).find(_.value == p.toString).foreach { o =>
          val text = ClipTags.withCount(p.toString, ClipTags.positionAnyCount(es, p.toString))
          if o.text != text then o.text = text
        }
      }

  /** Main menu facet dropdowns: options and counts follow the other facets' selection (and the Tags popover). */
  private def refreshTagFacetSelects(): Unit =
    val entries = tagCatalogEntries.filter(e => menuAuthorFilter.forall(_.equalsIgnoreCase(e.author)))
      .filter(e => studioBarPositionSafe.forall(e.positions.contains))
    ClipTags.MenuFacets.foreach { f =>
      val sel = tagFacetSels(f)
      val chosen = ClipTags.selectedInFacet(tagFilter, clipTagCatalog, f)
      val opts = Vector("" -> ClipTags.withCount(ClipTags.facetAllLabel(f), ClipTags.facetAllCount(entries, tagFilter, clipTagCatalog, f))) ++
        ClipTags.facetOptions(entries, tagFilter, clipTagCatalog, f) ++
        (if chosen.size > 1 then Vector("__multiple__" -> s"${chosen.size} selected") else Vector.empty)
      val key = opts.map((v, l) => v + "=" + l).mkString("|")
      if sel.getAttribute("data-key") != key then
        sel.innerHTML = ""
        opts.foreach { (v, l) =>
          val o = el[html.Option]("option", text = l); o.value = v; sel.appendChild(o)
        }
        sel.setAttribute("data-key", key)
      val want = if chosen.size > 1 then "__multiple__" else chosen.headOption.getOrElse("")
      if sel.value != want then sel.value = want
      sel.disabled = clipTagCatalog.entries.isEmpty
    }

  /** Yellow highlight of every filter dropdown that restricts the selection (anything other than "All ..."). */
  private def highlightActiveFilters(): Unit =
    def mark(e: html.Element, active: Boolean): Unit = e.classList.toggle("filter-active", active)
    ClipTags.MenuFacets.filterNot(_ == TagFacet.Position).foreach { f =>
      val sel = tagFacetSels(f)
      mark(sel, Option(sel.value).exists(_.nonEmpty))
    }
    mark(positionSel, positionSel.value.nonEmpty)
    mark(studioAuthorSel, menuAuthorFilter.isDefined || userAuthorRestricted)
    // "All Handholds" (empty value) is the unfiltered default and is never highlighted
    mark(handHoldSel, Option(handHoldSel.value).exists(_.nonEmpty))

  /** After a filter change: show the first matching video of the Video dropdown, unless the shown video still matches
    * and the change did not narrow the list (keepCurrent). With no matching video nothing changes.
    */
  private def showFirstMatchingVideo(keepCurrent: Boolean): Unit =
    refreshStudioBarVideosUnguarded()
    val list = (0 until variantSel.options.length).map(i => variantSel.options(i).asInstanceOf[html.Option])
      .filter(o => !o.disabled && o.value.startsWith(StudioBarVideoFilter.VideoClipPrefix)).map(_.value).toVector
    if list.isEmpty then return
    val current = currentStudioVideo.map(m => StudioBarVideoFilter.VideoClipPrefix + m)
    if keepCurrent && current.exists(list.contains) then return
    if current.contains(list.head) && Option(variantSel.value).contains(list.head) then return
    variantSel.value = list.head
    studioBarVideoFigureChosen()

  private def refreshTagUi(): Unit =
    highlightActiveFilters()
    refreshPositionCounts()
    refreshTagFacetSelects()
    val btnText = tagButtonText
    if tagFilterBtn.textContent != btnText then tagFilterBtn.textContent = btnText
    tagFilterBtn.classList.toggle("active", !tagFilter.isEmpty)
    refreshStudioBarVideos()
    if !tagPopoverOpen then
      if tagPopover.style.display != "none" then tagPopover.style.display = "none"
    else
      renderTagPopover()

  private def renderTagPopover(): Unit =
    val entries = tagCatalogEntries
    val shown   = tagFilteredCatalog
    val key = tagFilter.toString + "#" + entries.size + "#" + clipTagCatalog.entries.size + "#" + shown.map(_.clipId).hashCode
    tagPopover.style.display = "block"
    val r = tagFilterBtn.getBoundingClientRect()
    tagPopover.style.left = math.max(8.0, math.min(r.left, dom.window.innerWidth - 560.0)) + "px"
    tagPopover.style.top = (r.bottom + 6.0) + "px"
    if key == tagPopoverKey then return
    tagPopoverKey = key
    // keep the search text and focus across re-renders
    val active = Option(document.activeElement).exists(_ == tagSearchInput)
    val caret = if active then tagSearchInput.selectionStart else 0
    tagPopover.innerHTML = ""
    val head = el[html.Div]("div", "tag-popover-head")
    tagSearchInput.placeholder = "Search clips, figures, authors, tags\u2026"
    tagSearchInput.value = tagFilter.query
    head.appendChild(tagSearchInput)
    val modeBtn = el[html.Button]("button", "tag-mode", if tagFilter.mode == TagMode.All then "Match: All" else "Match: Any")
    modeBtn.id = "tag-mode"
    modeBtn.setAttribute("type", "button")
    modeBtn.title = "All: clips must have every selected tag (AND). Any: clips with at least one selected tag (OR)."
    modeBtn.onclick = _ => setTagFilter(tagFilter.copy(mode = if tagFilter.mode == TagMode.All then TagMode.Any else TagMode.All))
    head.appendChild(modeBtn)
    val clearBtn = el[html.Button]("button", "tag-clear", "Clear")
    clearBtn.id = "tag-clear"
    clearBtn.setAttribute("type", "button")
    clearBtn.onclick = _ => setTagFilter(TagFilter(mode = tagFilter.mode))
    head.appendChild(clearBtn)
    tagPopover.appendChild(head)
    val summary = el[html.Div]("div", "tag-summary", s"${shown.size} of ${entries.size} clips")
    summary.id = "tag-summary"
    tagPopover.appendChild(summary)
    clipTagCatalog.facets.foreach { f =>
      val defs = clipTagCatalog.tagsOf(f)
      if defs.nonEmpty then
        val row = el[html.Div]("div", "tag-facet")
        row.setAttribute("data-facet", f.label)
        val cap = el[html.Div]("div", "tag-facet-label", ClipTags.withCount(f.label, ClipTags.facetCount(entries, tagFilter, clipTagCatalog, f)))
        row.appendChild(cap)
        val pills = el[html.Div]("div", "tag-pills")
        defs.foreach { t =>
          val n = ClipTags.tagCount(entries, tagFilter, clipTagCatalog, t.id)
          val on = tagFilter.selected.contains(t.id)
          val b = el[html.Button]("button", if on then "tag-pill active" else "tag-pill", ClipTags.withCount(t.label, n))
          b.setAttribute("type", "button")
          b.setAttribute("data-tag", t.id)
          b.setAttribute("aria-pressed", on.toString)
          b.title = t.description
          if n == 0 && !on then b.disabled = true
          b.onclick = _ => setTagFilter(tagFilter.toggle(t.id))
          pills.appendChild(b)
        }
        row.appendChild(pills)
        tagPopover.appendChild(row)
    }
    val list = el[html.Div]("div", "tag-results")
    list.id = "tag-results"
    shown.foreach { e =>
      val item = el[html.Button]("button", "tag-result")
      item.setAttribute("type", "button")
      item.setAttribute("data-clip", e.clipId)
      val name = el[html.Span]("span", "tag-result-name", s"${e.author} \u00b7 ${e.label}")
      item.appendChild(name)
      val tl = e.tagIds.toVector.flatMap(clipTagCatalog.tag).map(_.label)
      item.appendChild(el[html.Span]("span", "tag-result-tags", tl.mkString(", ")))
      item.onclick = _ =>
        tagPopoverOpen = false
        openCatalogEntry(e)
        refreshTagUi()
      list.appendChild(item)
    }
    tagPopover.appendChild(list)
    if active then
      tagSearchInput.focus()
      tagSearchInput.setSelectionRange(caret, caret)

  private val tagFacetSels: Map[TagFacet, html.Select] = ClipTags.MenuFacets.map(f => f -> el[html.Select]("select")).toMap

  private val tagSearchInput = el[html.Input]("input", "tag-search")
  tagSearchInput.id = "tag-search"
  tagSearchInput.setAttribute("type", "search")
  tagSearchInput.oninput = _ =>
    tagFilter = tagFilter.copy(query = tagSearchInput.value)
    tagPopoverKey = ""
    refreshTagUi()
  tagSearchInput.onkeydown = e => e.stopPropagation()

  /** Opens a catalog entry chosen in the Tags result list. */
  private def openCatalogEntry(e: CatalogEntry): Unit =
    if e.kind == "built-in-dsl" then
      if Option(youtubeClip).flatten.isDefined then clearYoutubeClip()
      pickFigure(e.menuValue)
    else
      pickFigure(e.menuValue)
      syncStudioBarAuthor()

  /** "Clear" at the end of the main menu (the Tags popover with its Clear is no longer in the menu): resets Style,
    * Level, Position, Author, Figure and Element to "All".
    */
  private def buildMenuClear(panel: html.Element): Unit =
    val clear = el[html.Button]("button", "menu-clear", "Clear")
    clear.id = "menu-clear"
    clear.setAttribute("type", "button")
    clear.title = "Reset all filters (Style, Level, Position, Author, Figure, Element)"
    clear.onclick = _ =>
      menuAuthorFilter = None
      userAuthorRestricted = false
      studioBarAuthor = None
      tagFilter = TagFilter(mode = tagFilter.mode)
      tagPopoverKey = ""
      handHoldSel.value = ""
      if positionSel.value.nonEmpty then
        positionSel.value = ""
        positionSel.dispatchEvent(dom.Event("change"))
      refreshTagUi()
      studioAuthorSel.value = ""
      if (0 until variantSel.options.length).exists(i => variantSel.options(i).asInstanceOf[html.Option].value == "") then
        variantSel.value = ""
      highlightActiveFilters()
      clear.blur()
    val field = el[html.Div]("div", "field")
    val cap   = el[html.Span]("span", "caption")
    cap.innerHTML = "&nbsp;"
    field.append(cap, clear)
    val videoField = variantSel.parentElement
    if videoField != null && videoField.parentElement == panel then
      if videoField.nextSibling != null then panel.insertBefore(field, videoField.nextSibling) else panel.appendChild(field)
    else panel.appendChild(field)

  private def buildStudioBarAuthor(panel: html.Element): Unit =
    studioAuthorSel.id = "studio-author"
    studioAuthorSel.setAttribute("aria-label", "Author")
    studioAuthorSel.title = "Author of the video figure chosen in Figure (Salsa Studio: the synthesized dance)"
    studioAuthorSel.onchange = _ => { if !updatingStudioBar then studioBarAuthorChanged(); studioAuthorSel.blur() }
    val field = el[html.Div]("div", "field")
    val cap   = el[html.Span]("span", "caption")
    cap.textContent = "Author"
    field.append(cap, studioAuthorSel)
    // Author right after Handholds (final main menu: Style, Level, Position, Handhold, Author, Figure, Element, Video)
    val figureField = handHoldSel.parentElement
    if figureField != null && figureField.parentElement == panel then
      if figureField.nextSibling != null then panel.insertBefore(field, figureField.nextSibling) else panel.appendChild(field)
    else panel.appendChild(field)
    refreshStudioBarVideos()

  private def studioBarHasVideos: Boolean =
    StudioBarVideoFilter.barFigureOptions(studioBarPosition, studioBarHandHold).nonEmpty

  private def studioBarPosition: Option[String] = Option(positionSel.value).filter(_.nonEmpty)
  private def studioBarHandHold: Option[String] = HandHoldChoice.parse(handHoldSel.value).map(HandHoldChoice.value)

  private def studioBarSetOptions(sel: html.Select, options: Vector[(String, String)], chosen: String): Unit =
    sel.innerHTML = ""
    options.foreach { (value, text) =>
      val o = el[html.Option]("option", text = text); o.value = value
      sel.appendChild(o)
    }
    if options.exists(_._1 == chosen) then sel.value = chosen else sel.selectedIndex = 0

  /** Lists the video figures matching Position / Handholds in the existing Figure dropdown and updates Author. */
  private def refreshStudioBarVideos(): Unit =
    if !updatingStudioBar then
      updatingStudioBar = true
      try refreshStudioBarVideosUnguarded()
      finally updatingStudioBar = false

  /** Handholds dropdown: each hold with the number of videos of the current Position (Open) using it. Text only changes
    * when the count changes, so the animation loop never rewrites the options.
    */
  private def refreshStudioBarHandHoldCounts(): Unit =
    val pos = studioBarPosition
    val allCount =
      val es = tagFilteredCatalog
      pos match
        case Some(p) => es.count(_.positions.contains(p))
        case None    => es.size
    if handHoldSel.options.length > 0 then
      val all = handHoldSel.options(0).asInstanceOf[html.Option]
      if all.value == "" then
        val text = StudioBarVideoFilter.withCount("All Handholds", allCount)
        if all.text != text then all.text = text
    HandHoldChoice.Options.foreach { (h, label) =>
      (0 until handHoldSel.options.length).map(i => handHoldSel.options(i).asInstanceOf[html.Option]).find(_.value == HandHoldChoice.value(h)).foreach { o =>
        val text = StudioBarVideoFilter.withCount(label, catalogHandholdCount(pos, HandHoldChoice.value(h)))
        if o.text != text then o.text = text
      }
    }

  /** Steps and Variant are optional: while a video is shown they are disabled (they do not affect the video). */
  private def applyStudioBarOptionalSteps(): Unit =
    val videoShown = currentStudioVideo.exists(v => v.startsWith(YoutubeTrainingClips.MenuPrefix) || CaptureTake.parse(v).exists(_.isCaptureOnly))
    if videoShown then
      if !figureSel.disabled then figureSel.disabled = true
      if !travelSel.disabled then travelSel.disabled = true
    else if figureSel.disabled then
      figureSel.disabled = false
      applyTravelAvailability()

  private def refreshStudioBarVideosUnguarded(): Unit =
    refreshStudioBarHandHoldCounts()
    applyStudioBarOptionalSteps()
    import StudioBarVideoFilter.*
    val pos  = studioBarPosition
    val hold = studioBarHandHold
    val allowedFigures = tagAllowedIds
    // one option per video: videos that share a figure key (El Uno, Setenta, ... of two authors) stay separate;
    // identical display names get " (1)", " (2)", ...
    val vidEntries = (if pos.isEmpty then StudioBarVideoFilter.Videos.filter(v => hold.forall(v.handholds.contains)) else barVideoEntries(pos, hold)).filter(v => allowedFigures.forall(_.contains(ClipTags.clipIdOfMenuValue(v.menuValue))))
    val vidLabels = disambiguateLabels(vidEntries.map(_.figureLabel))
    val vids = vidEntries.zip(vidLabels).map((v, l) => (VideoClipPrefix + v.menuValue) -> l)
    val dsl: Vector[(String, String)] = Vector("" -> StudioBarVideoFilter.withCount("All Videos", vidEntries.size))
    val key = pos.getOrElse("") + "|" + hold.getOrElse("") + "|" + HandHoldChoice.value(handHold) + "|" + tagFilter.toString + "|" + tagCatalogEntries.size
    if key != studioBarOptionKey || variantSel.options.length != dsl.size + vids.size then
      studioBarOptionKey = key
      val prev = variantSel.value
      studioBarSetOptions(variantSel, dsl ++ vids, prev)
      if studioBarFigureKey.exists(k => !vidEntries.exists(_.figureKey == k)) then
        studioBarFigureKey = None
        studioBarClipValue = None
      if studioBarFigureKey.isDefined then variantSel.value = clipOptionFor(vidEntries, studioBarFigureKey, studioBarAuthor)
    // videos of a position other than Open: Figure is usable there too (it is otherwise only enabled in Open)
    val position = pos.flatMap(p => Position.values.find(_.toString == p))
    variantSel.disabled = false
    refreshStudioBarAuthors()

  /** The user chose "Salsa Studio" in Author while a video figure is shown: keep the synthesized dance until the next
    * Figure / Position / Handholds choice (which defaults Author again).
    */
  private var studioBarExplicitStudioAuthor = false

  private def refreshStudioBarAuthors(): Unit =
    val authors = StudioBarVideoFilter.barAuthorOptions(studioBarPosition, studioBarHandHold, studioBarFigureKey)
    if studioBarAuthor.exists(a => !authors.contains(a)) then studioBarAuthor = None
    // Author never stays on "Salsa Studio" while a video figure is shown, unless the user chose Salsa Studio there:
    // default to the first matching author and open its video (only when something changes, never every frame)
    var openDefault = false
    if studioBarFigureKey.isDefined && studioBarAuthor.isEmpty && !studioBarExplicitStudioAuthor &&
        Option(variantSel.value).exists(isVideoOption) then
      studioBarAuthor = StudioBarVideoFilter.defaultAuthor(studioBarPosition, studioBarHandHold, studioBarFigureKey)
      openDefault = studioBarAuthor.isDefined
    // never rewrite the <option>s while nothing changed: doing it every frame closes / freezes an open native dropdown
    val key = authors.mkString("|") + "#" + studioBarAuthor.getOrElse("") + "#" + studioBarFigureKey.isEmpty +
      "#" + studioBarPosition.getOrElse("") + "#" + studioBarFigureKey.getOrElse("") + "#" + tagFilter.toString + "#" + tagFilteredCatalog.size + "#" + tagCatalogEntries.size
    if key != studioBarAuthorKey then
      studioBarAuthorKey = key
      // no video figure chosen: the Author dropdown lists every catalog author with its clip count (they add up to
      // the catalog, 247 today); with a video figure: the authors of that figure, counted for that figure
      val authorOpts: Vector[(String, String)] =
        if studioBarFigureKey.isEmpty then
          ("", ClipTags.withCount("All authors", positionFilteredCatalog.size)) +:
            ClipTags.authorCounts(positionFilteredCatalog).map((a, n) => a -> ClipTags.withCount(a, n))
        else
          ("", ClipTags.withCount(StudioAuthorLabel, catalogAuthorCount(ClipTags.StudioAuthor))) +: authors
            .filter(a => tagAllowedIds.forall(ids => tagCatalogEntries.exists(e => ids.contains(e.clipId) && e.author.equalsIgnoreCase(a))))
            .map(a => a -> ClipTags.withCount(a, catalogAuthorCount(a)))
      studioBarSetOptions(studioAuthorSel, authorOpts, studioBarAuthor.getOrElse(""))
      studioAuthorSel.removeAttribute("data-menu-key")
    // usable only while a video figure is chosen in the Figure dropdown
    val videoFigureShown = studioBarFigureKey.isDefined && Option(variantSel.value).exists(isVideoOption)
    // no video figure chosen: Author stays usable as a catalog filter (main menu: Author, Style, Level, Figure, Element, Position)
    studioAuthorSel.disabled = false
    if false then menuAuthorFilter = None
    else
      val pool = studioBarPositionSafe.fold(ClipTags.filter(tagCatalogEntries, tagFilter, clipTagCatalog))(p =>
        ClipTags.filter(tagCatalogEntries, tagFilter, clipTagCatalog).filter(_.positions.contains(p)))
      val opts = ("", ClipTags.withCount("All authors", pool.size)) +:
        ClipTags.authorCounts(pool).map((a, n) => a -> ClipTags.withCount(a, n))
      if menuAuthorFilter.exists(a => !pool.exists(_.author.equalsIgnoreCase(a))) then menuAuthorFilter = None
      val akey = "menu#" + opts.map((v, l) => v + "=" + l).mkString("|")
      if studioAuthorSel.getAttribute("data-menu-key") != akey then
        studioBarSetOptions(studioAuthorSel, opts, menuAuthorFilter.getOrElse(""))
        studioAuthorSel.setAttribute("data-menu-key", akey)
      studioAuthorSel.value = menuAuthorFilter.getOrElse("")
    if openDefault && !studioBarOpeningVideo then openStudioBarVideo()

  /** A parent dropdown (Position or Handholds) was chosen by the user: move the child dropdowns to the first option with
    * at least one matching item, so the user never lands on an empty (0) choice. A synthesized DSL figure the user
    * chose explicitly in Figure is kept. Programmatic updates (Video menu sync) never cascade.
    */
  private def studioBarParentChanged(handholdMayDefault: Boolean): Unit =
    if updatingStudioBar then return
    studioBarExplicitStudioAuthor = false
    updatingStudioBar = true
    try
      import StudioBarVideoFilter.*
      if handholdMayDefault && Option(handHoldSel.value).exists(_.nonEmpty) then
        val holds = HandHoldChoice.Options.map((h, _) => HandHoldChoice.value(h))
        defaultHandHold(studioBarPosition, studioBarHandHold, holds).foreach { h =>
          handHoldSel.value = h
          HandHoldChoice.parse(h).foreach(hh => handHold = hh)
        }
      refreshStudioBarVideosUnguarded()
      if studioBarPosition.isDefined && !studioBarExplicitDslFigure then
        // a video figure already chosen stays while it still has matching authors here
        val keptFigure = studioBarFigureKey.filter(k =>
          barFigureOptions(studioBarPosition, studioBarHandHold).exists(_._1 == k) &&
            figureAuthorCount(studioBarPosition, studioBarHandHold, k) > 0)
        keptFigure.orElse(defaultVideoFigure(studioBarPosition, studioBarHandHold)) match
          case Some(k) =>
            val value = clipOptionFor(barVideoEntries(studioBarPosition, studioBarHandHold), Some(k), studioBarAuthor)
            if (0 until variantSel.options.length).exists(i => variantSel.options(i).asInstanceOf[html.Option].value == value) then
              studioBarFigureKey = Some(k)
              studioBarClipValue = Some(value)
              variantSel.value = value
          case None =>
            studioBarFigureKey = None
        val authors = barAuthorOptions(studioBarPosition, studioBarHandHold, studioBarFigureKey)
        studioBarAuthor = studioBarFigureKey.flatMap { k =>
          studioBarAuthor.filter(authors.contains).orElse(defaultAuthor(studioBarPosition, studioBarHandHold, Some(k)))
        }
        refreshStudioBarAuthors()
        if studioBarAuthor.isDefined then openStudioBarVideo()
      else if studioBarPosition.isEmpty then
        studioBarFigureKey = None
        studioBarAuthor = None
        refreshStudioBarAuthors()
    finally updatingStudioBar = false

  /** The user picked a synthesized DSL figure (e.g. "— none —", Right Turn) in Figure: keep it across parent changes. */
  private var studioBarExplicitDslFigure = false

  private def studioBarVideoFigureChosen(): Unit =
    studioBarExplicitStudioAuthor = false
    studioBarExplicitDslFigure = false
    val picked = videoOfOption(variantSel.value)
    studioBarClipValue = picked.map(v => StudioBarVideoFilter.VideoClipPrefix + v.menuValue)
    studioBarFigureKey = picked.map(_.figureKey).orElse(Some(variantSel.value.stripPrefix(StudioBarVideoFilter.VideoFigurePrefix)))
    // Figure -> Author: the author of the picked video, else the first matching author, and open its video
    studioBarAuthor = picked.map(_.author).orElse(StudioBarVideoFilter.defaultAuthor(studioBarPosition, studioBarHandHold, studioBarFigureKey))
    refreshStudioBarAuthors()
    openStudioBarVideo()

  private def studioBarDslFigureChosen(): Unit =
    studioBarExplicitDslFigure = true
    studioBarFigureKey = None
    studioBarAuthor = None
    refreshStudioBarAuthors()

  private def studioBarAuthorChanged(): Unit =
    studioBarAuthor = Option(studioAuthorSel.value).filter(_.nonEmpty)
    userAuthorRestricted = studioBarAuthor.isDefined
    studioBarExplicitStudioAuthor = studioBarAuthor.isEmpty && studioBarFigureKey.isDefined
    if true then
      // Author in the main menu is always a catalog filter, also while a video is shown
      menuAuthorFilter = studioBarAuthor
      studioBarAuthor = None
      tagPopoverKey = ""
      refreshTagUi()
      showFirstMatchingVideo(keepCurrent = false)
      highlightActiveFilters()
      return
    if studioBarAuthor.isEmpty then
      // back to the synthesized dance (also leaving a Library of Dance capture-only take, which would otherwise
      // become the shown video again and be reflected back into the bar)
      if Option(youtubeClip).flatten.isDefined then clearYoutubeClip()
      if capture.active && capture.take.isCaptureOnly then setCapture(capture.withModel(BodyModel.SmplxClothed))
      if CaptureTake.parse(figureMenu.value).exists(_.isCaptureOnly) then figureMenu.value = figureSel.value
      // the synthesized BasicStep is also the Library of Dance "BasicStep" entry: it is not a newly opened video here
      studioBarSyncedVideo = currentStudioVideo.orElse(Some(CaptureTake.BasicStep.label))
      studioBarSyncInit = true
    else openStudioBarVideo()
    highlightActiveFilters()

  private def openStudioBarVideo(): Unit =
    val explicit = studioBarClipValue.flatMap(cv => videoOfOption(cv))
    explicit.orElse(StudioBarVideoFilter.barResolve(studioBarPosition, studioBarHandHold, studioBarFigureKey, studioBarAuthor)).foreach { v =>
      if currentStudioVideo.forall(_ != v.menuValue) then
        studioBarOpeningVideo = true
        try pickFigure(v.menuValue)
        finally studioBarOpeningVideo = false
      studioBarSyncedVideo = Some(v.menuValue)
      studioBarSyncInit = true
    }

  /** The video currently shown, as its Video menu value (YouTube clip id or Library of Dance take label). */
  private def currentStudioVideo: Option[String] =
    Option(youtubeClip).flatten.map(_.id).orElse {
      val a = activeFigureName
      CaptureTake.parse(a).filter(_ => capture.active || figureMenu.value == a).map(_.label)
    }

  /** A video opened through the Video menu is shown in the Salsa Studio bar's Figure and Author dropdowns. */
  private def syncStudioBarAuthor(): Unit =
    if updatingStudioBar then return
    updatingStudioBar = true
    try syncStudioBarAuthorUnguarded()
    finally updatingStudioBar = false

  private var lastStudioBarFrameKey = ""

  private def syncStudioBarAuthorUnguarded(): Unit =
    val now = currentStudioVideo
    val frameKey = studioBarPosition.getOrElse("") + "|" + studioBarHandHold.getOrElse("") + "|" +
      HandHoldChoice.value(handHold) + "|" + now.getOrElse("") + "|" + studioBarFigureKey.getOrElse("") + "|" +
      studioBarAuthor.getOrElse("") + "|" + tagFilter.toString + "|" + clipTagCatalog.entries.size + "|" +
      YoutubeTrainingClips.catalog.size + "|" + studioBarSyncInit + "|" + variantSel.value
    if frameKey == lastStudioBarFrameKey then return
    refreshStudioBarVideosUnguarded()
    lastStudioBarFrameKey = studioBarPosition.getOrElse("") + "|" + studioBarHandHold.getOrElse("") + "|" +
      HandHoldChoice.value(handHold) + "|" + now.getOrElse("") + "|" + studioBarFigureKey.getOrElse("") + "|" +
      studioBarAuthor.getOrElse("") + "|" + tagFilter.toString + "|" + clipTagCatalog.entries.size + "|" +
      YoutubeTrainingClips.catalog.size + "|" + studioBarSyncInit + "|" + variantSel.value
    val firstSync = !studioBarSyncInit
    if !studioBarSyncInit || now != studioBarSyncedVideo then
      studioBarSyncInit = true
      studioBarSyncedVideo = now
      now.flatMap(StudioBarVideoFilter.videoOf) match
        case Some(v) =>
          studioBarFigureKey = Some(v.figureKey)
          studioBarAuthor = Some(v.author)
          // show the video's position in Position (display only, the dance itself is unchanged) so Figure lists it
          // (also when the shown position does not contain the video, e.g. Closed while an Open video is opened)
          // not at startup: with no Position chosen the bar starts empty and Author stays disabled
          if !firstSync && !studioBarPosition.exists(v.positions.contains) then v.positions.headOption.foreach(p => positionSel.value = p)
          // keep "All Handholds" unless the user picked a specific hold
          refreshStudioBarVideosUnguarded()
          val value = StudioBarVideoFilter.VideoClipPrefix + v.menuValue
          if (0 until variantSel.options.length).exists(i => variantSel.options(i).asInstanceOf[html.Option].value == value) then
            studioBarClipValue = Some(value)
            variantSel.value = value
          refreshStudioBarAuthors()
        case None =>
          if studioBarFigureKey.isDefined then
            studioBarFigureKey = None
            studioBarAuthor = None
            refreshStudioBarVideosUnguarded()

  private def studioBarStatus(): js.Dynamic =
    def opts(sel: html.Select): js.Array[String] = js.Array(sel.options.toSeq.map(o => o.asInstanceOf[html.Option].text)*)
    js.Dynamic.literal(
      position = positionSel.value, handhold = handHoldSel.value, figure = variantSel.value, author = studioAuthorSel.value,
      figureOptions = opts(variantSel), authorOptions = opts(studioAuthorSel),
      handholdOptions = opts(handHoldSel), positionOptions = opts(positionSel), stepsDisabled = figureSel.disabled,
      variantDisabledNow = travelSel.disabled, figureDisabled = variantSel.disabled, authorDisabled = studioAuthorSel.disabled,
      currentVideo = currentStudioVideo.getOrElse(""))

  /** The 1-based bar currently playing (live during playback, seek, beat clicks, and step arrows). */
  private def currentPlayingBar: Int =
    val bars = activeBars
    if bars <= 1 then 1
    else if capture.active then
      captured match
        case Some(c) =>
          val t = c.clipTimeAt(currentBeat)
          math.max(1, math.min(bars, CaptureSettings.barAt(activeBaseCapture, t)))
        case None => barRange.from
    else
      val b = if staticPosition.isDefined then 0.0 else math.max(0.0, currentBeat)
      (math.floor(b / BarButton.CountsPerBar.toDouble).toInt % bars) + 1

  /** Jumps playback to a relative beat inside the active range, keeping playing/paused state. */
  private def seekToRelativeBeat(targetBeat: Double): Unit =
    endAt = None
    staticPosition.foreach(p => startFromStatic(p))
    clock match
      case Some(_) =>
        val now = audio.now
        clock = Some(BeatClock.start(bpm, now, targetBeat))
        audio.reset(now)
        band.countVoice.restart()
      case None =>
        pausedBeat = targetBeat
    syncCurrentBar()

  /** Applies a new bar range from the Variant B bar strip (chip tap or handle drag), seeking or clamping the playhead. */
  private def applyBarRange(nextRange0: BarButton.Range, seekBar: Option[Int]): Unit =
    if !capture.active then return
    val bars      = activeBars
    val oldRange  = barRange
    val nextRange = BarButton.clamp(nextRange0, bars)
    val targetBeat = seekBar match
      case Some(b) => BarButton.beatOfBar(nextRange, b)
      case None    => BarButton.reanchorBeat(oldRange, nextRange, currentBeat, looped = !capture.once)
    if nextRange == oldRange then
      seekBar.foreach(_ => seekToRelativeBeat(targetBeat))
      syncBarButton()
    else
      val nextCapture0 = BarButton.counts(nextRange, bars) match
        case Some((f, t)) => capture.withRange(f, t)
        case None         => capture.withFullClip
      val nextCapture = CaptureSettings.normalized(nextCapture0)
      val wasPlaying  = clock.isDefined
      if wasPlaying then
        clock = None
        band.countVoice.restart()
      transport = transport.copy(beat = targetBeat).withCapture(nextCapture)
      pausedBeat = targetBeat
      endAt = None
      captured = capturedOf(nextCapture)
      applyVisibility()
      syncCaptureBar()
      if wasPlaying then togglePlay()
      syncCurrentBar()

  private def tapBar(b: Int): Unit =
    if !capture.active then return
    val res = BarButton.tap(barRange, b, activeBars)
    applyBarRange(res.range, Some(res.seekBar))

  private def resetFullBarRange(): Unit =
    if !capture.active then return
    applyBarRange(BarButton.fullClip(activeBars), None)

  /** Speeds of the video speed button (factors of the video native tempo). */
  private val SpeedFactors = Vector(1.0, 0.75, 0.5) // 0.25x of the video tempo is below Tempo.Min (80 BPM)
  private def videoSourceBpm: Double = captured.fold(gvhmrBinding.sourceBpm)(_.binding.sourceBpm)
  private def stepHasVideo: Boolean = BarButton.hasVideo(currentStep) && (capture.active || smplxDslActive)
  private def clickSpeed(): Unit =
    val src = videoSourceBpm
    val cur = SpeedFactors.indexWhere(f => math.abs(bpm - f * src) < 0.5)
    val next = SpeedFactors((cur + 1) % SpeedFactors.size)
    setBpm(next * src)
    syncVideoTempoButtons()
  private def speedLabel(f: Double): String = (if f == f.floor then f.toInt.toString else f.toString) + "x"
  private def syncVideoTempoButtons(): Unit =
    val show = stepHasVideo
    videoBpmBtn.style.display = if show then "" else "none"
    speedButton.style.display = if show then "" else "none"
    val src = videoSourceBpm
    videoBpmBtn.classList.toggle("active", math.abs(bpm - src) < 0.5)
    val f = SpeedFactors.find(f => math.abs(bpm - f * src) < 0.5)
    speedButton.textContent = f.fold(f"${bpm / src}%.2fx")(speedLabel)
    speedButton.classList.toggle("active", f.isDefined)

  /** Second header row below the main menu: metadata of the shown video / figure and the live Bar & Count. */
  private val videoInfoRow = el[html.Div]("div", "video-info-row")
  private val videoInfoValues = scala.collection.mutable.Map.empty[String, html.Span]
  private var videoInfoKey = ""

  private def buildVideoInfoRow(): Unit =
    videoInfoRow.id = "video-info-row"
    videoInfoRow.setAttribute("role", "status")
    videoInfoRow.setAttribute("aria-label", "Current video info")
    VideoInfoRow.Fields.foreach { f =>
      val item = el[html.Span]("span", "video-info-item")
      item.setAttribute("data-field", f)
      val k = el[html.Span]("span", "video-info-key", f)
      val v = el[html.Span]("span", "video-info-value", "")
      item.append(k, v)
      videoInfoRow.appendChild(item)
      videoInfoValues(f) = v
    }
    document.getElementById("app").appendChild(videoInfoRow)
    placeVideoInfoRow()
    dom.window.addEventListener("resize", (_: dom.Event) => placeVideoInfoRow())

  private def placeVideoInfoRow(): Unit =
    val bar = document.querySelector(".panel.topbar")
    if bar != null then
      val r = bar.getBoundingClientRect()
      videoInfoRow.style.top = s"${math.round(r.bottom + 6)}px"
      videoInfoRow.style.left = s"${math.round(r.left)}px"
      val strip = bandStrip.element.getBoundingClientRect()
      videoInfoRow.style.maxWidth = s"${math.max(200.0, strip.left - r.left - 12)}px"

  private def syncVideoInfoRow(): Unit =
    if videoInfoValues.isEmpty then return
    val menuValue = currentStudioVideo
    val entry = menuValue.flatMap(m => tagCatalogEntries.find(_.menuValue == m))
    val video = menuValue.flatMap(m => YoutubeTrainingClips.catalog.find(_.id == m).map(_.menuLabel)
      .orElse(StudioBarVideoFilter.videoOf(m).map(_.figureLabel))).getOrElse(figure.name)
    val author = entry.map(_.author).orElse(menuValue.flatMap(StudioBarVideoFilter.videoOf).map(_.author)).getOrElse(ClipTags.StudioAuthor)
    val tagIds = entry.map(_.tagIds).orElse(menuValue.map(ClipTags.clipIdOfMenuValue).flatMap(clipTagCatalog.entry).map(_.tagIds)).getOrElse(Set.empty)
    val positions = entry.map(_.positions).getOrElse(Vector.empty)
    val handholds = entry.map(_.handholds).getOrElse(Vector.empty)
    val count = if staticPosition.isDefined then None else Transport.countAt(currentBeat)
    val fields = VideoInfoRow.fields(video, author, clipTagCatalog, tagIds, positions, handholds, currentPlayingBar, count, activeBars)
    val key = fields.map((a, b) => a + "=" + b).mkString("|")
    if key != videoInfoKey then
      videoInfoKey = key
      fields.foreach { (f, v) =>
        videoInfoValues.get(f).foreach { span =>
          val a = span.querySelector("a")
          if a != null then
            val shown = if f == "Video" then v + " ↗" else v
            if a.textContent != shown then a.textContent = shown
          else if span.textContent != v then span.textContent = v
        }
      }
      videoInfoValues.get("Video").foreach { span =>
        val url = videoInfoSourceUrl(menuValue)
        val existing = span.querySelector("a")
        url match
          case Some(u) =>
            val a = if existing != null then existing.asInstanceOf[html.Anchor] else
              val n = el[html.Anchor]("a", "video-info-link")
              n.target = "_blank"
              n.rel = "noopener noreferrer"
              n.title = "Auf YouTube öffnen"
              span.textContent = ""
              span.appendChild(n)
              n
            if a.textContent != fields.head._2 + " ↗" then a.textContent = fields.head._2 + " ↗"
            if a.getAttribute("href") != u then a.setAttribute("href", u)
          case None =>
            if existing != null then span.textContent = fields.head._2
      }
    syncVideoInfoLink(menuValue)
    placeVideoInfoRow()

  private def libraryOfDanceSourceUrl(menuValue: Option[String]): Option[String] =
    val label = menuValue.map(_.stripPrefix(StudioBarVideoFilter.VideoClipPrefix))
    label.flatMap {
      case "BasicStep" => Some("https://www.libraryofdance.org/dances/salsa/bas/")
      case "Crossbody Lead" => Some("https://youtu.be/1HgVXEJC2Ps")
      case "Spot Turn" => Some("https://youtu.be/rQDJl9ZlcwQ")
      case "She Goes, He Goes, She Goes" => Some("https://youtu.be/7uao70wkAYE")
      case "Behind-the-Back Hand Change, Spot Turn" => Some("https://youtu.be/hKbFzo9D75s")
      case "Inside Turn" => Some("https://youtu.be/WOCDyNzcKp0")
      case _ => None
    }

  private def videoInfoSourceUrl(menuValue: Option[String]): Option[String] =
    val fromActive = Option(youtubeClip).flatten.map(_.youtubeUrl)
    val fromMenu = menuValue.flatMap { m =>
      val id = m.stripPrefix(StudioBarVideoFilter.VideoClipPrefix)
      YoutubeTrainingClips.catalog.find(c => c.id == id || c.id == m).map(_.youtubeUrl)
    }
    fromActive.orElse(fromMenu).orElse(libraryOfDanceSourceUrl(menuValue))

  private def syncVideoInfoLink(menuValue: Option[String]): Unit =
    videoInfoValues.get("Video").foreach { span =>
      val url = videoInfoSourceUrl(menuValue)
      val existing = span.querySelector("a")
      url match
        case Some(u) =>
          val a =
            if existing != null then existing.asInstanceOf[html.Anchor]
            else
              val n = el[html.Anchor]("a", "video-info-link")
              n.target = "_blank"
              n.rel = "noopener noreferrer"
              n.title = "Auf YouTube öffnen"
              val text = span.textContent
              span.textContent = ""
              span.appendChild(n)
              n.textContent = if text.endsWith("↗") then text else text + " ↗"
              n
          if a.getAttribute("href") != u then a.setAttribute("href", u)
        case None =>
          if existing != null then span.textContent = existing.textContent
    }

  private def syncCurrentBar(): Unit =
    syncVideoInfoRow()
    val cur = currentPlayingBar
    if cur != shownCurrentBar || barGroup.getAttribute("data-current-bar") != cur.toString then
      shownCurrentBar = cur
      barButtons.zipWithIndex.foreach { (b, i) =>
        val isCur = (i + 1) == cur
        b.classList.toggle("current", isCur)
        if isCur then b.setAttribute("aria-current", "true")
        else b.removeAttribute("aria-current")
      }
      barGroup.setAttribute("data-current-bar", cur.toString)

  private def syncBarButton(): Unit =
    val bars  = activeBars
    val range = barRange
    if barButtons.size != bars then
      barButtons.foreach(b => barStrip.removeChild(b))
      barButtons.clear()
      (1 to bars).foreach { n =>
        val b = el[html.Button]("button", "bar-chip", n.toString)
        b.setAttribute("type", "button")
        b.setAttribute("data-bar-select", n.toString)
        b.onclick = _ => tapBar(n)
        barStrip.appendChild(b)
        barButtons += b
      }
    val interactive = capture.active
    val showHandles = interactive && BarButton.showHandles(bars)
    barStrip.classList.toggle("single-bar", bars <= 1)
    barStrip.classList.toggle("disabled", !interactive)
    barStrip.style.setProperty("--bar-count", bars.toString)
    barStrip.style.setProperty("--bar-from", range.from.toString)
    barStrip.style.setProperty("--bar-to", range.to.toString)
    barHandleStart.style.display = if showHandles then "" else "none"
    barHandleEnd.style.display   = if showHandles then "" else "none"
    barHandleStart.setAttribute("aria-valuemin", "1")
    barHandleStart.setAttribute("aria-valuemax", range.to.toString)
    barHandleStart.setAttribute("aria-valuenow", range.from.toString)
    barHandleStart.setAttribute("aria-valuetext", "Phrase " + range.from)
    barHandleEnd.setAttribute("aria-valuemin", range.from.toString)
    barHandleEnd.setAttribute("aria-valuemax", bars.toString)
    barHandleEnd.setAttribute("aria-valuenow", range.to.toString)
    barHandleEnd.setAttribute("aria-valuetext", "Phrase " + range.to)
    barButtons.zipWithIndex.foreach { (b, i) =>
      val n  = i + 1
      val in = range.contains(n)
      b.classList.toggle("in-range", in)
      val turnsTip = lastLeaderTable.map(_.barTurnsLabel(n)).filter(_.nonEmpty).fold("")(" \u00b7 " + _)
      b.title = "Phrase " + n + ": counts " + ((n - 1) * 8 + 1) + "-" + (n * 8) + turnsTip
      b.asInstanceOf[js.Dynamic].disabled = !interactive
    }
    barGroup.setAttribute("data-bars", bars.toString)
    barGroup.setAttribute("data-from", range.from.toString)
    barGroup.setAttribute("data-to", range.to.toString)
    barGroup.setAttribute("data-range", range.label)
    shownCurrentBar = 0
    syncCurrentBar()

  // ---- collapsible bars (engine CollapsibleBars): Menu (top bar), Sound (band strip), Video (capture bar), Steps ----
  private var uiBars: CollapsibleBars.State = CollapsibleBars.defaultState(CollapsibleBars.isNarrow(dom.window.innerWidth))
  private var uiBarsNarrow: Boolean         = CollapsibleBars.isNarrow(dom.window.innerWidth)
  private val barToggles = scala.collection.mutable.Map.empty[UiBar, html.Button]
  private val cameraBar = el[html.Div]("div", "camera-bar")
  /** The collapsible "Controls" bar beside "Sound": magnets, arm / hand position editing, dancer visibility,
    * Edit / Learn / Next Step / Steps, video wall and video audio.
    */
  private val controlsBar = el[html.Div]("div", "controls-bar")

  private def renderUiBars(panel: html.Element): Unit =
    def open(b: UiBar) = uiBars.getOrElse(b, true)
    panel.classList.toggle("collapsed", !open(UiBar.Menu))
    bandStrip.element.classList.toggle("collapsed", !open(UiBar.Sound))
    captureBar.classList.toggle("collapsed", !open(UiBar.Video))
    transportBar.classList.toggle("collapsed", !open(UiBar.Steps))
    cameraBar.classList.toggle("collapsed", !open(UiBar.Camera))
    controlsBar.classList.toggle("collapsed", !open(UiBar.Controls))
    barToggles.foreach((b, t) => t.setAttribute("aria-expanded", open(b).toString))
    if controlsBar.parentElement != null then placeControlsBar()

  private def setupCollapsibleBars(panel: html.Element): Unit =
    def toggleButton(b: UiBar, text: String): html.Button =
      val t = el[html.Button]("button", "bar-toggle", text)
      t.setAttribute("type", "button")
      t.setAttribute("data-bar", b.toString)
      t.title = s"$text: open / close"
      t.onclick = _ => { uiBars = CollapsibleBars.toggle(uiBars, b, uiBarsNarrow); renderUiBars(panel) }
      barToggles(b) = t
      t
    // Menu: collapsed it shows "Menu" (a click opens it); open, a click on "Salsa Studio" closes it again
    val menuToggle = toggleButton(UiBar.Menu, CollapsibleBars.TopMenuLabel)
    menuToggle.classList.add("menu-toggle")
    panel.insertBefore(menuToggle, panel.firstChild)
    val title = panel.querySelector(".title")
    if title != null then
      title.asInstanceOf[html.Element].classList.add("menu-title")
      title.asInstanceOf[html.Element].setAttribute("title", "Close the menu")
      title.asInstanceOf[html.Element].onclick = _ => { uiBars = CollapsibleBars.closeMenu(uiBars); renderUiBars(panel) }
    // Sound: a "Sound" button at the top of the band strip; the Band instruments are no longer in the Sound menu
    Option(bandStrip.element.querySelector(".instrument-list")).foreach(_.asInstanceOf[html.Element].style.display = "none")
    // Sound: a "Sound" button at the top of the band strip
    bandStrip.element.insertBefore(toggleButton(UiBar.Sound, "Sound"), bandStrip.element.firstChild)
    buildControlsBar(toggleButton(UiBar.Controls, CollapsibleBars.MenuLabel))
    // Video: a "Video" button at the start of the capture bar
    captureBar.insertBefore(toggleButton(UiBar.Video, "Video"), captureBar.firstChild)
    // Camera: its own collapsible bar on the right side with all presets (Standard, Top, Side, Leader, Follower, Video)
    cameraBar.id = "camera-bar"
    cameraBar.setAttribute("role", "group")
    cameraBar.setAttribute("aria-label", "Camera")
    cameraBar.append(toggleButton(UiBar.Camera, "Camera"), cameraGroup)
    document.getElementById("app").appendChild(cameraBar)
    // Steps: a "Steps" button at the start of the bottom bar
    transportBar.insertBefore(toggleButton(UiBar.Steps, "Steps"), transportBar.firstChild)
    dom.window.addEventListener("resize", (_: dom.Event) => {
      val n = CollapsibleBars.isNarrow(dom.window.innerWidth)
      if n != uiBarsNarrow then { uiBarsNarrow = n; uiBars = CollapsibleBars.defaultState(n); renderUiBars(panel) }
    })
    renderUiBars(panel)

  /** Moves the listed controls out of the top bar, the capture bar and the edit hint into the Controls bar, which sits
    * directly left of the Sound strip and folds like it (its "Controls" button stays visible).
    */
  private def buildControlsBar(toggle: html.Button): Unit =
    controlsBar.id = "controls-bar"
    controlsBar.setAttribute("role", "group")
    controlsBar.setAttribute("aria-label", CollapsibleBars.MenuLabel)
    toggle.id = "controls-toggle"
    def section(name: String, items: html.Element*): html.Div =
      val d = el[html.Div]("div", "controls-section")
      d.setAttribute("data-section", name)
      items.foreach(d.appendChild)
      d
    val wallLabel  = Option(videoWallBox.parentElement)
    val audioLabel = Option(videoAudioBox.parentElement)
    // Video audio moves into the compact Sound menu (all audio toggles together)
    audioLabel.foreach { l =>
      l.classList.add("sound-video-audio")
      bandStrip.element.appendChild(l)
      l.style.display = "none"
    }
    if !capture.videoAudio then clipMusic.setMode(MusicMode.BuiltInRhythm)
    buildMusicSourceControls()
    bandStrip.element.appendChild(musicSourceBox)
    syncMusicSourceUi()
    controlsBar.appendChild(toggle)
    val magnetSection = section("magnets", magnetWrap)
    magnetPopover.classList.add("magnet-inline")
    magnetPopover.style.display = ""
    magnetSection.appendChild(magnetPopover)
    controlsBar.appendChild(magnetSection)
    // "Figur verschieben" right below the magnets so it is visible without scrolling the Controls bar
    controlsBar.appendChild(section("move", editAlignBar, footprintMoveBar))
    controlsBar.appendChild(section("arms", editArmsBar))
    controlsBar.appendChild(section("visibility", visibilityGroup))
    controlsBar.appendChild(section("edit", editGroup))
    controlsBar.appendChild(section("video", wallLabel.toVector*))
    Option(modelSel.parentElement).foreach(l => controlsBar.appendChild(section("body", l)))
    document.getElementById("app").appendChild(controlsBar)
    placeControlsBar()
    dom.window.addEventListener("resize", (_: dom.Event) => placeControlsBar())

  /** Puts the Controls bar directly left of the compact Sound strip, top-aligned with it,
    * and lets it use the full height down to just above the video bar.
    * Underneath Sound there is only a short gap above the video bar, because Camera sits above Sound.
    */
  private def placeControlsBar(): Unit =
    val strip = bandStrip.element
    val r = strip.getBoundingClientRect()
    val visible = (0 until strip.children.length).map(i => strip.children(i).asInstanceOf[html.Element])
      .map(_.getBoundingClientRect()).filter(b => b.height > 0 && b.width > 0)
    val soundLeft = if visible.isEmpty then r.left else visible.map(_.left).min
    val soundTop = if visible.isEmpty then r.top else visible.map(_.top).min
    val top = soundTop
    val gap = 8.0
    controlsBar.style.right = s"${math.round(dom.window.innerWidth - soundLeft + gap)}px"
    controlsBar.style.top = s"${math.round(top)}px"
    val capTop = Option(document.querySelector(".transport")).map(_.getBoundingClientRect().top).filter(_ > top + 60).getOrElse(dom.window.innerHeight - 64.0)
    controlsBar.style.maxHeight = s"${math.max(80.0, capTop - top - 10.0)}px"

  /** Play/pause, as the former Play buttons did: from a displayed static pose the dance starts from it (kept as the
    * start pose); after Pause it resumes from the shown beat.
    */
  private def togglePlayback(): Unit =
    staticPosition.foreach(p => if clock.isEmpty then startFromStatic(p))
    ui = UiState.play(ui)
    togglePlay()
    updatePlayToggle()

  /** Shows the playback state on the step-counter toggle: play triangle while paused, two pause bars while playing. */
  private def updatePlayToggle(): Unit =
    val playing = clock.isDefined
    countView.classList.toggle("playing", playing)
    countView.setAttribute("aria-pressed", playing.toString)
    countView.setAttribute("aria-label", StepCounterToggle.label(playing))
    countView.title = StepCounterToggle.label(playing)

  /** Wires the bottom bar. A beat button or the scrubber pauses at that beat's exact pose (Transport).
    */
  private def buildTransport(): Unit =
    transportBar.setAttribute("role", "group")
    transportBar.setAttribute("aria-label", "Playback controls")
    val beatGroup = el[html.Div]("div", "segmented beats")
    beatButtons.zipWithIndex.foreach { (b, i) =>
      val count = i + 1
      b.setAttribute("type", "button")
      b.setAttribute("data-count", count.toString)
      b.title = s"Pause at count $count"
      b.onclick = _ =>
        val base = if capture.active then (currentPlayingBar - barRange.from) * BarButton.CountsPerBar else 0
        goToBeat(Transport().goToCount(count).copy(beat = base + Transport.beatOfCount(count)))
      beatGroup.appendChild(b)
    }
    // Variant B ("Bar Strip with Range Bracket") before the counts 1-8 (engine BarButton)
    def updateBarDragAt(which: String, clientX: Double): Unit =
      if !capture.active then return
      val bars = activeBars
      if bars <= 1 then return
      val rect   = barStrip.getBoundingClientRect()
      val target = BarButton.barAtX(clientX - rect.left, rect.width, bars)
      val cur    = barRange
      val next   = if which == "start" then BarButton.dragStart(cur, target, bars) else BarButton.dragEnd(cur, target, bars)
      if next != cur then applyBarRange(next, None)

    def finishBarDrag(e: dom.PointerEvent): Unit =
      draggingBarHandle.foreach { which =>
        draggingBarHandle = None
        val h = if which == "start" then barHandleStart else barHandleEnd
        h.classList.remove("dragging")
        try h.asInstanceOf[js.Dynamic].releasePointerCapture(e.pointerId) catch case _: Throwable => ()
      }

    def wireBarHandle(h: html.Div, which: String, label: String): Unit =
      h.setAttribute("role", "slider")
      h.setAttribute("tabindex", "0")
      h.setAttribute("data-bar-handle", which)
      h.setAttribute("aria-label", label)
      h.addEventListener("pointerdown", (e: dom.PointerEvent) => {
        if capture.active && activeBars > 1 then
          e.preventDefault()
          e.stopPropagation()
          draggingBarHandle = Some(which)
          h.classList.add("dragging")
          try h.asInstanceOf[js.Dynamic].setPointerCapture(e.pointerId) catch case _: Throwable => ()
          updateBarDragAt(which, e.clientX)
      })
      h.addEventListener("pointermove", (e: dom.PointerEvent) => {
        if draggingBarHandle.contains(which) then
          e.preventDefault()
          updateBarDragAt(which, e.clientX)
      })
      h.addEventListener("pointerup", (e: dom.PointerEvent) => finishBarDrag(e))
      h.addEventListener("pointercancel", (e: dom.PointerEvent) => finishBarDrag(e))
      h.addEventListener("dblclick", (e: dom.MouseEvent) => {
        e.preventDefault()
        e.stopPropagation()
        resetFullBarRange()
      })
      h.addEventListener("keydown", (e: dom.KeyboardEvent) => {
        if capture.active && activeBars > 1 then
          val bars = activeBars
          val cur  = barRange
          val nextOpt: Option[BarButton.Range] = e.key match
            case "ArrowLeft" | "ArrowDown" =>
              Some(if which == "start" then BarButton.stepStart(cur, -1, bars) else BarButton.stepEnd(cur, -1, bars))
            case "ArrowRight" | "ArrowUp" =>
              Some(if which == "start" then BarButton.stepStart(cur, +1, bars) else BarButton.stepEnd(cur, +1, bars))
            case "Home" =>
              Some(if which == "start" then BarButton.dragStart(cur, 1, bars) else BarButton.dragEnd(cur, cur.from, bars))
            case "End" =>
              Some(if which == "start" then BarButton.dragStart(cur, cur.to, bars) else BarButton.dragEnd(cur, bars, bars))
            case _ => None
          nextOpt.foreach { next =>
            e.preventDefault()
            e.stopPropagation()
            if next != cur then applyBarRange(next, None)
          }
      })

    wireBarHandle(barHandleStart, "start", "Range start bar")
    wireBarHandle(barHandleEnd, "end", "Range end bar")
    dom.window.addEventListener("pointermove", (e: dom.PointerEvent) => {
      draggingBarHandle.foreach { which =>
        e.preventDefault()
        updateBarDragAt(which, e.clientX)
      }
    })
    dom.window.addEventListener("pointerup", (e: dom.PointerEvent) => finishBarDrag(e))
    dom.window.addEventListener("pointercancel", (e: dom.PointerEvent) => finishBarDrag(e))
    barStrip.addEventListener("dblclick", (_: dom.MouseEvent) => resetFullBarRange())
    barBracket.append(barHandleStart, barHandleEnd)
    barStrip.appendChild(barBracket)
    barGroup.id = "bar-group"
    barGroup.setAttribute("role", "group")
    barGroup.setAttribute("aria-label", "Phrases")
    barGroup.append(barLabel, barStrip)
    transportBar.appendChild(barGroup)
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
    // arrow keys step through the figure (Transport.stepBeat), paused and silent: Right/Down and Left/Up a whole beat
    // (snapping to full beats), Shift+Right/Left a quarter beat. Not while typing or in a form control (a select or the
    // scrubber keep their own arrow keys), not with Ctrl/Alt/Meta (browser and system shortcuts); OrbitControls does not
    // listen to keys here. preventDefault only for a handled key, so the page never scrolls instead.
    dom.window.addEventListener("keydown", (e: dom.KeyboardEvent) => {
      val target = e.target match
        case el: dom.HTMLElement => el
        case _                   => null
      val inForm = target != null && (target.isContentEditable || Seq("INPUT", "TEXTAREA", "SELECT").contains(target.tagName))
      if !inForm && !e.ctrlKey && !e.altKey && !e.metaKey && !e.defaultPrevented && (e.key == "ArrowUp" || e.key == "ArrowDown") then
        stepFilteredVideo(if e.key == "ArrowDown" then 1 else -1)
        e.preventDefault()
      else if !inForm && !e.ctrlKey && !e.altKey && !e.metaKey && !e.defaultPrevented then
        Transport.stepForKey(e.key, e.shiftKey).foreach { step =>
          val from = if staticPosition.isDefined then -Transport.LeadInBeats else currentBeat
          // step within the whole loop (all selected bars of a capture / every bar of the figure), not only the first
          // 8-count: a count picked on the Leaderboard in bar 2-4 steps on from there instead of wrapping to bar 1
          goToBeat(Transport().stepFrom(from, step, stepLoopCounts))
          e.preventDefault()
        }
    })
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
    // the video tempo button (moved from the video bar) and the video speed button next to it
    videoBpmBtn.classList.add("steps-video-bpm")
    speedButton.setAttribute("type", "button")
    speedButton.id = "steps-speed"
    speedButton.className = "steps-speed"
    speedButton.title = "Video playback speed: click for the next speed (1x, 0.75x, 0.5x)"
    speedButton.onclick = _ => clickSpeed()
    transportBar.append(videoBpmBtn, speedButton)
    applyTempoButtons()

  /** Pauses a running dance at the beat it has reached (the ending, if any, stays pending). */
  private def pauseHere(): Unit =
    ui = UiState.pause(ui)
    if clock.isDefined then togglePlay()

  /** Applies a paused transport position: shows that beat's pose. A pending Stop ending is cancelled (press Stop again),
    * and from a displayed static position the dance starts from it, paused, as Play would start it.
    */
  /** The length (counts) arrow-key steps wrap at: the selected bar range of a capture, else the figure's beats. */
  private def stepLoopCounts: Double =
    if captured.isDefined then ((barRange.to - barRange.from + 1) * BarButton.CountsPerBar).toDouble
    else math.max(Transport.Counts, dancePlayer.timeline.beats).toDouble

  private def goToBeat(t: Transport): Unit =
    endAt = None
    staticPosition.foreach(p => startFromStatic(p))
    ui = UiState.pause(ui)
    if clock.isDefined then togglePlay()
    pausedBeat = t.beat
    player = player.withOrigin(0.0) // a beat button / the scrubber shows the first bar: the travel starts over

  /** Keeps the bottom bar in step with the dance: scrubber position, readout, highlighted count (and the step-counter
    * play/pause toggle).
    */
  private def updateTransport(): Unit =
    updatePlayToggle()
    syncCurrentBar()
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
    if speedButton.parentNode != null then syncVideoTempoButtons()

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
    // The Handhold filter stays usable in every position so "All Handholds" can always be chosen.
    handHoldSel.disabled = false
    // Figur: like Handhaltung, but usable in other positions too while video figures are listed there (refreshStudioBarVideos)
    variantSel.disabled = false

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
    if captured.isDefined || capture.active then stopCapture() else stopMannequins()

  /** Stop with a capture model: pause and return to the first count of the range (there is no closing step). */
  private def stopCapture(): Unit =
    endAt = None
    if clock.isDefined then togglePlay()
    pausedBeat = 0.0

  private def stopMannequins(): Unit =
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
      band.countVoice.restart() // Pause: pending words stop now; the next Play continues with the beat it resumes on
      flushPending()
    case None =>
      if captured.exists(_.isFinishedAt(pausedBeat)) then pausedBeat = 0.0 // a range played once starts over
      val ctx = audio.context // created on this click = user gesture
      ctx.resume()
      val start = ctx.currentTime + 0.08
      clock = Some(BeatClock.start(bpm, start, pausedBeat))
      audio.reset(start)
      barSwitch = barSwitch.started // the bars are counted from this Play's first beat; the count voice just follows the clock

  private def save(): Unit =
    val cam = CameraState(
      Vec3(camera.position.x, camera.position.y, camera.position.z),
      Vec3(controls.target.x, controls.target.y, controls.target.z))
    val state = PlaybackState(bpm, currentBeat, timing, figure.name, Some(cam), selectedPosition, visibility, planes, heels, handHold, travel, figureVariant, capture, cameraPreset)
    dom.window.sessionStorage.setItem(PlaybackState.StorageKey, PlaybackState.encode(state))

  // ---------- capture models (Mannequin | GVHMR | Stand-in | SMPL-X | SMPL-H) ----------
  private lazy val captureStage = CaptureStage(scene)
  /** The DSL figures on the SMPL-X Neutral body (Body: SMPL-X Neutral (DSL)), in the mannequins' colours. */
  /** The DSL figures on the clothed SMPL-X Neutral bodies (Body: SMPL-X Neutral (Clothed)), their own materials. */
  private lazy val smplxClothedStage = SmplxDslStage(scene, None, SmplxDslStage.ClothedAsset)
  /** The SMPL-X stage for SMPL-X Neutral (Clothed). */
  private def smplxDsl: SmplxDslStage = smplxClothedStage
  private def smplxDslActive: Boolean = capture.model.isSmplxDsl
  /** The capture's source video on a wall behind the dancers (capture models, Video wall checked). */
  private lazy val videoWall = VideoWallStage(scene)
  /** Dedicated player for per-clip extracted original video audio and tempo-matched open salsa songs. */
  private lazy val clipMusic = ClipMusicPlayer()
  private lazy val musicSourceBox = el[html.Div]("div", "music-source-box")
  private lazy val musicSourceList = el[html.Div]("div", "music-source-list")
  private lazy val musicNudgeRow  = el[html.Div]("div", "music-nudge-row")
  private lazy val musicNudgeVal  = el[html.Button]("button", "music-nudge-val")
  private lazy val musicAttribDiv = el[html.Div]("div", "music-attrib")

  private def buildMusicSourceControls(): Unit =
    musicSourceBox.innerHTML = ""
    val hdr = el[html.Div]("div", "strip-title")
    hdr.textContent = "Audio source"
    musicSourceBox.appendChild(hdr)
    musicSourceList.id = "sound-music-source"
    musicSourceList.setAttribute("role", "radiogroup")
    musicSourceList.setAttribute("aria-label", "Audio source")
    rebuildMusicSourceOptions()
    musicSourceBox.appendChild(musicSourceList)

    musicNudgeRow.innerHTML = ""
    def nudgeBtn(label: String, tip: String, deltaFn: () => Double): html.Button =
      val b = el[html.Button]("button", "music-nudge-btn")
      b.setAttribute("type", "button")
      b.textContent = label
      b.title = tip
      b.onclick = _ =>
        clipMusic.addNudgeMs(deltaFn())
        syncMusicSourceUi()
      b
    musicNudgeVal.setAttribute("type", "button")
    musicNudgeVal.id = "sound-music-nudge-reset"
    musicNudgeVal.title = "Manual sync offset (click to reset to 0 ms)"
    musicNudgeVal.onclick = _ =>
      clipMusic.resetNudge()
      syncMusicSourceUi()
    musicNudgeRow.append(
      nudgeBtn("-1b", "Shift audio back by 1 beat", () => MusicSync.beatNudgeMs(clipMusic.activeClipBpm, -1.0)),
      nudgeBtn("-50", "Shift audio back by 50 ms", () => -50.0),
      musicNudgeVal,
      nudgeBtn("+50", "Shift audio forward by 50 ms", () => 50.0),
      nudgeBtn("+1b", "Shift audio forward by 1 beat", () => MusicSync.beatNudgeMs(clipMusic.activeClipBpm, 1.0))
    )
    musicSourceBox.appendChild(musicNudgeRow)
    musicAttribDiv.id = "sound-music-attribution"
    musicSourceBox.appendChild(musicAttribDiv)

  private def chooseMusicSource(chosen: MusicMode): Unit =
    clipMusic.setMode(chosen)
    val wantVideo = chosen == MusicMode.OriginalVideo
    if capture.videoAudio != wantVideo then setCapture(capture.withVideoAudio(wantVideo))
    syncMusicSourceUi()

  /** One-click audio source buttons (no dropdown): Original video audio, Built-in rhythm and every open salsa song. */
  private def rebuildMusicSourceOptions(): Unit =
    musicSourceList.innerHTML = ""
    def item(value: String, text: String, tip: String): html.Button =
      val b = el[html.Button]("button", "music-source-item")
      b.setAttribute("type", "button")
      b.setAttribute("role", "radio")
      b.setAttribute("data-music-source", value)
      b.textContent = text
      b.title = tip
      b.onclick = _ => chooseMusicSource(MusicMode.parse(value))
      b
    musicSourceList.appendChild(item(MusicMode.OriginalVideo.code, "Original video audio", "Play the clip's own video audio"))
    musicSourceList.appendChild(item(MusicMode.BuiltInRhythm.code, "Built-in rhythm", "Play the built-in rhythm section"))
    val songs = clipMusic.songList
    if songs.nonEmpty then
      val sub = el[html.Div]("div", "music-source-subtitle")
      sub.textContent = "Open Salsa Songs (CC BY 3.0)"
      musicSourceList.appendChild(sub)
      songs.foreach(sg =>
        musicSourceList.appendChild(
          item(MusicMode.Song(sg.id).code, sg.title + " — " + sg.artist + " (" + sg.bpm.round + " BPM)", "Play " + sg.title)
        )
      )
    syncMusicSourceSelection()

  private def syncMusicSourceSelection(): Unit =
    val items = musicSourceList.querySelectorAll("button.music-source-item")
    for i <- 0 until items.length do
      val b = items(i).asInstanceOf[html.Element]
      val on = b.getAttribute("data-music-source") == clipMusic.mode.code
      b.classList.toggle("on", on)
      b.setAttribute("aria-checked", if on then "true" else "false")

  private def syncMusicSourceUi(): Unit =
    syncMusicSourceSelection()
    val eff = clipMusic.resolveEffectiveMode(youtubeClip.map(_.id), capture.active, capture.take)
    val showNudge = eff != MusicMode.BuiltInRhythm
    musicNudgeRow.style.display = if showNudge then "" else "none"
    val ms = math.round(clipMusic.currentNudgeMs).toInt
    musicNudgeVal.textContent = if ms == 0 then "0ms" else if ms > 0 then "+" + ms + "ms" else ms.toString + "ms"
    clipMusic.selectedSong match
      case Some(s) =>
        musicAttribDiv.style.display = ""
        musicAttribDiv.innerHTML = ""
        val span = document.createElement("span")
        span.textContent = s.title + " by " + s.artist + " · " + s.license + " · "
        val link = document.createElement("a").asInstanceOf[html.Anchor]
        link.href = s.sourceUrl
        link.target = "_blank"
        link.rel = "noopener noreferrer"
        link.textContent = "Source"
        musicAttribDiv.append(span, link)
      case None =>
        musicAttribDiv.style.display = "none"
        musicAttribDiv.textContent = ""

  private def refreshMusicCatalogs(): Unit =
    import scala.concurrent.ExecutionContext.Implicits.global
    val init = js.Dynamic.literal(cache = "no-store").asInstanceOf[dom.RequestInit]
    dom.fetch(SongCatalog.ManifestUrl, init).toFuture.foreach { resp =>
      val ct = Option(resp.headers.get("content-type")).getOrElse("")
      if resp.ok && ct.contains("json") then
        resp.text().toFuture.foreach { body =>
          val parsed = SongCatalog.decode(body)
          if parsed.nonEmpty then
            clipMusic.setSongs(parsed)
            rebuildMusicSourceOptions()
            syncMusicSourceUi()
        }
    }
    dom.fetch(ClipAudioManifest.ManifestUrl, init).toFuture.foreach { resp =>
      val ct = Option(resp.headers.get("content-type")).getOrElse("")
      if resp.ok && ct.contains("json") then
        resp.text().toFuture.foreach { body =>
          val parsed = ClipAudioManifest.decode(body)
          if parsed.nonEmpty then
            clipMusic.setClipAudio(parsed)
            syncMusicSourceUi()
        }
    }
  /** A YouTube training clip (Yant y Polina (Poly Na), jose lunares 2) as the background, looped on its [startSec, endSec]. */
  private lazy val youtubeBackground = YoutubeBackgroundStage(document.getElementById("app").asInstanceOf[html.Element])
  /** The YouTube training clip chosen in the Figure menu (None = a Library of Dance take or a DSL figure). */
  private var youtubeClip: Option[YoutubeTrainingClip] = None
  private var youtubeLastBeat  = Double.NaN
  private var youtubeWasPlaying = false
  /** Fetches /mocap/training/index.json (no-store) so newly completed GVHMR training GLBs become playable immediately.
    * Falls back to Vite's /@fs/ URL if the dev server started before web/public/mocap/training existed. */
  private def refreshTrainingMocapIndex(): Unit =
    import scala.concurrent.ExecutionContext.Implicits.global
    val init = js.Dynamic.literal(cache = "no-store").asInstanceOf[dom.RequestInit]
    val fsPrefix = "/@fs/Users/markoboger/workspace/salsa-studio/web/public/"
    def applyBody(body: String, assetPrefix: String): Unit =
      val raw = TrainingMocapIndex.decode(body)
      val next =
        if assetPrefix.isEmpty then raw
        else raw.view.mapValues(e => if e.asset.startsWith("/") then e else e.copy(asset = assetPrefix + e.asset)).toMap
      if next != trainingMocapIndex then
        trainingMocapIndex = next
        if youtubeClip.isDefined then
          captured = capturedOf(capture)
          applyVisibility()
    val headInit = js.Dynamic.literal(method = "HEAD", cache = "no-store").asInstanceOf[dom.RequestInit]
    def applyWithProbe(body: String, fallbackPrefix: String): Unit =
      val raw = TrainingMocapIndex.decode(body)
      raw.values.headOption match
        case Some(first) if fallbackPrefix.isEmpty && !first.asset.startsWith("/") =>
          dom.fetch(first.asset, headInit).toFuture.foreach { hr =>
            val hct = Option(hr.headers.get("content-type")).getOrElse("")
            applyBody(body, if hr.ok && !hct.contains("text/html") then "" else fsPrefix)
          }
        case _ => applyBody(body, fallbackPrefix)
    dom.fetch(TrainingMocapIndex.IndexUrl, init).toFuture.foreach { resp =>
      val ct = Option(resp.headers.get("content-type")).getOrElse("")
      if resp.ok && ct.contains("json") then
        resp.text().toFuture.foreach(applyWithProbe(_, ""))
      else
        dom.fetch(fsPrefix + TrainingMocapIndex.IndexUrl, init).toFuture.foreach { r2 =>
          if r2.ok then r2.text().toFuture.foreach(applyWithProbe(_, fsPrefix))
        }
    }

  /** Fetches /mocap/training_prompthmr/index.json (no-store) so newly converted PromptHMR training GLBs become playable
    * after a reload or when a YouTube training clip is selected, with Body = PromptHMR (Clothed, Capture). */
  private def refreshPromptHmrTrainingIndex(): Unit =
    import scala.concurrent.ExecutionContext.Implicits.global
    val init = js.Dynamic.literal(cache = "no-store").asInstanceOf[dom.RequestInit]
    dom.fetch(PromptHmrTrainingIndex.IndexUrl, init).toFuture.foreach { resp =>
      val ct = Option(resp.headers.get("content-type")).getOrElse("")
      if resp.ok && ct.contains("json") then
        resp.text().toFuture.foreach { body =>
          val next = PromptHmrTrainingIndex.decode(body)
          if next != promptHmrTrainingIndex then
            promptHmrTrainingIndex = next
            // finished Dance Dojo / Library of Dance clips of this index join the Figure and Author menus
            if ExtraTrainingClips.registerFromIndex(next) then refreshExtraClipMenus()
            refreshTagUi()
            // a selected extra clip takes its track start/end from the freshly loaded index
            youtubeClip.foreach { c =>
              YoutubeTrainingClips.catalog.find(_.id == c.id).filter(_ != c).foreach { fresh =>
                youtubeClip = Some(fresh)
                youtubeBackground.show(Some(fresh))
              }
            }
            if youtubeClip.isDefined then
              captured = capturedOf(capture)
              applyVisibility()
        }
    }

  /** Fetches /mocap/clip_takt.json (no-store) and puts the selected YouTube clip on its calibrated Takt. */
  private def refreshClipTakts(): Unit =
    import scala.concurrent.ExecutionContext.Implicits.global
    val init = js.Dynamic.literal(cache = "no-store").asInstanceOf[dom.RequestInit]
    dom.fetch(ClipTakt.ManifestUrl, init).toFuture.foreach { resp =>
      val ct = Option(resp.headers.get("content-type")).getOrElse("")
      if resp.ok && ct.contains("json") then
        resp.text().toFuture.foreach { body =>
          val next = ClipTakt.decode(body)
          if next.nonEmpty && next != clipTakts then
            clipTakts = next
            if youtubeClip.isDefined then
              captured = capturedOf(capture)
              applyVisibility()
        }
    }

  /** Switches to a YouTube training clip: its video becomes the background and starts at startSec, and its GVHMR 3D mocap loads if available. */
  private def selectYoutubeClip(c: YoutubeTrainingClip): Unit =
    val changed = !youtubeClip.exists(_.id == c.id)
    youtubeClip = Some(c)
    if changed then
      clock match
        case Some(_) =>
          val now = audio.now
          clock = Some(BeatClock.start(bpm, now, 0.0))
          audio.reset(now)
          band.countVoice.restart()
        case None =>
          pausedBeat = 0.0
      youtubeLastClipTime = Double.NaN
    youtubeBackground.show(Some(c))
    youtubeBackground.restart()
    youtubeLastBeat = Double.NaN
    figureMenu.value = c.id
    captured = capturedOf(capture)
    applyVisibility()
    if captured.isEmpty && (capture.model.isCapture || showsExtraClip(c, capture)) then
      val src = if PromptHmrTrainingIndex.showsPromptHmr(c.id, capture.model, trainingMocapIndex) then "PromptHMR" else "GVHMR"
      captureInfo.textContent = s"$src · ${c.menuLabel} · mocap pending"
    refreshTrainingMocapIndex()
    refreshPromptHmrTrainingIndex()
    refreshMusicCatalogs()
    refreshClipTakts()

  private def clearYoutubeClip(): Unit =
    if youtubeClip.isDefined then
      youtubeClip = None
      youtubeBackground.show(None)
      captured = capturedOf(capture)
      applyVisibility()

  /** Every frame: the YouTube clip on the Video Wall follows Play/Pause and jumps back to startSec when the figure
    * repeats (the beat jumps back at the loop seam) or playback starts again from the beginning. */
  private var youtubeLastClipTime = Double.NaN
  private def updateYoutubeBackground(): Unit =
    youtubeClip.foreach { c =>
      val playing = clock.isDefined
      val beat    = currentBeat
      youtubeBackground.setPlaying(playing)
      captured match
        case Some(cf) =>
          // follow the 3D mocap clock: target = clip start + mocap clip time; the loop seam is where the clip time jumps back
          val t    = cf.clipTimeAt(beat)
          val seam = playing && youtubeWasPlaying && !youtubeLastClipTime.isNaN && t < youtubeLastClipTime - 1e-6
          val target = YoutubeClockSync.targetTime(c, t, cf.clip.durationSeconds)
          youtubeBackground.syncTo(target, playing, YoutubeClockSync.speedFactor(bpm, cf.binding.sourceBpm), seam)
          youtubeLastClipTime = t
        case None =>
          if playing && ((youtubeWasPlaying && YoutubeClipLoop.figureRepeated(youtubeLastBeat, beat)) ||
              (!youtubeWasPlaying && beat <= 1e-6)) then youtubeBackground.restart()
      youtubeLastBeat = beat
      youtubeWasPlaying = playing
    }

  private var youtubeBackdrop = false
  /** While a YouTube clip is shown, the scene background and clear become transparent so the clip, laid behind the
    * canvas on the Video Wall screen, shows through where the wall is; everything else in the room stays opaque.
    */
  private def updateYoutubeBackdrop(): Unit =
    val on = youtubeClip.isDefined
    if on != youtubeBackdrop then
      youtubeBackdrop = on
      if on then
        scene.asInstanceOf[js.Dynamic].background = null
        renderer.asInstanceOf[js.Dynamic].setClearColor(0x1d2230, 0.0)
      else
        scene.background = Color(0x1d2230)
        renderer.asInstanceOf[js.Dynamic].setClearColor(0x1d2230, 1.0)

  /** After rendering: lays the YouTube iframe over the Video Wall screen (projected wall corners, CSS matrix3d). */
  private def placeYoutubeOnWall(): Unit =
    if youtubeClip.isDefined then
      youtubeBackground.placeOnWall(videoWall.wallLayout, camera.asInstanceOf[js.Dynamic], capture.mirrored)

  /** Persistent user edits for the Leaderboard (Leader) and Followerboard (Follower) whiteboards. */
  private var leaderboardEdits: LeaderboardEdits =
    try Option(dom.window.localStorage.getItem(LeaderboardEdits.StorageKey)).fold(LeaderboardEdits.Empty)(LeaderboardEdits.decode)
    catch case _: Throwable => LeaderboardEdits.Empty
  private var followerboardEdits: LeaderboardEdits =
    try Option(dom.window.localStorage.getItem(LeaderboardEdits.FollowerStorageKey)).fold(LeaderboardEdits.Empty)(LeaderboardEdits.decode)
    catch case _: Throwable => LeaderboardEdits.Empty
  private def combinedBoardExceptions(figure: String, base: FootstepReview.Exceptions): FootstepReview.Exceptions =
    followerboardEdits.exceptionPredicate(
      figure,
      leaderboardEdits.exceptionPredicate(figure, base, Dancer.Leader),
      Dancer.Follower
    )
  /** Leader and Follower marks/reviews of the captured figure, per ABSOLUTE beat of the clip (bar 1 count 1 = 0),
    * gathered while the bars are danced so both boards number every bar of a multi-bar capture correctly.
    */
  private var capturedBoardFigure: String = ""
  private var capturedBoardBars: Int = 0
  private var capturedBoardMirrored: Boolean = false
  private var capturedBoardAlignment: CaptureAlignment = CaptureAlignment.Zero
  private var capturedLeaderMarks: Map[Int, Footprint] = Map.empty
  private var capturedLeaderReviews: Map[Int, FootstepReview] = Map.empty
  private var capturedFollowerMarks: Map[Int, Footprint] = Map.empty
  private var capturedFollowerReviews: Map[Int, FootstepReview] = Map.empty
  private var capturedSoles: Map[(Dancer, Foot, Int), SoleMark] = Map.empty
  private def captureBeatOffset: Int = (barRange.from - 1) * BarButton.CountsPerBar
  private def rememberCapturedSteps(figure: String, prints: Vector[Footprint], reviews: Vector[FootstepReview]): Unit =
    if figure != capturedBoardFigure then
      capturedBoardFigure = figure
      capturedLeaderMarks = Map.empty; capturedLeaderReviews = Map.empty
      capturedFollowerMarks = Map.empty; capturedFollowerReviews = Map.empty
    val r = barRange
    def abs(k: Int) = LeaderboardNav.absoluteBeat(k, r.from, r.to)
    val leaderPrints   = prints.filter(p => p.dancer == Dancer.Leader && !p.stance).map(p => p.copy(beats = p.beats.map(abs)))
    val followerPrints = prints.filter(p => p.dancer == Dancer.Follower && !p.stance).map(p => p.copy(beats = p.beats.map(abs)))
    leaderPrints.flatMap(_.beats).headOption.map(_ / BarButton.CountsPerBar).foreach { b =>
      capturedLeaderMarks = capturedLeaderMarks.filter((k, _) => k / BarButton.CountsPerBar != b)
      capturedLeaderReviews = capturedLeaderReviews.filter((k, _) => k / BarButton.CountsPerBar != b)
    }
    followerPrints.flatMap(_.beats).headOption.map(_ / BarButton.CountsPerBar).foreach { b =>
      capturedFollowerMarks = capturedFollowerMarks.filter((k, _) => k / BarButton.CountsPerBar != b)
      capturedFollowerReviews = capturedFollowerReviews.filter((k, _) => k / BarButton.CountsPerBar != b)
    }
    for p <- leaderPrints; k <- p.beats do capturedLeaderMarks += k -> p.copy(beats = Vector(k))
    for rv <- reviews if rv.dancer == Dancer.Leader do capturedLeaderReviews += abs(rv.beat) -> rv.copy(beat = abs(rv.beat))
    for p <- followerPrints; k <- p.beats do capturedFollowerMarks += k -> p.copy(beats = Vector(k))
    for rv <- reviews if rv.dancer == Dancer.Follower do capturedFollowerReviews += abs(rv.beat) -> rv.copy(beat = abs(rv.beat))

  /** Analyzes ALL bars of the loaded capture immediately so both boards show complete Direction, Turn, and Pivot
    * across all bars without waiting for playback to reach later bars.
    */
  private def ensureCapturedBoardAnalyzed(c: CapturedFigure, figure: String): Unit =
    val bars = math.max(1, activeBars)
    val mirrored = c.controls.mirrored
    val align    = currentCaptureAlignment
    if capturedBoardFigure == figure && capturedBoardBars == bars && capturedBoardMirrored == mirrored && capturedBoardAlignment == align && capturedSoles.nonEmpty then return
    val totalCounts = bars * BarButton.CountsPerBar
    val firstAt = c.binding.firstCountAt
    val spc     = c.binding.secondsPerCount
    val soleMap = Map.newBuilder[(Dancer, Foot, Int), SoleMark]
    for k <- 0 until totalCounts do
      captureStage.stanceSoleMarks(firstAt + k * spc, spc).foreach { m =>
        for ((d, f), sm) <- m do soleMap += (d, f, k) -> sm
      }
    val allSoles = soleMap.result()
    if allSoles.isEmpty then return
    val exc = combinedBoardExceptions(figure, FootstepReview.exceptionsOf(dancePlayer.timeline))
    val lMarks = Map.newBuilder[Int, Footprint]
    val lRevs  = Map.newBuilder[Int, FootstepReview]
    val fMarks = Map.newBuilder[Int, Footprint]
    val fRevs  = Map.newBuilder[Int, FootstepReview]
    val stepRule = captureCountStep(figure)
    val stepSole: (Dancer, Foot, Int, SoleMark) => SoleMark = (d, f, k, prev) =>
      captureStage.steppingStanceSoleMark(d, f, firstAt + k * spc, spc, firstAt + (k - 1) * spc)
        .getOrElse(allSoles.getOrElse((d, f, k), prev))
    for bar <- 1 to bars do
      val barBeat = ((bar - 1) * BarButton.CountsPerBar).toDouble
      val prints  = MotionFootprints.captured(figure, barBeat,
        (d, f, k) => allSoles.getOrElse((d, f, k), SoleMark(Vec2(0, 0), 0)),
        countStep = stepRule,
        steppingSoleAt = Some(stepSole))
      val chk = FootstepReview.checkCaptured(prints, exc)
      for p <- prints if p.dancer == Dancer.Leader; k <- p.beats if stepRule(Dancer.Leader, k) != CapturedCountStep.Pause do
        lMarks += k -> p.copy(beats = Vector(k), stance = false)
      for rv <- chk.review if rv.dancer == Dancer.Leader do lRevs += rv.beat -> rv
      for p <- prints if p.dancer == Dancer.Follower; k <- p.beats if stepRule(Dancer.Follower, k) != CapturedCountStep.Pause do
        fMarks += k -> p.copy(beats = Vector(k), stance = false)
      for rv <- chk.review if rv.dancer == Dancer.Follower do fRevs += rv.beat -> rv
    capturedBoardFigure = figure
    capturedBoardBars = bars
    capturedBoardMirrored = mirrored
    capturedBoardAlignment = align
    capturedSoles = allSoles
    capturedLeaderMarks = lMarks.result()
    capturedLeaderReviews = lRevs.result()
    capturedFollowerMarks = fMarks.result()
    capturedFollowerReviews = fRevs.result()

  /** Count button on the Leaderboard: an absolute beat of the figure / clip. */
  private def seekLeaderboardBeat(absBeat: Int): Unit =
    if capture.active && activeBars > 1 then
      val bar = absBeat / BarButton.CountsPerBar + 1
      if !barRange.contains(bar) then tapBar(bar)
      seekToRelativeBeat((absBeat - captureBeatOffset).toDouble)
    else seekToRelativeBeat(absBeat.toDouble)

  /** Previous / next bar on the Leaderboard: captures go through the bar strip (range and playhead stay in sync). */
  private def stepLeaderboardBar(delta: Int): Unit =
    if capture.active then
      val bars = activeBars
      val cur  = currentPlayingBar
      val next = LeaderboardNav.step(cur, delta, bars)
      if next != cur then tapBar(next)
    else
      val beats = math.max(1, dancePlayer.timeline.beats)
      val bars  = math.max(1, (beats + BarButton.CountsPerBar - 1) / BarButton.CountsPerBar)
      val cur   = Math.floorMod(math.max(0, math.floor(currentBeat).toInt), beats) / BarButton.CountsPerBar + 1
      val next  = LeaderboardNav.step(cur, delta, bars)
      if next != cur then seekToRelativeBeat(((next - 1) * BarButton.CountsPerBar).toDouble)
  /** ML step predictions of a board figure; none for YouTube training clips (the ML bundle only knows the Library of
    * Dance figures), so their steps come from the live foot-trace analysis alone.
    */
  private def boardMlPredictions(figure: String, dancer: Dancer): Map[(Int, Int), StepPrediction] =
    if YoutubeClipBoard.isYoutubeBoardKey(figure) then Map.empty else mlBundle.forFigure(figure, dancer)

  private def captureCountStep(figure: String): (Dancer, Int) => CapturedCountStep =
    MotionFootprints.countStepResolver(
      figure,
      leaderboardEdits,
      followerboardEdits,
      if YoutubeClipBoard.isYoutubeBoardKey(figure) then StepClassifierBundle.Empty else mlBundle
    )
  private def saveLeaderboardEdits(next: LeaderboardEdits): Unit =
    leaderboardEdits = next
    capturedBoardFigure = ""
    try dom.window.localStorage.setItem(LeaderboardEdits.StorageKey, LeaderboardEdits.encode(next))
    catch case _: Throwable => ()
  private def saveFollowerboardEdits(next: LeaderboardEdits): Unit =
    followerboardEdits = next
    capturedBoardFigure = ""
    try dom.window.localStorage.setItem(LeaderboardEdits.FollowerStorageKey, LeaderboardEdits.encode(next))
    catch case _: Throwable => ()
  /** The 3D "Leaderboard" (+45 deg left wing) whiteboard wall + interactive editable table overlay. */
  private lazy val leaderboard: LeaderboardStage = LeaderboardStage(
    scene = scene,
    container = document.getElementById("app").asInstanceOf[dom.HTMLElement],
    onEdit = (fig, key, fn) => {
      val cur = leaderboardEdits.get(fig, key).getOrElse(LeaderboardRowEdit.Empty)
      saveLeaderboardEdits(leaderboardEdits.set(fig, key, fn(cur)))
      refreshMlButtons()
      syncEditPivotUi()
    },
    onReset = fig => {
      saveLeaderboardEdits(leaderboardEdits.resetFigure(fig))
      leaderboard.forceRebuild()
    },
    onSeekBeat = b => seekLeaderboardBeat(b),
    onBarStep = d => leaderboard.stepViewport(d),
    onClose = () => leaderboard.setEditorOpen(false),
    dancer = Dancer.Leader,
    onMoveEdit = (fig, bar, m) => saveLeaderboardEdits(leaderboardEdits.setMove(fig, bar, m)),
    onTrainMl = () => triggerActiveLearningRetrain()
  )
  /** The 3D "Followerboard" (-45 deg right wing) whiteboard wall + interactive editable table overlay. */
  private lazy val followerboard: LeaderboardStage = LeaderboardStage(
    scene = scene,
    container = document.getElementById("app").asInstanceOf[dom.HTMLElement],
    onEdit = (fig, key, fn) => {
      val cur = followerboardEdits.get(fig, key).getOrElse(LeaderboardRowEdit.Empty)
      saveFollowerboardEdits(followerboardEdits.set(fig, key, fn(cur)))
      refreshMlButtons()
      syncEditPivotUi()
    },
    onReset = fig => {
      saveFollowerboardEdits(followerboardEdits.resetFigure(fig))
      followerboard.forceRebuild()
    },
    onSeekBeat = b => seekLeaderboardBeat(b),
    onBarStep = d => followerboard.stepViewport(d),
    onClose = () => followerboard.setEditorOpen(false),
    dancer = Dancer.Follower,
    onMoveEdit = (fig, bar, m) => saveFollowerboardEdits(followerboardEdits.setMove(fig, bar, m)),
    onTrainMl = () => triggerActiveLearningRetrain()
  )
  private var mlBundle: StepClassifierBundle = StepClassifierBundle.Empty
  private var mlBusy: Boolean = false
  private var lastLeaderTable: Option[LeaderboardTable] = None
  private var lastFollowerTable: Option[LeaderboardTable] = None

  private def refreshMlButtons(): Unit =
    val corrCount = ActiveLearning.collectUnified(leaderboardEdits, followerboardEdits, footprintEdits, lastLeaderTable, lastFollowerTable).size
    val (label, topLabel, tip) =
      if mlBusy then ("Learning...", "Learning...", "Retraining 8-count ML sequence classifier with footprint, pivot & board edits")
      else
        val accPart = mlBundle.metrics.map(mt => "ML " + mt.accuracyPercent + "%").getOrElse("ML")
        val lbl     = if corrCount > 0 then accPart + " · Learn (" + corrCount + ")" else accPart + " · Learn"
        val topLbl  = if corrCount > 0 then "Learn (" + corrCount + ")" else "Learn"
        val tipText = mlBundle.metrics.map { mt =>
          "8-count sequence model: Step/Neutral " + math.round(mt.sequenceStepNeutralAcc * 1000) / 10.0 + "% (was " + math.round(mt.heuristicStepNeutralAcc * 1000) / 10.0 + "%), Category " + math.round(mt.sequenceCategoryAcc * 1000) / 10.0 + "%, Foot " + math.round(mt.sequenceFootAcc * 1000) / 10.0 + "%, Dir " + math.round(mt.sequenceDirectionAcc * 1000) / 10.0 + "%, Pivot " + math.round(mt.sequencePivotAcc * 1000) / 10.0 + "%. Click Learn to train with " + corrCount + " footprint/pivot/board edit(s)."
        }.getOrElse("Learn from " + corrCount + " footprint, pivot & board edit(s)")
        (lbl, topLbl, tipText)
    leaderboard.setMlStatus(label, tip, mlBusy)
    followerboard.setMlStatus(label, tip, mlBusy)
    if saveButton.textContent != topLabel then saveButton.textContent = topLabel
    saveButton.className = if corrCount > 0 then "edit-save edit-learn dirty" else "edit-save edit-learn"
    saveButton.disabled = mlBusy
    saveButton.title = tip

  private def loadMlPredictions(): Unit =
    val url = "mocap/step_classifier_predictions.json?t=" + js.Date.now().toLong
    dom.fetch(url).`then`[Unit] { resp =>
      if resp.ok then
        resp.text().`then`[Unit] { txt =>
          val parsed = StepClassifierBundle.parseJson(txt)
          if !parsed.isEmpty then
            mlBundle = parsed
            capturedBoardFigure = ""
            refreshMlButtons()
            leaderboard.forceRebuild()
            followerboard.forceRebuild()
        }
    }

  private def downloadCorrectionsFallback(json: String): Unit =
    val blob = new dom.Blob(js.Array(json), new dom.BlobPropertyBag { `type` = "application/json" })
    val url  = dom.URL.createObjectURL(blob)
    val a    = document.createElement("a").asInstanceOf[html.Anchor]
    a.href = url
    a.setAttribute("download", "active_learning_labels.json")
    document.body.appendChild(a)
    a.click()
    document.body.removeChild(a)
    dom.URL.revokeObjectURL(url)

  private def triggerActiveLearningRetrain(): Unit =
    if mlBusy then return
    val corrections = ActiveLearning.collectUnified(leaderboardEdits, followerboardEdits, footprintEdits, lastLeaderTable, lastFollowerTable)
    val payload = ActiveLearning.toJson(corrections)
    mlBusy = true
    refreshMlButtons()
    val init = js.Dynamic.literal(
      method = "POST",
      headers = js.Dynamic.literal("Content-Type" -> "application/json"),
      body = payload
    ).asInstanceOf[dom.RequestInit]
    dom.fetch("/api/ml/retrain", init).`then`[Unit](
      { resp =>
        if resp.ok then
          resp.text().`then`[Unit] { txt =>
            val parsed = StepClassifierBundle.parseJson(txt)
            if !parsed.isEmpty then { mlBundle = parsed; capturedBoardFigure = "" }
            capturedBoardFigure = ""
            mlBusy = false
            refreshMlButtons()
            leaderboard.forceRebuild()
            followerboard.forceRebuild()
          }
        else
          mlBusy = false
          refreshMlButtons()
          downloadCorrectionsFallback(payload)
      },
      { (_: Any) =>
        mlBusy = false
        refreshMlButtons()
        downloadCorrectionsFallback(payload)
      }
    )
  private def updateLeaderboard(beat: Double): Unit =
    val vw = videoWall.wallLayout
    val desiredLeader   = LeaderboardLayout.leftWingOf(vw)
    val desiredFollower = LeaderboardLayout.rightWingOf(vw)
    if leaderboard.layout != desiredLeader then leaderboard.place(desiredLeader)
    if followerboard.layout != desiredFollower then followerboard.place(desiredFollower)
    val (leaderTable, followerTable) = captured match
      case Some(c) =>
        if captureStage.ready then ensureCapturedBoardAnalyzed(c, activeFigureName)
        val totalCounts = math.max(1, activeBars) * BarButton.CountsPerBar
        val baseExc = FootstepReview.exceptionsOf(dancePlayer.timeline)
        val aBeat = Some(LeaderboardNav.absoluteBeat(math.max(0, math.floor(beat).toInt), barRange.from, barRange.to))
        (
          LeaderboardTable.fromCaptured(
            figureName = activeFigureName,
            totalCounts = totalCounts,
            prints = capturedLeaderMarks.values.toVector,
            reviews = capturedLeaderReviews.values.toVector,
            dslExceptions = baseExc,
            edits = leaderboardEdits,
            activeBeat = aBeat,
            dancer = Dancer.Leader,
            soleAt = (f, k) => capturedSoles.get((Dancer.Leader, f, k)),
            mlPredictions = boardMlPredictions(activeFigureName, Dancer.Leader)
          ),
          LeaderboardTable.fromCaptured(
            figureName = activeFigureName,
            totalCounts = totalCounts,
            prints = capturedFollowerMarks.values.toVector,
            reviews = capturedFollowerReviews.values.toVector,
            dslExceptions = baseExc,
            edits = followerboardEdits,
            activeBeat = aBeat,
            dancer = Dancer.Follower,
            soleAt = (f, k) => capturedSoles.get((Dancer.Follower, f, k)),
            mlPredictions = boardMlPredictions(activeFigureName, Dancer.Follower)
          )
        )
      case None =>
        val aBeat = if staticPosition.isDefined then None else Some(math.max(0, math.floor(beat).toInt))
        // The video-driven BasicStep (SMPL-X Neutral Clothed) is built from the DSL timeline, whose Closed position has no
        // hand-to-hand hold and no hand planes: take Handhold and Level from the video hand analysis of that figure.
        val tlName = dancePlayer.timeline.figureName
        (
          LeaderboardTable.withAnalyzedHands(
            LeaderboardTable.fromTimeline(dancePlayer.timeline, leaderboardEdits, aBeat, Dancer.Leader),
            mlBundle.forFigure(tlName, Dancer.Leader)),
          LeaderboardTable.withAnalyzedHands(
            LeaderboardTable.fromTimeline(dancePlayer.timeline, followerboardEdits, aBeat, Dancer.Follower),
            mlBundle.forFigure(tlName, Dancer.Follower))
        )
    val shownLeaderTable   = clipTurnCatalog.applyTo(barHoldLabels.applyTo(ClipHoldAnnotation.applyTo(YoutubeClipBoard.withKnownStartState(leaderTable))))
    val shownFollowerTable = clipTurnCatalog.applyTo(barHoldLabels.applyTo(ClipHoldAnnotation.applyTo(YoutubeClipBoard.withKnownStartState(followerTable))))
    lastLeaderTable = Some(shownLeaderTable)
    lastFollowerTable = Some(shownFollowerTable)
    leaderboard.update(shownLeaderTable)
    followerboard.update(shownFollowerTable)
    refreshMlButtons()
    val pivotProgress = if beat < 0 then 0.0 else math.max(0.0, math.min(1.0, beat - math.floor(beat)))
    val stationarySole: (Dancer, Foot, Int) => Option[SoleMark] = (d, f, k) =>
      capturedSoles.get((d, f, k)).orElse(motionSoles(k.toDouble).flatMap(_.get((d, f))))
    val arcs =
      if videoView || boardView || staticPosition.isDefined then Vector.empty
      else PivotArc.activeArcs(Seq(leaderTable, followerTable), footprintView.baseCurrent, stationarySole, pivotProgress)
    footprintView.setPivotArcs(arcs)
  private val videoWallBox = el[html.Input]("input", "capture-video-wall")
  /** The video's own music (the take's audio) with the wall: on = audible, off = muted. */
  private val videoAudioBox = el[html.Input]("input", "capture-video-audio")
  /** Video audio as a Sound toggle button (styled like Music / Metronome: red when off). */
  private lazy val videoAudioBtn = el[html.Button]("button", "instrument mute sound-video-audio-btn")
  private def syncVideoAudioBtn(): Unit =
    videoAudioBtn.className = if capture.videoAudio then "instrument mute sound-video-audio-btn on" else "instrument mute sound-video-audio-btn muted"
    videoAudioBtn.setAttribute("aria-pressed", capture.videoAudio.toString)
  /** The DSL figures, next to Body: picking one shows it (a capture model switches to SMPL-X Neutral (Clothed)). */
  private val authorMenu   = el[html.Select]("select", "capture-author")
  /** Rebuilds the Video menu's Figure dropdown and adds Author options of newly registered extra clips (set in
    * buildCaptureBar; called when the PromptHMR index registers finished Dance Dojo / Library of Dance clips). */
  private var refreshExtraClipMenus: () => Unit = () => ()
  private val figureMenu = el[html.Select]("select", "capture-figure")
  private val gvhmrBinding = CapturedFigures.basicStepGvhmrCapture.binding
  private val captureBar   = el[html.Div]("div", "capture-bar")
  private val modelSel     = el[html.Select]("select", "capture-model")
  private val rangeSel     = el[html.Select]("select", "capture-range")
  private val fromIn       = el[html.Input]("input", "capture-from")
  private val toIn         = el[html.Input]("input", "capture-to")
  private val onceBox      = el[html.Input]("input", "capture-once")
  private val mirrorBox    = el[html.Input]("input", "capture-mirror")
  private val phaseIn      = el[html.Input]("input", "capture-phase")
  private val entryBpmBtn  = el[html.Button]("button", "capture-bpm-entry", s"${CaptureSettings.EntryBpm.toInt} BPM")
  private val speedButton  = el[html.Button]("button", "steps-speed", "1x")
  private val videoBpmBtn  = el[html.Button]("button", "capture-bpm-video",
    f"Video ${CapturedFigures.basicStepGvhmrCapture.binding.sourceBpm}%.0f")
  private val captureInfo  = el[html.Span]("span", "capture-info")
  private val captureOnly  = scala.collection.mutable.ArrayBuffer.empty[html.Element]
  private var shownRangeBars: Int = 0

  private def activeBaseCapture: CapturedFigure =
    capture.model.source.map(src => CapturedFigures.forTake(src, capture.take.id)).getOrElse(CapturedFigures.basicStepGvhmrCapture)

  private def activeClipBars: Int =
    // a YouTube training clip has as many bars as its own mocap clip, not as the Library of Dance take / DSL figure
    Option(youtubeClip).flatten.flatMap(_ => captured).map(c => math.max(1, c.binding.barsInClip))
      .getOrElse(math.max(1, activeBaseCapture.binding.barsInClip))

  private def syncBarAndRangeOptions(bars: Int): Unit =
    val total = CaptureSettings.totalCounts(bars)
    if bars != shownRangeBars then
      shownRangeBars = bars
      fromIn.min = "1"; fromIn.max = total.toString
      toIn.min = "1"; toIn.max = total.toString
      rangeSel.innerHTML = ""
      (CaptureSettings.rangePresets(bars).map(_._1) :+ "custom").foreach { r =>
        val o = el[html.Option]("option", text = if r == "custom" then "from-to" else r.replace("-", "\u2013")); o.value = r
        rangeSel.appendChild(o)
      }

  private def labelled(caption: String, e: html.Element): html.Element =
    val l = el[html.Label]("label", "capture-field")
    l.append(el[html.Span]("span", "caption", caption), e)
    l

  private def buildCaptureBar(): Unit =
    captureBar.setAttribute("role", "group")
    captureBar.setAttribute("aria-label", "Body model and capture controls")
    captureBar.id = "capture-bar"
    BodyModel.values.foreach { m =>
      val o = el[html.Option]("option", text = m.label); o.value = m.id; modelSel.appendChild(o)
    }
    modelSel.id = "capture-model"
    rangeSel.id = "capture-range"
    for (i, id) <- List(fromIn -> "capture-from", toIn -> "capture-to") do
      i.id = id; i.setAttribute("type", "number"); i.min = "1"; i.max = "8"; i.step = "1"
    syncBarAndRangeOptions(activeClipBars)
    onceBox.id = "capture-once"; onceBox.setAttribute("type", "checkbox")
    mirrorBox.id = "capture-mirror"; mirrorBox.setAttribute("type", "checkbox")
    videoWallBox.id = "capture-video-wall"; videoWallBox.setAttribute("type", "checkbox")
    videoWallBox.title = "The source video on a wall behind the dancers (capture models: on the capture clock; DSL figures: on its count schedule)"
    videoWallBox.onchange = _ => setCapture(capture.withVideoWall(videoWallBox.checked))
    videoAudioBox.id = "capture-video-audio"; videoAudioBox.setAttribute("type", "checkbox")
    videoAudioBox.title = "The music of the source video, in time with the wall (unchecked: muted)"
    videoAudioBox.onchange = _ => setCapture(capture.withVideoAudio(videoAudioBox.checked))
    authorMenu.id = "capture-author"
    authorMenu.title = "Categorize videos by author / dance couple / publisher"
    val allAuthorsOpt = el[html.Option]("option", text = "All authors"); allAuthorsOpt.value = ""
    authorMenu.appendChild(allAuthorsOpt)
    CaptureTake.TrainingAuthors.foreach { author =>
      val opt = el[html.Option]("option", text = author); opt.value = author
      authorMenu.appendChild(opt)
    }
    def rebuildFigureMenu(selectedAuthor: String): Unit =
      val prevVal = if youtubeClip.isDefined then youtubeClip.get.id else figureMenu.value
      figureMenu.innerHTML = ""
      val groups = YoutubeTrainingClips.menuGroups(Option(selectedAuthor))
      if groups.isEmpty then
        val emptyOpt = el[html.Option]("option", text = s"${Option(selectedAuthor).getOrElse("")} \u2014 (no mocap capture loaded yet)")
        emptyOpt.value = ""
        emptyOpt.disabled = true
        figureMenu.appendChild(emptyOpt)
      else
        // identical names across authors (e.g. Sombrero) get " (1)", " (2)", ... in menu order
        val menuLabels = StudioBarVideoFilter.disambiguateLabels(groups.flatMap(g => g.takes.map(_.displayLabel) ++ g.clips.map(_.menuLabel)))
        var menuLabelIdx = 0
        groups.foreach { g =>
          val grp = dom.document.createElement("optgroup").asInstanceOf[html.OptGroup]
          grp.label = g.author
          g.takes.foreach { t =>
            val opt = el[html.Option]("option", text = menuLabels(menuLabelIdx)); menuLabelIdx += 1; opt.value = t.label
            grp.appendChild(opt)
          }
          g.clips.foreach { c =>
            val opt = el[html.Option]("option", text = menuLabels(menuLabelIdx)); menuLabelIdx += 1; opt.value = c.id
            opt.title = c.youtubeUrl
            grp.appendChild(opt)
          }
          figureMenu.appendChild(grp)
        }
        val values = groups.flatMap(g => g.takes.map(_.label) ++ g.clips.map(_.id))
        if values.contains(prevVal) then figureMenu.value = prevVal
        else values.headOption.foreach(v => figureMenu.value = v)
    figureMenu.id = "capture-figure"
    figureMenu.title = "Show a video-linked figure (prefixed by author / publisher)"
    rebuildFigureMenu("")
    refreshExtraClipMenus = () =>
      YoutubeTrainingClips.MenuAuthors.foreach { author =>
        val present = (0 until authorMenu.options.length).exists(i => authorMenu.options(i).asInstanceOf[html.Option].value == author)
        if !present then
          val opt = el[html.Option]("option", text = author); opt.value = author
          authorMenu.appendChild(opt)
      }
      rebuildFigureMenu(authorMenu.value)
    if YoutubeTrainingClips.Extra.nonEmpty then refreshExtraClipMenus()
    authorMenu.onchange = _ =>
      rebuildFigureMenu(authorMenu.value)
      if figureMenu.value.nonEmpty then pickFigure(figureMenu.value)
      authorMenu.blur()
    figureMenu.onchange = _ =>
      if figureMenu.value.nonEmpty then pickFigure(figureMenu.value)
      figureMenu.blur()
    phaseIn.id = "capture-phase"; phaseIn.setAttribute("type", "number"); phaseIn.min = "0"; phaseIn.max = "7.5"; phaseIn.step = "0.5"
    entryBpmBtn.id = "capture-bpm-entry"; entryBpmBtn.setAttribute("type", "button"); entryBpmBtn.title = s"Practice tempo: ${CaptureSettings.EntryBpm.toInt} BPM"
    videoBpmBtn.id = "capture-bpm-video"; videoBpmBtn.setAttribute("type", "button"); videoBpmBtn.title = f"The dancers' tempo in the video (native 1x): ${gvhmrBinding.sourceBpm}%.1f BPM"
    captureInfo.id = "capture-info"
    modelSel.onchange = _ => { BodyModel.parse(modelSel.value).foreach(m => setCapture(capture.withModel(m))); modelSel.blur() }
    rangeSel.onchange = _ =>
      val bars = activeClipBars
      val total = CaptureSettings.totalCounts(bars)
      CaptureSettings.parseRangePreset(rangeSel.value, bars).foreach { (f, t) =>
        if f == 1 && t == total then setCapture(capture.withFullClip)
        else setCapture(capture.withRange(f, t))
      }
    def applyFrom(): Unit =
      val bars = activeClipBars
      val total = CaptureSettings.totalCounts(bars)
      fromIn.value.toIntOption.foreach { raw =>
        val f = math.max(1, math.min(raw, total))
        val t = math.max(f, capture.effectiveTo(bars))
        setCapture(capture.withRange(f, t))
        syncCaptureBar()
      }
    def applyTo(): Unit =
      val bars = activeClipBars
      val total = CaptureSettings.totalCounts(bars)
      toIn.value.toIntOption.foreach { raw =>
        val t = math.max(1, math.min(raw, total))
        val f = math.min(capture.effectiveFrom(bars), t)
        setCapture(capture.withRange(f, t))
        syncCaptureBar()
      }
    fromIn.onchange = _ => applyFrom()
    toIn.onchange = _ => applyTo()
    fromIn.onkeydown = e => if e.key == "Enter" then applyFrom()
    toIn.onkeydown = e => if e.key == "Enter" then applyTo()
    onceBox.onchange = _ => setCapture(capture.withOnce(onceBox.checked))
    mirrorBox.onchange = _ => setCapture(capture.withMirrored(mirrorBox.checked))
    phaseIn.onchange = _ => phaseIn.value.toDoubleOption.foreach(p => setCapture(capture.withPhase(p)))
    entryBpmBtn.onclick = _ => setBpm(CaptureSettings.EntryBpm)
    videoBpmBtn.onclick = _ => setBpm(captured.fold(gvhmrBinding.sourceBpm)(_.binding.sourceBpm))
    captureOnly ++= Seq(rangeSel, fromIn, toIn, onceBox, mirrorBox, phaseIn) // wall, audio and tempo buttons: every model
    magnetToggleBtn.id = "magnet-toggle-btn"
    magnetToggleBtn.setAttribute("type", "button")
    magnetToggleBtn.title = "Toggle magnetic hold attractors (pulls hands onto partner's shoulder, shoulder blade, or palms via arm IK)"
    magnetToggleBtn.onclick = _ => persistMagnetSettings(magnetSettings.toggled, snap = true)
    magnetMenuBtn.id = "magnet-menu-btn"
    magnetMenuBtn.setAttribute("type", "button")
    magnetMenuBtn.title = "Configure magnetic hold attractors"
    magnetMenuBtn.onclick = e =>
      e.stopPropagation()
      magnetPopoverOpen = !magnetPopoverOpen
      if magnetPopoverOpen then
        val r = magnetToggleBtn.getBoundingClientRect()
        magnetPopover.style.left = s"${math.max(12.0, math.min(r.left, dom.window.innerWidth - 332.0))}px"
        magnetPopover.style.bottom = s"${math.max(12.0, dom.window.innerHeight - r.top + 6.0)}px"
      syncMagnetUi()
    magnetWrap.append(magnetToggleBtn)
    magnetMenuBtn.style.display = "none"

    magnetPopover.id = "magnet-popover"
    magnetPopover.style.display = "none"
    magnetAutoBox.setAttribute("type", "checkbox")
    magnetAutoBox.onchange = _ => persistMagnetSettings(magnetSettings.copy(autoFromHold = magnetAutoBox.checked), snap = true)
    magnetMarkersBox.setAttribute("type", "checkbox")
    magnetMarkersBox.onchange = _ => persistMagnetSettings(magnetSettings.copy(showMarkers = magnetMarkersBox.checked), snap = false)
    magnetSpacingBox.setAttribute("type", "checkbox")
    magnetSpacingBox.onchange = _ => persistMagnetSettings(magnetSettings.copy(autoSpacing = magnetSpacingBox.checked), snap = true)
    magnetStrengthIn.setAttribute("type", "range")
    magnetStrengthIn.min = "0"; magnetStrengthIn.max = "400"; magnetStrengthIn.step = "5"
    magnetStrengthIn.oninput = _ =>
      magnetStrengthIn.value.toDoubleOption.foreach(v => persistMagnetSettings(magnetSettings.withStrength(v / 100.0), snap = false))
    magnetResetBtn.setAttribute("type", "button")
    magnetResetBtn.onclick = _ => persistMagnetSettings(magnetSettings.clearOverrides, snap = true)

    val magnetHeader = el[html.Div]("div", "magnet-popover-head")
    val magnetTitle  = el[html.Span]("span", "magnet-popover-title", "Hold Magnets")
    magnetHeader.append(magnetTitle, magnetResetBtn)

    val magnetOpts = el[html.Div]("div", "magnet-popover-opts")
    magnetOpts.append(labelled("Auto from hold", magnetAutoBox), labelled("Show markers", magnetMarkersBox), labelled("Auto spacing", magnetSpacingBox))

    val magnetStrengthRow = el[html.Div]("div", "magnet-strength-row")
    magnetStrengthRow.append(el[html.Span]("span", "magnet-strength-label", "Strength"), magnetStrengthIn, magnetStrengthVal)

    val magnetPairsGrid = el[html.Div]("div", "magnet-pairs-grid")
    MagnetPair.All.foreach { pair =>
      val btn = el[html.Button]("button", "magnet-pair-pill", pair.label)
      btn.setAttribute("type", "button")
      btn.dataset("pairId") = pair.id
      btn.onclick = _ =>
        val (pos, hh) = detectedHoldState()
        val autoPairs = HoldAttractors.pairsFor(pos, hh)
        val next = magnetSettings.togglePair(pair, autoPairs)
        val withOn = if !next.enabled then next.copy(enabled = true) else next
        persistMagnetSettings(withOn, snap = true)
      magnetPairBtns(pair) = btn
      magnetPairsGrid.append(btn)
    }

    magnetPopover.append(magnetHeader, magnetStatusLine, magnetOpts, magnetStrengthRow, magnetPairsGrid)
    dom.document.body.appendChild(magnetPopover)
    dom.window.addEventListener("pointerdown", (e: dom.PointerEvent) =>
      if magnetPopoverOpen then
        val t = e.target.asInstanceOf[dom.Node]
        if !magnetPopover.contains(t) && !magnetWrap.contains(t) then
          magnetPopoverOpen = false
          syncMagnetUi()
    )
    dom.window.addEventListener("keydown", (e: dom.KeyboardEvent) =>
      if magnetPopoverOpen && e.key == "Escape" then
        magnetPopoverOpen = false
        syncMagnetUi()
    )
    syncMagnetUi()

    dom.window.asInstanceOf[js.Dynamic].salsaMagnets = js.Dynamic.literal(
      status = () => {
        val (pos, hh) = detectedHoldState()
        val autoPairs = detectedAutoPairs()
        val effPairs  = magnetSettings.effectivePairsFromAuto(autoPairs)
        val viewStat  = armEditView.map(_.magnetStatus()).getOrElse(js.Dynamic.literal(sitesFound = 0, activePairs = js.Array()))
        val srcDists  = js.Dynamic.literal()
        lastLiveHold.distances.foreach { (p, d) =>
          srcDists.updateDynamic(p.id)(math.rint(d * 1000.0) / 10.0)
        }
        js.Dynamic.literal(
          enabled = magnetSettings.enabled,
          autoFromHold = magnetSettings.autoFromHold,
          showMarkers = magnetSettings.showMarkers,
          autoSpacing = magnetSettings.autoSpacing,
          handDisplacementCm = viewStat.handDisplacementCm,
          spacingDeltaCm = viewStat.spacingDeltaCm,
          elbow = viewStat.elbow,
          elbowSitesCm = viewStat.elbowSitesCm,
          sites = viewStat.sites,
          chains = viewStat.chains,
          strength = magnetSettings.clampedStrength,
          detectionSource = detectionSourceLabel(),
          sourceDistancesCm = srcDists,
          detectedPosition = pos.fold("")(_.toString),
          detectedHandHold = hh.fold("")(_.toString),
          autoPairs = js.Array(autoPairs.toVector.map(_.id).sorted*),
          effectivePairs = js.Array(effPairs.toVector.map(_.id).sorted*),
          sitesFound = viewStat.sitesFound,
          pairs = viewStat.activePairs,
          clipPain = js.Dynamic.literal(
            active = staticPainOffsetActive,
            beforeAvgCm = math.rint(lastPainResult.beforeAvgPainCm * 10.0) / 10.0,
            afterAvgCm = math.rint(lastPainResult.afterAvgPainCm * 10.0) / 10.0,
            dxCm = math.rint(lastPainResult.offset.dx * 1000.0) / 10.0,
            dzCm = math.rint(lastPainResult.offset.dz * 1000.0) / 10.0,
            yawDeg = math.rint(lastPainResult.offset.yawDeg * 10.0) / 10.0,
            activeSamples = lastPainResult.activeSampleCount,
            totalSamples = lastPainResult.sampleCount,
            beforeMinTorsoCm = math.rint(lastPainResult.beforeMinTorsoM * 1000.0) / 10.0,
            afterMinTorsoCm = math.rint(lastPainResult.afterMinTorsoM * 1000.0) / 10.0
          )
        )
      },
      setEnabled = (on: Boolean) => persistMagnetSettings(magnetSettings.copy(enabled = on), snap = true),
      setStrength = (v: Double) => persistMagnetSettings(magnetSettings.withStrength(v), snap = false),
      setShowMarkers = (on: Boolean) => persistMagnetSettings(magnetSettings.copy(showMarkers = on), snap = false),
      setAutoSpacing = (on: Boolean) => persistMagnetSettings(magnetSettings.copy(autoSpacing = on), snap = true),
      togglePair = (id: String) => MagnetPair.parse(id).foreach { pair =>
        persistMagnetSettings(magnetSettings.togglePair(pair, detectedAutoPairs()), snap = true)
      },
      resetOverrides = () => persistMagnetSettings(magnetSettings.clearOverrides, snap = true)
    )

    captureBar.append(
      labelled("Body", modelSel), labelled("Author", authorMenu), labelled("Figure", figureMenu), labelled("Counts", rangeSel), labelled("from", fromIn), labelled("to", toIn),
      labelled("once", onceBox), labelled("phase", phaseIn), labelled("mirrored", mirrorBox),
      labelled("Video wall", videoWallBox), labelled("Video audio", videoAudioBox),
      magnetWrap,
      labelled("BPM", entryBpmBtn))
    captureInfo.style.display = "none"
    syncCaptureBar()
    dom.window.asInstanceOf[js.Dynamic].salsaStudioCapture = js.Dynamic.literal(
      seek = (p: Double) => { if clock.isDefined then togglePlay(); pausedBeat = p },
      pose = () => { captured.foreach(c => captureStage.update(c.clipTimeAt(currentBeat))); captureStage.pose() },
      rig = () => captureStage.rig(),
      words = () => js.Array(band.countVoice.scheduled.toSeq*),
      status = () => captureStatus(),
      videoWall = () => videoWall.status,
      wallPixels = () => sampleWall(),
      view = () => js.Dynamic.literal(
        camera = js.Array(camera.position.x, camera.position.y, camera.position.z),
        target = js.Array(controls.target.x, controls.target.y, controls.target.z),
        dancers = captureStage.bounds())
    )
    dom.window.asInstanceOf[js.Dynamic].salsaStudioSmplx = js.Dynamic.literal(
      rig = () => smplxDsl.rig(),
      pose = () => smplxDsl.pose(),
      bounds = () => smplxDsl.bounds(),
      status = () => smplxDsl.status,
      stages = () => js.Dynamic.literal(clothed = smplxClothedStage.status),
      seek = (beat: Double) => { if clock.isDefined then togglePlay(); pausedBeat = beat }
    )
    // for automated checks: the sole marks of the rendered feet at a count position (video-driven Basic Step or
    // Crossbody Lead capture), and where the markers' motion comes from
    dom.window.asInstanceOf[js.Dynamic].salsaStudioLeaderboard = () => leaderboard.status
    dom.window.asInstanceOf[js.Dynamic].salsaStudioFollowerboard = () => followerboard.status
    dom.window.asInstanceOf[js.Dynamic].salsaStudioMlStatus = () => js.Dynamic.literal(
      loaded = !mlBundle.isEmpty,
      predictions = mlBundle.predictions.size,
      corrections = ActiveLearning.collectAll(leaderboardEdits, followerboardEdits, lastLeaderTable, lastFollowerTable).size,
      busy = mlBusy,
      accuracyPct = mlBundle.metrics.map(_.accuracyPercent).getOrElse(0)
    )
    loadMlPredictions()
    dom.window.asInstanceOf[js.Dynamic].salsaStudioFootMarkers = js.Dynamic.literal(
      soles = (position: Double) =>
        js.Array(motionSoles(position).toSeq.flatMap(_.toSeq.sortBy((k, _) => k.toString).map { (k, m) =>
          js.Dynamic.literal(dancer = k._1.toString, foot = k._2.toString, wx = m.center.x, wz = m.center.z, yaw = m.yaw, soleY = m.soleY)
        })*),
      stanceSoles = (position: Double) =>
        js.Array(motionStanceSoles(position).toSeq.flatMap(_.toSeq.sortBy((k, _) => k.toString).map { (k, m) =>
          js.Dynamic.literal(dancer = k._1.toString, foot = k._2.toString, wx = m.center.x, wz = m.center.z, yaw = m.yaw, soleY = m.soleY)
        })*),
      source = () => if videoDrivenActive then "video-basic-step" else if crossbodyMarkersActive then "crossbody-lead" else "dsl",
      pivotArcs = () =>
        js.Array(footprintView.currentPivotArcs.map(a => js.Dynamic.literal(
          dancer = a.dancer.toString, foot = a.foot.toString, wx = a.center.x, wz = a.center.z,
          startYaw = a.startYaw, endYaw = a.endYaw, currentYaw = a.currentYaw,
          pivotDeg = a.pivotDeg, radius = a.radius, progress = a.clampedProgress, label = a.label
        ))*),
      // footsteps of the video-driven analysis flagged for review (not drawn): dancer, foot, footstep number, count, beat
      review = () =>
        js.Dynamic.literal(source = footstepReviewSource, count = footstepReview.size,
          footsteps = js.Array(footstepReview.map(r => js.Dynamic.literal(dancer = r.dancer.toString, foot = r.foot.toString,
            number = r.number, count = r.count, beat = r.beat, expected = r.expected.fold("")(_.toString),
            reason = r.reason.toString))*))
    )

  /** The capture bar shows the current settings; the capture-only controls are disabled with the mannequins. */
  private def syncCaptureBar(): Unit =
    val bars = activeClipBars
    syncBarAndRangeOptions(bars)
    val (effFrom, effTo) = capture.effectiveRange(bars)
    modelSel.value = capture.model.id
    rangeSel.value = CaptureSettings.rangeLabel(capture, bars)
    fromIn.value = effFrom.toString
    toIn.value = effTo.toString
    onceBox.checked = capture.once
    mirrorBox.checked = capture.mirrored
    videoWallBox.checked = capture.videoWall
    videoAudioBox.checked = capture.videoAudio
    syncVideoAudioBtn()
    syncMusicSourceUi()
    if !capture.active then captureInfo.textContent = capture.model.label + (if capture.model.isSmplxDsl && figure.name == Figures.basicStep.name then " · video-driven BasicStep" else "")
    syncFigureMenu()
    phaseIn.value = if capture.phase == capture.phase.floor then capture.phase.toInt.toString else capture.phase.toString
    videoBpmBtn.textContent = f"${videoSourceBpm}%.0f BPM"
    syncVideoTempoButtons()
    captureOnly.foreach(_.asInstanceOf[js.Dynamic].disabled = !capture.active)
    captureBar.className = if capture.active then "capture-bar active" else "capture-bar"
    syncBarButton()

  /** New capture settings. Entering a capture model from the mannequins starts at 138 bpm (CaptureSettings.EntryBpm)
    * and at the range's first count; switching between the mannequins and a capture pauses. A new range, bar, once or
    * phase while playing starts the range over at its first count (on the same running tempo), mirrored just flips.
    */
  private def setCapture(next0: CaptureSettings): Unit =
    val next   = CaptureSettings.normalized(next0)
    val before = capture
    if next != before then
      val switching = before.active != next.active
      if before.model != next.model then
        val nextBpm = CaptureSettings.bpmAfterModelChange(bpm, before.model, next.model)
        if nextBpm != bpm then setBpm(nextBpm)
      val restart = clock.isDefined && !switching && next.copy(mirrored = before.mirrored, model = before.model, videoWallChoice = before.videoWallChoice, videoAudio = before.videoAudio) != before
      if clock.isDefined && (switching || restart) then togglePlay()
      transport = transport.copy(beat = pausedBeat).withCapture(next)
      pausedBeat = if restart || (switching && next.active) then 0.0 else transport.beat
      endAt = None
      captured = capturedOf(next)
      applyVisibility()
      syncCaptureBar()
      if restart then togglePlay()

  private var captureClipTime = 0.0

  /** One frame with a capture model: the GLB at the clip time of the shared clock's position; mannequins hidden. */
  private def renderCapture(c: CapturedFigure): (Int, String) =
    val beat = currentBeat
    if leader.root.visible || follower.root.visible then applyVisibility()
    footWaves.hide()
    captureClipTime = c.clipTimeAt(beat)
    showCaptureFootprints(c, beat)
    followTravel(Vec2(0, 0))
    captureStage.dancerPlacements.foreach(c => couple = Some(c)) // the camera presets frame the captured couple
    // endless loops (default) close their seam: the last counts blend towards the pose at the loop start (LoopClosure)
    val loopRange =
      if c.controls.loop then
        val r = c.playedCounts
        Some((c.binding.firstCountAt + (r.first - 1) * c.binding.secondsPerCount, c.binding.firstCountAt + r.last * c.binding.secondsPerCount,
          c.binding.secondsPerCount))
      else None
    captureStage.updateLooped(captureClipTime, loopRange)
    // the source video wall (muted; ClipMusicPlayer owns original clip audio & open salsa songs)
    val captureRunning = clock.isDefined && !c.isFinishedAt(beat)
    videoWall.update(captureClipTime, c.controls.mirrored, captureRunning, bpm, c.binding.sourceBpm, audioOn = false)
    val effMusic = clipMusic.updateCapture(
      youtubeClipId = youtubeClip.map(_.id),
      take = capture.take,
      clipTime = captureClipTime,
      running = captureRunning,
      playbackBpm = bpm,
      bindingSourceBpm = c.binding.sourceBpm,
      bindingFirstCountAt = c.binding.firstCountAt,
      musicMuted = band.soundMutes.musicMuted,
      silentMode = SilentOutput.silent
    )
    band.setExternalMusicActive(effMusic != MusicMode.BuiltInRhythm)
    val count = c.countAt(beat)
    showCount(count.toString, count == 1 || count == 5)
    val baseForBar = if youtubeClip.isDefined then c else activeBaseCapture
    val bar = CaptureSettings.barAt(baseForBar, captureClipTime)
    val takeLabel = youtubeClip.map(yt => " · " + yt.menuLabel).getOrElse(if capture.take.isCaptureOnly then " · " + capture.take.label else "")
    val modelLabel =
      if youtubeClip.isDefined then PromptHmrTrainingIndex.sourceLabel(capture.model, youtubeClip.get.id, trainingMocapIndex)
      else capture.model.label
    val text = s"${modelLabel}${takeLabel} · ${captureStage.state} · phrase ${bar} · count ${count}" +
      (if c.isFinishedAt(beat) then " · end" else "")
    if captureInfo.textContent != text then captureInfo.textContent = text
    (count, youtubeClip.map(_.menuLabel).getOrElse(if capture.take.isCaptureOnly then capture.take.label else c.figure.name))

  /** Whether the shown capture is a capture-only take on an SMPL-X capture body (the captures with foot markers). */
  /** A capture shown on the clothed SMPL-X bodies: FlowHMR (Clothed, Capture) or PromptHMR (Clothed, Capture). */
  private def captureOnClothedBodies: Boolean =
    capture.model == BodyModel.FlowHmrClothedCapture || capture.model == BodyModel.PromptHmrClothedCapture

  private def crossbodyMarkersActive: Boolean =
    CaptureStagePolicy.showsCaptureFootprints(capture.model, captured.isDefined)

  private def captureClothed: Boolean = captureOnClothedBodies

  /** The sole marks of the four rendered feet at a count position, for the motion that drives the markers now:
    * the video-driven Basic Step on SMPL-X Neutral (DSL / Clothed), or the Crossbody Lead capture. None otherwise.
    */
  private def motionSoles(position: Double): Option[Map[(Dancer, Foot), SoleMark]] =
    if videoDrivenActive then smplxDsl.videoSoles(videoBasicStep, position)
    else if crossbodyMarkersActive then captured.flatMap(c => captureStage.soleMarks(c.clipTimeAt(position)))
    else None

  private def motionStanceSoles(position: Double): Option[Map[(Dancer, Foot), SoleMark]] =
    if videoDrivenActive then smplxDsl.videoSoles(videoBasicStep, position)
    else if crossbodyMarkersActive then captured.flatMap(c => captureStage.stanceSoleMarks(c.clipTimeAt(position), c.binding.secondsPerCount))
    else None

  /** Footsteps of the video-driven MoCap analysis (video-driven Basic Step, Crossbody Lead capture) that do not follow
    * the default footstep rule and are not marked as exceptions: not drawn, kept for review
    * (window.salsaStudioFootMarkers.review).
    */
  private var footstepReview: Vector[FootstepReview] = Vector.empty
  private var footstepReviewSource: String           = "dsl"

  private def checked(source: String, c: FootstepCheck): Vector[Footprint] =
    footstepReview = c.review
    footstepReviewSource = source
    c.shown

  /** The DSL footprints, moved under the soles of the video-driven Basic Step when it drives the SMPL-X dancers; then
    * only the footsteps matching the default footstep rule (or marked as exceptions) stay drawn.
    */
  private def dslFootprintsAt(beat: Double): Vector[Footprint] =
    val prints = footprintsAt(beat)
    if !videoDrivenActive then
      footstepReview = Vector.empty
      footstepReviewSource = "dsl"
      prints
    else
      val moved  = MotionFootprints.relocate(prints, (d, f, k) => motionSoles(k.toDouble).flatMap(_.get((d, f))), Some(Footprints.landedBeat(beat)))
      val placed = moved.map(footprintEdits.placed)
      val exc    = combinedBoardExceptions(dancePlayer.timeline.figureName, FootstepReview.exceptionsOf(dancePlayer.timeline))
      checked("video-basic-step", FootstepReview.checkCaptured(placed, exc))

  /** Capture-only takes: footprints of both feet of both dancers under their captured soles; otherwise hidden. */
  private def showCaptureFootprints(c: CapturedFigure, beat: Double): Unit =
    if !crossbodyMarkersActive then footprintView.hide()
    else
      captureStage.soleMarks(captureClipTime) match
        case None => footprintView.hide() // the GLB is still loading
        case Some(_) =>
          val takeName =
            if youtubeClip.isDefined then activeFigureName
            else if capture.take.isCaptureOnly then capture.take.label
            else c.figure.name
          val soleLookup: (Dancer, Foot, Int) => SoleMark = (d, f, k) =>
            captureStage.stanceSoleMarks(c.clipTimeAt(k.toDouble), c.binding.secondsPerCount)
              .flatMap(_.get((d, f))).getOrElse(SoleMark(Vec2(0, 0), 0))
          val stepSole: (Dancer, Foot, Int, SoleMark) => SoleMark = (d, f, k, prev) =>
            captureStage.steppingStanceSoleMark(d, f, c.clipTimeAt(k.toDouble), c.binding.secondsPerCount, c.clipTimeAt((k - 1).toDouble))
              .getOrElse(soleLookup(d, f, k))
          val rawPrints = MotionFootprints.captured(takeName, beat,
            soleLookup,
            countStep = captureCountStep(takeName),
            steppingSoleAt = Some(stepSole))
          val prints = rawPrints.map(footprintEdits.placed)
          val baseExc = combinedBoardExceptions(takeName, FootstepReview.exceptionsOf(dancePlayer.timeline))
          val curBar  = math.max(0, Footprints.landedBeat(beat)) / MotionFootprints.Counts + 1
          val exc: FootstepReview.Exceptions = (d, count) =>
            baseExc(d, count) || {
              val ed = if d == Dancer.Leader then leaderboardEdits else followerboardEdits
              ed.get(takeName, LeaderboardRowKey(curBar, count)).exists(e =>
                e.foot.exists(_.isDefined) || e.category.exists(cat => !MotionFootprints.isPauseCategory(cat))
              )
            }
          val shown = checked(if capture.take.isCaptureOnly then capture.take.id else "basic-capture",
            FootstepReview.checkCaptured(prints, exc))
          ensureCapturedBoardAnalyzed(c, activeFigureName)
          footprintView.show(shown, editMode = editMode, active = footprintEditor.flatMap(_.active),
            handles = footprintEditor.filter(_ => editMode).map(_.handles).getOrElse(Set.empty), glowOn = footprintGlow)


  /** The procedural models: the wall (and its music) on the GVHMR beat schedule of the DSL beat. */
  private def updateWallOnBeats(): Unit =
    if videoWall.visible then
      videoWall.update(VideoWallTiming.GvhmrInput.beatClipTime(currentBeat, gvhmrBinding.firstCountAt, gvhmrBinding.secondsPerCount),
        mirror = false, running = clock.isDefined, bpm = bpm, sourceBpm = gvhmrBinding.sourceBpm, audioOn = false)
    val effMusic = clipMusic.updateDsl(
      beat = currentBeat,
      running = clock.isDefined,
      playbackBpm = bpm,
      musicMuted = band.soundMutes.musicMuted,
      silentMode = SilentOutput.silent
    )
    band.setExternalMusicActive(effMusic != MusicMode.BuiltInRhythm)

  /** The figure shown now: the active capture-only take, or the figure the top bar shows (also a pending one while playing). */
  private def activeFigureName: String =
    // a YouTube training clip is its own figure on the boards (never the previously selected Library of Dance / DSL figure)
    YoutubeClipBoard.activeFigureName(Option(youtubeClip).flatten, capture.active, capture.take, figureSel.value)

  /** The Figure menu shows the active video-linked figure, or blank when a non-video DSL figure is active. */
  private def syncFigureMenu(): Unit =
    if dom.document.activeElement != figureMenu then
      val a = activeFigureName
      if youtubeClip.isDefined then
        if figureMenu.value != youtubeClip.get.id then figureMenu.value = youtubeClip.get.id
      else
      if CaptureTake.parse(a).isDefined then
        if figureMenu.value != a then figureMenu.value = a
      else
        figureMenu.selectedIndex = -1

  /** The video-driven Basic Step (VideoBasicStep, the GVHMR cycle with DSL-editable foot placements), both dancers at
    * the captured couple's own placements (their real 0.48 m spacing; the closed position's 0.32 m spacing made the
    * captured hip travel collide); feet kept on the floor by SmplxGrounding. It drives the SMPL-X dancers whenever BasicStep plays on an SMPL-X DSL model.
    */
  private lazy val videoBasicStep: VideoBasicStep = VideoBasicStep.default
  private def videoDrivenActive: Boolean = smplxDslActive && figure.name == Figures.basicStep.name

  /** A figure from the Figure menu: a capture model (which ignores the DSL figures) switches to SMPL-X Neutral
    * (Clothed); the figure is chosen like in the top bar (playing: at the next bar boundary).
    */
  private def pickFigure(name: String): Unit =
    YoutubeTrainingClips.parse(name) match
      case Some(c) => selectYoutubeClip(c)
      case None    => clearYoutubeClip(); pickLibraryFigure(name)

  private def pickLibraryFigure(name: String): Unit =
    // BasicStep is also a DSL figure, so it is not capture-only. While a capture model is showing,
    // the Library of Dance BasicStep menu entry must stay on that capture instead of dropping to
    // the SMPL-X clothed video-driven BasicStep, which bypasses live 3D hold detection.
    CaptureTake.parse(name).filter(t => t.isCaptureOnly || capture.active) match
      case Some(t) =>
        setCapture(capture.withTake(t).withFullClip)
        figureMenu.value = t.label
      case None if Figures.all.exists(_.name == name) =>
        if capture.active then setCapture(capture.withModel(BodyModel.SmplxClothed))
        if !studioBarOpeningVideo && (staticPosition.isDefined || positionSel.value.nonEmpty) then
          positionSel.value = ""
          positionSel.dispatchEvent(dom.Event("change"))
        figureSel.value = name
        figureSel.dispatchEvent(dom.Event("change"))
        figureMenu.value = name
      case None => ()

  /** Renders a frame and reads the canvas pixels at points on the wall, with and without the wall (headless checks). */
  private def sampleWall(): js.Dynamic =
    val points = videoWall.samplePoints(6)
    val gl = renderer.asInstanceOf[js.Dynamic].getContext()
    val w = gl.drawingBufferWidth.asInstanceOf[Int]
    val h = gl.drawingBufferHeight.asInstanceOf[Int]
    val px = js.typedarray.Uint8Array(4)
    def read(): js.Array[js.Array[Int]] =
      renderer.render(scene, camera)
      points.map { p =>
        val v = js.Dynamic.newInstance(js.constructorOf[Vector3])(p(0), p(1), p(2))
        v.project(camera)
        val x = ((v.x.asInstanceOf[Double] + 1) / 2 * w).toInt
        val y = ((v.y.asInstanceOf[Double] + 1) / 2 * h).toInt
        if x >= 0 && x < w && y >= 0 && y < h then
          gl.readPixels(x, y, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, px)
          js.Array(px(0).toInt, px(1).toInt, px(2).toInt, x, y)
        else js.Array(-1, -1, -1, x, y)
      }
    val withWall = read()
    val shown = videoWall.visible
    videoWall.show(false)
    val without = read()
    videoWall.show(shown)
    renderer.render(scene, camera)
    js.Dynamic.literal(width = w, height = h, visible = shown, samples = withWall, background = without)

  private def captureStatus(): js.Dynamic =
    val st = captureStage.status
    st.model = capture.model.id
    st.take = capture.take.id
    val base = activeBaseCapture
    val bars = activeClipBars
    captured.foreach { c => st.clipFrames = c.clip.frames; st.clipDuration = c.clip.durationSeconds; st.firstCountAt = (if youtubeClip.isDefined then c else base).binding.firstCountAt; st.secondsPerCount = c.binding.secondsPerCount }
    val (effFrom, effTo) = capture.effectiveRange(bars)
    st.active = capture.active
    st.from = effFrom
    st.to = effTo
    st.totalCounts = CaptureSettings.totalCounts(bars)
    st.bar = capture.effectiveBar(bars)
    st.range = CaptureSettings.rangeLabel(capture, bars)
    st.once = capture.once
    st.mirroredSetting = capture.mirrored
    st.phase = capture.phase
    st.bpm = bpm
    captured.foreach { c =>
      val b = currentBeat
      val t = c.clipTimeAt(b)
      st.position = b
      st.count = c.countAt(b)
      st.finished = c.isFinishedAt(b)
      st.clipBar = CaptureSettings.barAt(base, t)
      st.frame = c.clip.frameAt(t)
      st.sourceBpm = c.binding.sourceBpm
      st.playedFrom = c.playedCounts.first
      st.playedTo = c.playedCounts.last
    }
    st.videoWallSetting = capture.videoWall
    st.videoAudioSetting = capture.videoAudio
    st.videoWall = videoWall.status
    st.music = clipMusic.status
    st.bandLockErrors = band.captureLockErrors
    st.voiceLockErrors = band.countVoice.captureLockErrors
    st.scheduledHits = band.captureScheduledHits
    st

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
    leaderboard.place(LeaderboardLayout.leftWingOf(videoWall.wallLayout))
    leaderboard.setPlacement(LeaderboardEditorPlacement.of(cameraPreset, Dancer.Leader))
    leaderboard.setEditorOpen(false)
    followerboard.place(LeaderboardLayout.rightWingOf(videoWall.wallLayout))
    followerboard.setPlacement(LeaderboardEditorPlacement.of(cameraPreset, Dancer.Follower))
    followerboard.setEditorOpen(false)
    // Space toggles play / pause like the step counter, never while typing in a form field (KeyboardShortcuts)
    def keyTarget(e: dom.KeyboardEvent): (String, Boolean) = e.target match
      case el: dom.HTMLElement => (el.tagName, el.isContentEditable)
      case _                   => ("", false)
    dom.window.addEventListener("keydown", (e: dom.KeyboardEvent) => {
      val (tag, editable) = keyTarget(e)
      if KeyboardShortcuts.swallowsSpace(e.key, e.code, tag, editable) then
        e.preventDefault()
        e.stopPropagation()
        if KeyboardShortcuts.togglesPlayback(e.key, e.code, tag, editable, e.ctrlKey, e.altKey, e.metaKey, e.repeat) then togglePlayback()
    }, true)
    dom.window.addEventListener("keyup", (e: dom.KeyboardEvent) => {
      val (tag, editable) = keyTarget(e)
      if KeyboardShortcuts.swallowsSpace(e.key, e.code, tag, editable) then e.preventDefault()
    }, true)
    var boardDownX = 0.0
    var boardDownY = 0.0
    renderer.domElement.addEventListener("pointerdown", (e: dom.PointerEvent) => { boardDownX = e.clientX; boardDownY = e.clientY })
    renderer.domElement.addEventListener("pointerup", (e: dom.PointerEvent) => {
      if !editMode && math.hypot(e.clientX - boardDownX, e.clientY - boardDownY) < 6.0 then
        if leaderboard.hitsBoard(e.clientX, e.clientY, camera, renderer.domElement) then
          val nextOpen = !leaderboard.isEditorOpen
          followerboard.setEditorOpen(false)
          leaderboard.setPlacement(LeaderboardEditorPlacement.of(cameraPreset, Dancer.Leader))
          leaderboard.setEditorOpen(nextOpen)
        else if followerboard.hitsBoard(e.clientX, e.clientY, camera, renderer.domElement) then
          val nextOpen = !followerboard.isEditorOpen
          leaderboard.setEditorOpen(false)
          followerboard.setPlacement(LeaderboardEditorPlacement.of(cameraPreset, Dancer.Follower))
          followerboard.setEditorOpen(nextOpen)
    })
    dom.window.addEventListener("resize", (_: dom.Event) => { resize(); placeEditHint() })
    dom.window.addEventListener("beforeunload", (_: dom.Event) => save())
    // the metronome clicks: the plain 8-count for the procedural dancers; with a capture model or video clip the clicks
    // follow the capture's count clock, like the band and the count voice
    dom.window.setInterval(
      () =>
        captured match
          case Some(c) => audio.pumpCapture(clock, c)
          case None    => clock.foreach(audio.pump)
      , 25)
    dom.window.setInterval(() => { band.pump(clock, captured); bandStrip.publish() }, 25) // silent while paused (clock None)
    dom.window.setInterval(() => tickBarSwitch(), 25)
    dom.window.setInterval(() => save(), 500)
    refreshTrainingMocapIndex()
    refreshPromptHmrTrainingIndex()
    refreshMusicCatalogs()
    refreshClipTakts()
    renderer.setAnimationLoop { (_: Double) =>
      applyDancerAlignment()
      captureStage.show(captured)
      captureStage.hideForTopView(topDown || videoView || boardView)
      if videoView || boardView then
        leader.root.visible = false
        follower.root.visible = false
      videoWall.useTake(if capture.active then capture.take else CaptureTake.BasicStep)
      videoWall.show(capture.showsVideoWall || youtubeClip.isDefined)
      videoWall.setOccluderOnly(youtubeClip.isDefined)
      updateYoutubeBackdrop()
      updateYoutubeBackground()
      syncFigureMenu()
      syncStudioBarAuthor()
      val (leaderShown, followerShown) =
        (CameraPreset.showsMannequin(visibility, Dancer.Leader, topDown || videoView || boardView), CameraPreset.showsMannequin(visibility, Dancer.Follower, topDown || videoView || boardView))
      smplxClothedStage.show(CaptureStagePolicy.showsSmplxDsl(capture.model, captured.isDefined), leaderShown, followerShown)
      val (count, shownFigure) = staticPosition match
        case _ if captured.isDefined => renderCapture(captured.get)
        case Some(p) =>
          val scene = StaticPose.of(p, planes, heels, Some(handHold)) // in Open the hand hold drives the arms
          leader.update(scene.leader)
          follower.update(scene.follower)
          smplxDsl.update(scene.leader, scene.follower)
          updateWallOnBeats()
          couple = Some((scene.leader.placement, scene.follower.placement))
          footWaves.hide()
          footprintView.hide() // a static position has no step sequence
          followTravel(Vec2(0, 0))
          showCount("-", accent = false)
          (0, p.toString)
        case None =>
          tickBarSwitch() // a pending figure change switches here, at the bar boundary, before this frame's pose is computed
          if Transport.endingDone(endAt, currentBeat, player.EndBeats) then finishStop() // only an explicit Stop ends the dance
          val pose = dancePlayer.poseAt(currentBeat, endAt, heels, Some(handHold), figureVariant) // the chosen heels, with the planted back foot raised on forward steps; the footprint edits danced
          lastPose = Some(pose)
          couple = Some((pose.leader.placement, pose.follower.placement))
          leader.update(pose.leader)
          follower.update(pose.follower)
          // SMPL-X Neutral (DSL / Clothed): BasicStep moves like the GVHMR video (VideoBasicStep), every other figure is
          // the DSL pose retargeted (SmplxRetarget)
          if videoDrivenActive then smplxDsl.updateVideoDriven(videoBasicStep, currentBeat, pose.leader, pose.follower)
          else smplxDsl.update(pose.leader, pose.follower)
          updateWallOnBeats()
          footWaves.show(player, pose, currentBeat, endAt)
          footprintView.show(dslFootprintsAt(currentBeat), editMode, footprintEditor.flatMap(_.active), footprintEditor.filter(_ => editMode).map(_.handles).getOrElse(Set.empty), footprintGlow) // both dancers, also a hidden one
          followTravel(player.travelAt(currentBeat, endAt)) // Adelante / Atras: camera and floor follow the couple
          showCount(pose.count.toString, pose.count == 1 || pose.count == 5)
          (pose.count, figure.name)
      controls.update()
      updateTopDown()
      footprintView.faceCamera(camera.position, controls.target)
      updateTransport()
      updateLeaderboard(currentBeat)
      val alignReady = if capture.active then captureStage.ready else videoDrivenActive && smplxDsl.ready
      val showAlignGizmo = alignGizmo.gizmoActive(editMode = true, dancerAlignSupported) && !videoView && !boardView && alignReady
      if showAlignGizmo then
        val (lv, fv) = (visibility.shows(Dancer.Leader), visibility.shows(Dancer.Follower))
        val poses = if capture.active then captureStage.dancerGizmoPoses(lv, fv) else smplxDsl.dancerGizmoPoses(lv, fv)
        dancerAlignView.update(poses, visible = true,
          hovered = dancerAlignEditor.flatMap(_.hovered),
          active = dancerAlignEditor.flatMap(_.active))
      else dancerAlignView.hide()
      syncEditAlignUi()
      val nowMs = dom.window.performance.now()
      val dtSec = if lastMagnetTickMs > 0.0 then math.min(0.1, math.max(0.0, (nowMs - lastMagnetTickMs) / 1000.0)) else 0.0
      lastMagnetTickMs = nowMs
      updateCapturePainOptimization()
      if staticPosition.isEmpty && capture.active then
        val clipKey = capture.model.id + "|" + activeFigureName
        val jumped  = clipKey != lastLiveClipKey || clock.isEmpty || lastLiveBeat.isNaN || math.abs(currentBeat - lastLiveBeat) > 0.45
        lastLiveClipKey = clipKey
        lastLiveBeat = currentBeat
        val srcSites = armEditView.map(_.sampleSourceSites()).getOrElse(Map.empty)
        val knownPos    = lastLeaderTable.flatMap(t => t.barStartPosition(t.activeBar))
        val prefEmbrace = knownPos.filter(p => p == Position.Closed || p == Position.HalfOpen)
        val (nextTracker, det) =
          if jumped then liveHoldTracker.snap(srcSites, prefEmbrace, knownPosition = knownPos)
          else liveHoldTracker.step(srcSites, dtSec, prefEmbrace, knownPosition = knownPos)
        liveHoldTracker = nextTracker
        lastLiveHold = det
      else
        liveHoldTracker = LiveHoldTracker.Empty
        lastLiveHold = LiveHoldDetection.Invalid
        lastLiveClipKey = ""
        lastLiveBeat = Double.NaN
      val desiredMagnets = magnetSettings.effectivePairsFromAuto(detectedAutoPairs())
      magnetBlend =
        if magnetSnapNext || clock.isEmpty then
          magnetSnapNext = false
          magnetBlend.snap(desiredMagnets)
        else magnetBlend.step(desiredMagnets, dtSec)
      armEditView.foreach(_.applyAndShow(
        showSpheres = armToggle.on && !videoView && !boardView,
        magnetWeights = magnetBlend.effectiveWeights,
        magnetStrength = magnetSettings.clampedStrength,
        autoSpacing = magnetSettings.autoSpacing && !staticPainOffsetActive,
        showMagnetMarkers = magnetSettings.showMarkers && !videoView && !boardView
      ))
      if magnetPopoverOpen || (frames % 15 == 0) then syncMagnetUi()
      if editMode && armToggle.on then { syncEditArmsUi(); syncHoldUi() }
      if videoView || boardView then footprintView.hide() // the Video and Leaderboard views hide floor footprints
      renderer.render(scene, camera)
      placeYoutubeOnWall()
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
          cameraPreset = cameraPreset.toString,
          topDown = topDown,
          leaderShown = leader.root.visible,
          followerShown = follower.root.visible,
          editMode = editMode,
          footprintEdits = footprintEdits.size,
          footprintUnsaved = unsavedFigures.size,
          handHold = HandHoldChoice.value(handHold),
          handHoldDisabled = handHoldSel.disabled,
          travel = TravelChoice.value(travel),
          travelDisabled = travelSel.disabled,
          variant = FigureTree.value(figureVariant),
          variantDisabled = variantSel.disabled,
          pendingVariant = barSwitch.pending.fold("")(p => FigureTree.value(p.variant)),
          pendingTravel = barSwitch.pending.fold("")(p => TravelChoice.value(p.travel)),
          leftPlane = displayedHolds.flatMap(_.plane(Hand.Left)).fold(AutoValue)(_.toString),
          rightPlane = displayedHolds.flatMap(_.plane(Hand.Right)).fold(AutoValue)(_.toString),
          capture = captureStatus(),
          smplxDsl = smplxDsl.status,
          smplxClothed = smplxClothedStage.status,
          activeFigure = activeFigureName,
          captureTake = capture.take.id,
          youtube = youtubeBackground.status,
          studioBar = studioBarStatus(),
          figureMenu = js.Dynamic.literal(value = figureMenu.value,
            options = js.Array(figureMenu.options.toSeq.map(_.asInstanceOf[html.Option].value)*),
            disabled = figureMenu.disabled))
    }
