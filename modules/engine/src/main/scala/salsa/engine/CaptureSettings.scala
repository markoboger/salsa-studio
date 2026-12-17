package salsa.engine

import salsa.dsl.{CaptureSource, CapturedFigure}

/** The bodies the studio shows: the procedural mannequins (the default) or one of the motion-capture GLBs. */
enum BodyModel(val id: String, val label: String, val source: Option[CaptureSource]):
  /** The procedural mannequins driven by the DSL timeline (TimelinePlayer). */
  case Mannequin extends BodyModel("mannequin", "Mannequin", None)
  /** The procedural DSL figures retargeted onto the SMPL-X Neutral body (SmplxRetarget), driven by the DSL timeline. */
  case SmplxDsl extends BodyModel("smplx-dsl", "SMPL-X Neutral (DSL)", None)
  /** The procedural DSL figures on the clothed SMPL-X Neutral bodies (leader: white shirt, black pants and shoes;
    * follower: red dress), same 55-bone skeleton and retargeting (SmplxRetarget), the GLB's own materials.
    */
  case SmplxClothed extends BodyModel("smplx-clothed", "SMPL-X Neutral (Clothed)", None)
  /** The real GVHMR reconstruction on 52-bone rigs. */
  case Gvhmr extends BodyModel("gvhmr", "GVHMR 52-bone", Some(CaptureSource.Gvhmr))
  /** The MediaPipe stand-in dummies. */
  case StandIn extends BodyModel("standin", "Stand-in", Some(CaptureSource.StandIn))
  /** The GVHMR motion on the SMPL-X Neutral body. */
  case Smplx extends BodyModel("smplx", "SMPL-X Neutral (Capture)", Some(CaptureSource.Smplx))
  /** The GVHMR motion on the AMASS SMPL-H Neutral body. */
  /** The GVHMR motion on the clothed SMPL-X Neutral bodies (their own PBR materials). */
  case SmplxClothedCapture extends BodyModel("smplx-clothed-capture", "SMPL-X Neutral (Clothed, Capture)", Some(CaptureSource.SmplxClothed))
  case Smplh extends BodyModel("smplh", "AMASS SMPL-H Neutral (Capture)", Some(CaptureSource.Smplh))

  /** A capture model (a GLB) rather than the mannequins. */
  def isCapture: Boolean = source.isDefined

  /** The DSL figures drive the bodies (the mannequins or a retargeted body model), on the studio's own transport. */
  def isProcedural: Boolean = !isCapture

  /** The procedural mannequins are drawn (only in Mannequin mode). */
  def showsMannequins: Boolean = this == Mannequin

  /** The video wall starts switched on with this model: the capture models and the clothed SMPL-X dancers. */
  def videoWallByDefault: Boolean = isCapture || this == SmplxClothed

  /** The DSL figures retargeted onto an SMPL-X body (SmplxRetarget). */
  def isSmplxDsl: Boolean = this == SmplxDsl || this == SmplxClothed

/** The captured takes: the Basic Step (every capture model) and the Crossbody Lead (SMPL-X Neutral, plain and clothed). */
enum CaptureTake(val id: String, val label: String):
  case BasicStep extends CaptureTake("basic", "BasicStep")
  case CrossbodyLead extends CaptureTake("crossbody-lead", "Crossbody Lead")

  /** The take exists on this body model. */
  def availableOn(m: BodyModel): Boolean =
    this == BasicStep || m == BodyModel.Smplx || m == BodyModel.SmplxClothedCapture

object CaptureTake:
  def parse(s: String): Option[CaptureTake] = values.find(t => t.id.equalsIgnoreCase(s.trim) || t.label.equalsIgnoreCase(s.trim))
  /** The capture model a take is shown on, coming from model m: the plain SMPL-X capture stays, anything else goes to
    * the clothed SMPL-X capture.
    */
  def modelFor(t: CaptureTake, m: BodyModel): BodyModel =
    if t.availableOn(m) && m.isCapture then m else BodyModel.SmplxClothedCapture

object BodyModel:
  val Default: BodyModel = Mannequin
  def parse(id: String): Option[BodyModel] = values.find(_.id.equalsIgnoreCase(id.trim))
  def ofSource(source: CaptureSource): BodyModel = values.find(_.source.contains(source)).getOrElse(Gvhmr)

/** The capture choices of the main viewer: which body model and how its captured figure is played (count range, bar,
  * once or looped, mirrored, phase). The defaults are the plain mannequins, so nothing changes until a capture model
  * is chosen. Values are normalized (counts 1..8 with from <= to, bar >= 1, phase in [0, 8)), so any stored or typed
  * combination applies without exceptions.
  */
final case class CaptureSettings(
    model: BodyModel = BodyModel.Mannequin,
    from: Int = 1,
    to: Int = CaptureSettings.Counts,
    bar: Int = 1,
    once: Boolean = false,
    mirrored: Boolean = false,
    phase: Double = 0.0,
    /** The capture's source video on a wall behind the dancers: None = the model's default (videoWallByDefault),
      * Some = switched on or off by hand (reset when the body model changes).
      */
    videoWallChoice: Option[Boolean] = None,
    /** The source video's own audio (the music of the take) plays with the video wall; off = muted. */
    videoAudio: Boolean = true,
    /** The captured take a capture model plays (procedural models: always the Basic Step). */
    take: CaptureTake = CaptureTake.BasicStep
):
  /** A capture model is shown (the GLB replaces the mannequins). */
  def active: Boolean = model.isCapture

  /** The whole 8-count is played. */
  def allCounts: Boolean = from == 1 && to == CaptureSettings.Counts

  def withModel(m: BodyModel): CaptureSettings =
    if m == model then this
    else copy(model = m, videoWallChoice = None, take = if m.isCapture && take.availableOn(m) then take else CaptureTake.BasicStep)

  /** Plays a take: the model switches when it lacks the take (CaptureTake.modelFor). */
  def withTake(t: CaptureTake): CaptureSettings =
    val m = if t == CaptureTake.BasicStep then model else CaptureTake.modelFor(t, model)
    withModel(m).copy(take = if m.isCapture && t.availableOn(m) then t else CaptureTake.BasicStep)
  def withRange(first: Int, last: Int): CaptureSettings = CaptureSettings.normalized(copy(from = first, to = last))
  def onBar(n: Int): CaptureSettings = CaptureSettings.normalized(copy(bar = n))
  def withOnce(o: Boolean): CaptureSettings = copy(once = o)
  def withMirrored(m: Boolean): CaptureSettings = copy(mirrored = m)
  def withPhase(p: Double): CaptureSettings = CaptureSettings.normalized(copy(phase = p))
  def withVideoWall(on: Boolean): CaptureSettings =
    copy(videoWallChoice = if on == model.videoWallByDefault then None else Some(on))

  def withVideoAudio(on: Boolean): CaptureSettings = copy(videoAudio = on)

  /** The video wall is switched on (by hand, or by the model's default). */
  def videoWall: Boolean = videoWallChoice.getOrElse(model.videoWallByDefault)

  /** The video wall is shown: with every body model, when switched on (capture models: on the capture clock; the
    * procedural models: on the GVHMR beat schedule of the DSL beat, VideoWallTiming.beatClipTime).
    */
  def showsVideoWall: Boolean = videoWall

  /** The base capture with these controls: bar (clamped to the bars the clip holds), count range, once/looped,
    * mirrored and phase. The base's own controls are replaced, its beat calibration is kept.
    */
  def applyTo(base: CapturedFigure): CapturedFigure =
    val n      = base.counts
    val first  = math.max(1, math.min(from, n))
    val last   = math.max(first, math.min(to, n))
    val bars   = math.max(1, base.binding.barsInClip)
    val plain  = base.copy(controls = salsa.dsl.CaptureControls())
    val onBar  = plain.onBar(math.max(1, math.min(bar, bars)))
    val ranged = if first == 1 && last == n then onBar else onBar.onCounts(first, last)
    val played = if once then ranged.once else ranged
    val mirror = if mirrored then played.mirrored else played
    mirror.phaseShifted(phase)

object CaptureSettings:
  val Counts: Int = 8
  val Default: CaptureSettings = CaptureSettings()

  /** The tempo the studio switches to when a capture model is entered from the mannequins (practice baseline). */
  val EntryBpm: Double = 138.0

  /** The tempo after a model change: entering capture from the mannequins starts at EntryBpm; switching between
    * capture models or back to the mannequins keeps the current tempo.
    */
  def bpmAfterModelChange(bpm: Double, from: BodyModel, to: BodyModel): Double =
    if !from.isCapture && to.isCapture then Tempo.clamp(EntryBpm) else bpm

  /** The count-range presets of the switcher (label, from, to). */
  val RangePresets: List[(String, Int, Int)] = List(("1-8", 1, 8), ("1-4", 1, 4), ("5-8", 5, 8))

  /** The preset label of a range, or "custom" for any other from/to. */
  def rangeLabel(s: CaptureSettings): String =
    RangePresets.collectFirst { case (l, f, t) if f == s.from && t == s.to => l }.getOrElse("custom")

  def normalized(s: CaptureSettings): CaptureSettings =
    val from  = math.max(1, math.min(s.from, Counts))
    val to    = math.max(from, math.min(s.to, Counts))
    val phase = if s.phase.isNaN || s.phase.isInfinite then 0.0 else ((s.phase % Counts) + Counts) % Counts
    s.copy(from = from, to = to, bar = math.max(1, s.bar), phase = phase)

  /** Bar (1-based) of the clip a clip time falls in, measured on the uncontrolled base capture. */
  def barAt(base: CapturedFigure, clipTime: Double): Int =
    val b = base.binding
    math.max(1, math.floor((clipTime - b.firstCountAt + 1e-6) / (b.counts * b.secondsPerCount)).toInt + 1)

  /** The PlaybackState keys of non-default settings (absent keys mean the defaults, so old states stay valid). */
  def encodeParts(s: CaptureSettings): List[String] =
    List(
      Option.when(s.model != Default.model)(s"cm=${s.model.id}"),
      Option.when(s.from != Default.from)(s"cf=${s.from}"),
      Option.when(s.to != Default.to)(s"ct=${s.to}"),
      Option.when(s.bar != Default.bar)(s"cb=${s.bar}"),
      Option.when(s.once)("co=1"),
      Option.when(s.mirrored)("cx=1"),
      Option.when(s.phase != Default.phase)(s"cp=${s.phase}"),
      s.videoWallChoice.map(on => if on then "cv=1" else "cv=0"),
      Option.when(!s.videoAudio)("ca=0"),
      Option.when(s.take != CaptureTake.BasicStep)(s"ck=${s.take.id}")
    ).flatten

  /** Lenient decoding of the keys written by encodeParts: unknown or broken values fall back to the defaults. */
  def decodeParts(kv: Map[String, String]): CaptureSettings =
    def int(k: String, d: Int) = kv.get(k).flatMap(_.toIntOption).getOrElse(d)
    normalized(CaptureSettings(
      model = kv.get("cm").flatMap(BodyModel.parse).getOrElse(Default.model),
      from = int("cf", Default.from),
      to = int("ct", Default.to),
      bar = int("cb", Default.bar),
      once = kv.get("co").contains("1"),
      mirrored = kv.get("cx").contains("1"),
      phase = kv.get("cp").flatMap(_.toDoubleOption).getOrElse(Default.phase),
      videoWallChoice = kv.get("cv").collect { case "1" => true; case "0" => false },
      videoAudio = !kv.get("ca").contains("0")
    )) match
      case s => kv.get("ck").flatMap(CaptureTake.parse).filter(_.availableOn(s.model) && s.model.isCapture).fold(s)(t => s.copy(take = t))
