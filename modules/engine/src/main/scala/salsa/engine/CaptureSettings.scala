package salsa.engine

import salsa.dsl.{CaptureSource, CapturedFigure}

/** The bodies the studio shows: Mannequin, SMPL-X Neutral (Clothed), FlowHMR (Clothed, Capture), or PromptHMR (Clothed, Capture) (the default). */
enum BodyModel(val id: String, val label: String, val source: Option[CaptureSource]):
  /** The procedural mannequins driven by the DSL timeline (TimelinePlayer). */
  case Mannequin extends BodyModel("mannequin", "Mannequin", None)
  /** The procedural DSL figures on the clothed SMPL-X Neutral bodies (leader: white shirt, black pants and shoes;
    * follower: red dress), same 55-bone skeleton and retargeting (SmplxRetarget), the GLB's own materials.
    */
  case SmplxClothed extends BodyModel("smplx-clothed", "SMPL-X Neutral (Clothed)", None)
  /** The FlowHMR reconstruction on the clothed SMPL-X Neutral bodies (with animated fingers, Foot Lock & dance heels). */
  case FlowHmrClothedCapture extends BodyModel("flowhmr-clothed", "FlowHMR (Clothed, Capture)", Some(CaptureSource.FlowHmrClothed))
  /** The PromptHMR reconstruction on the clothed SMPL-X Neutral bodies (with dance heels), for the six Library of Dance takes. */
  case PromptHmrClothedCapture extends BodyModel("prompthmr-clothed", "PromptHMR (Clothed, Capture)", Some(CaptureSource.PromptHmrClothed))

  /** A capture model (a GLB) rather than the mannequins. */
  def isCapture: Boolean = source.isDefined

  /** The DSL figures drive the bodies (the mannequins or a retargeted body model), on the studio's own transport. */
  def isProcedural: Boolean = !isCapture

  /** The procedural mannequins are drawn (only in Mannequin mode). */
  def showsMannequins: Boolean = this == Mannequin

  /** The video wall starts switched on with this model: the capture models and the clothed SMPL-X dancers. */
  def videoWallByDefault: Boolean = isCapture || this == SmplxClothed

  /** The DSL figures retargeted onto an SMPL-X body (SmplxRetarget). */
  def isSmplxDsl: Boolean = this == SmplxClothed

/** The captured takes: the Basic Step (every capture model) and the capture-only figures (SMPL-X Neutral, plain and clothed). */
enum CaptureTake(val id: String, val label: String, val author: String = "Library of Dance"):
  case BasicStep extends CaptureTake("basic", "BasicStep", "Library of Dance")
  case CrossbodyLead extends CaptureTake("crossbody-lead", "Crossbody Lead", "Library of Dance")
  case SpotTurn extends CaptureTake("spot-turn", "Spot Turn", "Library of Dance")
  case SheGoes extends CaptureTake("she-goes", "She Goes, He Goes, She Goes", "Library of Dance")
  case BehindTheBackSpotTurn extends CaptureTake("behind-the-back-spot-turn", "Behind-the-Back Hand Change, Spot Turn", "Library of Dance")
  case InsideTurn extends CaptureTake("inside-turn", "Inside Turn", "Library of Dance")

  /** Author-prefixed label for the Video menu bar so figures can be categorized by dance couple / publisher. */
  def displayLabel: String = s"$author \u2014 $label" 

  /** True for figures that exist only as captured SMPL-X takes (not as procedural DSL figures). */
  def isCaptureOnly: Boolean = this != BasicStep

  /** The take exists on this body model. */
  def availableOn(m: BodyModel): Boolean =
    this == BasicStep || m == BodyModel.FlowHmrClothedCapture || m == BodyModel.PromptHmrClothedCapture

object CaptureTake:
  /** Video-linked figure names shown in the lower Figure dropdown (excludes non-video DSL figures). */
  val VideoFigureNames: Vector[String] = values.map(_.label).toVector
  /** Distinct authors / publishers of the video-linked figures in display order. */
  val Authors: Vector[String] = values.map(_.author).distinct.toVector
  /** Known training-video authors/publishers (including newly cut training video channels). */
  val TrainingAuthors: Vector[String] = (Authors ++ Vector("Yant y Polina (Poly Na)", "jose lunares 2")).distinct
  /** Takes grouped by author / publisher in declaration order. */
  def byAuthor: Vector[(String, Vector[CaptureTake])] =
    Authors.map(a => a -> values.filter(_.author == a).toVector)
  /** Takes matching an optional author filter (None or empty = all authors). */
  def forAuthor(author: Option[String]): Vector[CaptureTake] =
    author.map(_.trim).filter(_.nonEmpty) match
      case None    => values.toVector
      case Some(a) => values.filter(_.author.equalsIgnoreCase(a)).toVector
  def parse(s: String): Option[CaptureTake] = values.find(t => t.id.equalsIgnoreCase(s.trim) || t.label.equalsIgnoreCase(s.trim))
  /** The capture model a take is shown on, coming from model m: the plain SMPL-X capture stays, anything else goes to
    * the clothed SMPL-X capture.
    */
  def modelFor(t: CaptureTake, m: BodyModel): BodyModel =
    if t.availableOn(m) && m.isCapture then m else BodyModel.PromptHmrClothedCapture

object BodyModel:
  val Default: BodyModel = PromptHmrClothedCapture
  def parse(id: String): Option[BodyModel] = values.find(_.id.equalsIgnoreCase(id.trim))
  def ofSource(source: CaptureSource): BodyModel = values.find(_.source.contains(source)).getOrElse(Default)

/** The capture choices of the main viewer: which body model and how its captured figure is played (count range,
  * once or looped, mirrored, phase). The defaults are the plain mannequins, so nothing changes until a capture model
  * is chosen. Count ranges are 1-based absolute clip counts (1..totalCounts, where totalCounts = bars * 8); when no
  * explicit range is chosen the full clip (1..totalCounts) is played. Values are normalized (from >= 1, to >= from,
  * phase in [0, 8)), and clamped to the active clip on apply, so any stored or typed combination applies without
  * exceptions.
  */
final case class CaptureSettings(
    model: BodyModel = BodyModel.Default,
    /** Explicit 1-based start count in the clip; None defaults to the full clip (1..totalCounts). */
    fromChoice: Option[Int] = None,
    /** Explicit 1-based end count in the clip; None defaults to the full clip (1..totalCounts). */
    toChoice: Option[Int] = None,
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

  /** The effective 1-based absolute clip count range (first, last) for a clip with the given number of whole bars. */
  def effectiveRange(bars: Int): (Int, Int) =
    val total = CaptureSettings.totalCounts(bars)
    (fromChoice, toChoice) match
      case (None, None) => (1, total)
      case (fc, tc) =>
        val f0 = math.max(1, fc.getOrElse(1))
        val t0 = math.max(f0, tc.getOrElse(total))
        if f0 > total && (f0 - 1) / CaptureSettings.Counts == (t0 - 1) / CaptureSettings.Counts then
          val localF       = ((f0 - 1) % CaptureSettings.Counts) + 1
          val localT       = ((t0 - 1) % CaptureSettings.Counts) + 1
          val lastBarStart = (math.max(1, bars) - 1) * CaptureSettings.Counts
          (lastBarStart + localF, lastBarStart + localT)
        else
          val first = math.max(1, math.min(f0, total))
          val last  = math.max(first, math.min(t0, total))
          (first, last)

  def effectiveFrom(bars: Int): Int = effectiveRange(bars)._1
  def effectiveTo(bars: Int): Int   = effectiveRange(bars)._2

  /** The 1-based bar where the effective range starts. */
  def effectiveBar(bars: Int): Int           = ((effectiveFrom(bars) - 1) / CaptureSettings.Counts) + 1
  def effectiveBar(base: CapturedFigure): Int = effectiveBar(base.binding.barsInClip)

  /** Whether the effective range spans the whole clip (1..totalCounts). */
  def isFullClip(bars: Int): Boolean = effectiveRange(bars) == (1, CaptureSettings.totalCounts(bars))

  def withModel(m: BodyModel): CaptureSettings =
    if m == model then this
    else copy(model = m, videoWallChoice = None, take = if m.isCapture && take.availableOn(m) then take else CaptureTake.BasicStep)

  /** Plays a take: the model switches when it lacks the take (CaptureTake.modelFor). */
  def withTake(t: CaptureTake): CaptureSettings =
    val m = if t == CaptureTake.BasicStep then model else CaptureTake.modelFor(t, model)
    withModel(m).copy(take = if m.isCapture && t.availableOn(m) then t else CaptureTake.BasicStep)

  /** Plays the full clip (1..totalCounts). */
  def withFullClip: CaptureSettings = copy(fromChoice = None, toChoice = None)

  /** Plays an explicit 1-based clip count range (first..last). */
  def withRange(first: Int, last: Int): CaptureSettings =
    CaptureSettings.normalized(copy(fromChoice = Some(first), toChoice = Some(last)))

  /** Selects a full 8-count block by its 1-based bar (bar 1 = 1-8, bar 2 = 9-16, bar 3 = 17-24, bar 4 = 25-32). */
  def withEightCountRange(bar: Int): CaptureSettings =
    val b = math.max(1, bar)
    withRange((b - 1) * CaptureSettings.Counts + 1, b * CaptureSettings.Counts)

  /** Moves a single-bar sub-range to bar n, or selects the full 8-count of bar n when on full-clip / multi-bar. */
  def onBar(n: Int): CaptureSettings =
    val b = math.max(1, n)
    (fromChoice, toChoice) match
      case (Some(f), Some(t)) if (f - 1) / CaptureSettings.Counts == (t - 1) / CaptureSettings.Counts =>
        val localF = ((f - 1) % CaptureSettings.Counts) + 1
        val localT = ((t - 1) % CaptureSettings.Counts) + 1
        withRange((b - 1) * CaptureSettings.Counts + localF, (b - 1) * CaptureSettings.Counts + localT)
      case _ => withEightCountRange(b)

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

  /** The base capture with these controls: count range (clamped to the clip's total counts), once/looped, mirrored
    * and phase. The base's own controls are replaced, its beat calibration is kept.
    */
  def applyTo(base: CapturedFigure): CapturedFigure =
    val bars          = math.max(1, base.binding.barsInClip)
    val (first, last) = effectiveRange(bars)
    val plain         = base.copy(controls = salsa.dsl.CaptureControls())
    val ranged        = plain.onCounts(first, last)
    val played        = if once then ranged.once else ranged
    val mirror        = if mirrored then played.mirrored else played
    mirror.phaseShifted(phase)

object CaptureSettings:
  val Counts: Int = 8
  val Default: CaptureSettings = CaptureSettings()

  /** Total whole counts in a clip with the given number of whole 8-count bars. */
  def totalCounts(bars: Int): Int = math.max(1, bars) * Counts

  /** The tempo the studio switches to when a capture model is entered from the mannequins (practice baseline). */
  val EntryBpm: Double = 138.0

  /** The tempo after a model change: entering capture from the mannequins starts at EntryBpm; switching between
    * capture models or back to the mannequins keeps the current tempo.
    */
  def bpmAfterModelChange(bpm: Double, from: BodyModel, to: BodyModel): Double =
    if !from.isCapture && to.isCapture then Tempo.clamp(EntryBpm) else bpm

  /** Range presets of a clip with the given number of whole bars: full-clip preset first (when bars > 1), followed by
    * each 8-count block: (label, firstCount, lastCount), e.g. for 4 bars: ("1-32", 1, 32), ("1-8", 1, 8),
    * ("9-16", 9, 16), ("17-24", 17, 24), ("25-32", 25, 32).
    */
  def rangePresets(bars: Int): List[(String, Int, Int)] =
    val n      = math.max(1, bars)
    val total  = n * Counts
    val blocks = (1 to n).toList.map { b =>
      val first = (b - 1) * Counts + 1
      val last  = b * Counts
      (s"$first-$last", first, last)
    }
    if n > 1 then (s"1-$total", 1, total) :: blocks else blocks

  /** The (firstCount, lastCount) of a range preset label ("1-32", "1-8", "9-16", "17-24", "25-32", ...). */
  def parseRangePreset(label: String, bars: Int): Option[(Int, Int)] =
    rangePresets(bars).collectFirst { case (l, f, t) if l == label => (f, t) }

  /** The preset label matching the settings' effective range for a clip with the given bars, or "custom". */
  def rangeLabel(s: CaptureSettings, bars: Int): String =
    val (f, t) = s.effectiveRange(bars)
    rangePresets(bars).collectFirst { case (l, pf, pt) if pf == f && pt == t => l }.getOrElse("custom")

  def normalized(s: CaptureSettings): CaptureSettings =
    val (fc, tc) = (s.fromChoice, s.toChoice) match
      case (None, None) => (None, None)
      case (Some(f), Some(t)) =>
        val fn = math.max(1, f)
        (Some(fn), Some(math.max(fn, t)))
      case (Some(f), None) => (Some(math.max(1, f)), None)
      case (None, Some(t)) => (Some(1), Some(math.max(1, t)))
    val raw   = if s.phase.isNaN || s.phase.isInfinite then 0.0 else s.phase
    val phase = ((raw % Counts) + Counts) % Counts
    s.copy(fromChoice = fc, toChoice = tc, phase = phase)

  /** Bar (1-based) of the clip a clip time falls in, measured on the uncontrolled base capture. */
  def barAt(base: CapturedFigure, clipTime: Double): Int =
    val b = base.binding
    math.max(1, math.floor((clipTime - b.firstCountAt + 1e-6) / (b.counts * b.secondsPerCount)).toInt + 1)

  /** The PlaybackState keys of non-default settings (absent keys mean the defaults, so old states stay valid). */
  def encodeParts(s: CaptureSettings): List[String] =
    List(
      Option.when(s.model != Default.model)(s"cm=${s.model.id}"),
      s.fromChoice.map(f => s"cf=$f"),
      s.toChoice.map(t => s"ct=$t"),
      Option.when(s.once)("co=1"),
      Option.when(s.mirrored)("cx=1"),
      Option.when(s.phase != Default.phase)(s"cp=${s.phase}"),
      s.videoWallChoice.map(on => if on then "cv=1" else "cv=0"),
      Option.when(!s.videoAudio)("ca=0"),
      Option.when(s.take != CaptureTake.BasicStep)(s"ck=${s.take.id}")
    ).flatten

  /** Lenient decoding of the keys written by encodeParts: unknown or broken values fall back to the defaults. */
  def decodeParts(kv: Map[String, String]): CaptureSettings =
    val cf  = kv.get("cf").flatMap(_.toIntOption)
    val ct  = kv.get("ct").flatMap(_.toIntOption)
    val cb  = kv.get("cb").flatMap(_.toIntOption).map(b => math.max(1, b))
    val (fromChoice, toChoice) = (cf, ct, cb) match
      case (Some(f), Some(t), Some(b)) if f <= Counts && t <= Counts =>
        val off = (b - 1) * Counts
        (Some(off + math.max(1, f)), Some(off + math.max(1, t)))
      case (None, None, Some(b)) =>
        (Some((b - 1) * Counts + 1), Some(b * Counts))
      case (f, t, _) => (f, t)
    normalized(CaptureSettings(
      model = kv.get("cm").flatMap(BodyModel.parse).getOrElse(Default.model),
      fromChoice = fromChoice,
      toChoice = toChoice,
      once = kv.get("co").contains("1"),
      mirrored = kv.get("cx").contains("1"),
      phase = kv.get("cp").flatMap(_.toDoubleOption).getOrElse(Default.phase),
      videoWallChoice = kv.get("cv").collect { case "1" => true; case "0" => false },
      videoAudio = !kv.get("ca").contains("0")
    )) match
      case s => kv.get("ck").flatMap(CaptureTake.parse).filter(_.availableOn(s.model) && s.model.isCapture).fold(s)(t => s.copy(take = t))

  /** Applies an optional URL query string (e.g. "?cm=mannequin" or "?body=smplx-clothed") to capture settings.
    * When cm or body is present, an unknown or removed model id falls back cleanly to BodyModel.Default.
    */
  def withQueryOverride(s: CaptureSettings, search: String): CaptureSettings =
    val raw = search.stripPrefix("?")
    if raw.isEmpty then s
    else
      val params = raw.split("&").flatMap { p =>
        p.split("=", 2) match
          case Array(k, v) if k.nonEmpty => Some(k.trim.toLowerCase -> v.trim)
          case _                         => None
      }.toMap
      params.get("cm").orElse(params.get("body")) match
        case Some(id) => s.withModel(BodyModel.parse(id).getOrElse(BodyModel.Default))
        case None     => s
