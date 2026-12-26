package salsa.dsl

/** Where a motion capture clip comes from. id: the short name used in the viewer's query string (clip=...). */
enum CaptureSource(val id: String, val description: String):
  /** MediaPipe landmarks of the video lifted onto 14-bone dummies (stand-in until GVHMR was available). */
  case StandIn extends CaptureSource("standin", "MediaPipe stand-in dummies")
  /** RGB MoCap GVHMR reconstruction (SMPL-X), one 52-bone rig per dancer in the shared world of the video camera. */
  case Gvhmr extends CaptureSource("gvhmr", "RGB MoCap GVHMR (SMPL-X)")
  /** The GVHMR motion retargeted onto the SMPL-X Neutral body model (skinned mesh). */
  case Smplx extends CaptureSource("smplx", "GVHMR on SMPL-X Neutral body")
  /** The GVHMR motion retargeted onto the AMASS SMPL-H Neutral body model (skinned mesh). */
  case Smplh extends CaptureSource("smplh", "GVHMR on AMASS SMPL-H Neutral body")
  /** The GVHMR motion on the clothed SMPL-X Neutral bodies (leader: shirt, pants, shoes; follower: dress, shoes). */
  case SmplxClothed extends CaptureSource("smplx-clothed", "GVHMR on the clothed SMPL-X Neutral body")
  /** FlowHMR SMPL-H reconstruction on the clothed SMPL-X Neutral bodies (with animated fingers & Foot Lock). */
  case FlowHmrClothed extends CaptureSource("flowhmr-clothed", "FlowHMR on the clothed SMPL-X Neutral body (with fingers)")
  /** FlowHMR SMPL-H reconstruction on the AMASS SMPL-H Neutral body (with animated fingers & Foot Lock). */
  case FlowHmrSmplh extends CaptureSource("flowhmr-smplh", "FlowHMR on AMASS SMPL-H Neutral body (with fingers)")
  /** PromptHMR SMPL-X reconstruction on the clothed SMPL-X Neutral bodies (with dance heels). */
  case PromptHmrClothed extends CaptureSource("prompthmr-clothed", "PromptHMR on the clothed SMPL-X Neutral body")

object CaptureSource:
  def byId(id: String): Option[CaptureSource] = values.find(_.id.equalsIgnoreCase(id.trim))

/** A motion capture clip: an animated asset (GLB with one animation per dancer) recorded from a video.
  *
  * asset: path of the GLB relative to the web root. leaderAnimation / followerAnimation: the names of the dancers'
  * animations in the asset. durationSeconds: the length of the captured motion (time of the last frame). fps: frames per
  * second of the capture (video frames). source: how the clip was captured.
  */
final case class MotionClip(
    name: String,
    asset: String,
    durationSeconds: Double,
    leaderAnimation: String = "LeaderCapture",
    followerAnimation: String = "FollowerCapture",
    fps: Double = 30.0,
    source: CaptureSource = CaptureSource.StandIn
):
  require(durationSeconds > 0, s"clip '${name}' needs a positive duration")
  require(fps > 0, s"clip '${name}' needs a positive frame rate")

  /** The name of the animation that moves this dancer. */
  def animationOf(dancer: Dancer): String = if dancer == Dancer.Leader then leaderAnimation else followerAnimation

  /** Number of captured frames (frame 0 at time 0, the last one at durationSeconds). */
  def frames: Int = math.round(durationSeconds * fps).toInt + 1

  /** The captured frame shown at a clip time (clamped to the clip). */
  def frameAt(clipTime: Double): Int = math.max(0, math.min(frames - 1, math.round(clipTime * fps).toInt))

/** Where the counts of a figure lie in a captured clip.
  *
  * firstCountAt: clip time (s) of count 1. secondsPerCount: the dancers' tempo in the video (60 / bpm). counts: how many
  * counts of the clip are bound (the figure's counts). Count positions outside 0..counts wrap, so the captured bar loops.
  */
final case class CaptureBinding(clip: MotionClip, firstCountAt: Double, secondsPerCount: Double, counts: Int):
  require(secondsPerCount > 0, "secondsPerCount must be positive")
  require(counts > 0, "a binding needs at least one count")
  require(firstCountAt >= 0, "count 1 cannot lie before the clip start")
  require(
    firstCountAt + counts * secondsPerCount <= clip.durationSeconds + 1e-9,
    s"${counts} counts from ${firstCountAt}s at ${secondsPerCount}s per count do not fit into '${clip.name}' (${clip.durationSeconds}s)"
  )

  /** The tempo of the dancers in the video. */
  def sourceBpm: Double = 60.0 / secondsPerCount

  /** Clip time (s) of a count position: 0.0 is count 1, 1.0 count 2, ...; wraps after the bound counts. */
  def clipTimeAt(countPosition: Double): Double =
    val wrapped = ((countPosition % counts) + counts) % counts
    firstCountAt + wrapped * secondsPerCount

  /** The clip time of a 1-based count (1 = the first bound count). */
  def clipTimeOfCount(count: Int): Double = clipTimeAt((count - 1).toDouble)

  /** The binding shifted by whole counts in the clip (e.g. to start the loop on another bar of the video). */
  def shiftedBy(countsLater: Int): CaptureBinding = copy(firstCountAt = firstCountAt + countsLater * secondsPerCount)

  /** How many whole bars of this binding's length the clip holds from count 1 on. */
  def barsInClip: Int = math.floor((clip.durationSeconds - firstCountAt + 1e-9) / (counts * secondsPerCount)).toInt

  /** The same timing on another clip of the same video (e.g. switching the stand-in for the GVHMR capture). */
  def onClip(other: MotionClip): CaptureBinding = copy(clip = other)

object CaptureBinding:
  /** A binding from the dancers' tempo (bpm) in the video. */
  def atTempo(clip: MotionClip, firstCountAt: Double, sourceBpm: Double, counts: Int): CaptureBinding =
    require(sourceBpm > 0, "sourceBpm must be positive")
    CaptureBinding(clip, firstCountAt, 60.0 / sourceBpm, counts)

/** A range of counts of a figure, 1-based and inclusive: CountRange(5, 8) are the counts 5, 6, 7, 8. */
final case class CountRange(first: Int, last: Int):
  require(first >= 1, "counts start at 1")
  require(last >= first, s"count range ${first}-${last} is empty")
  def length: Int                   = last - first + 1
  def contains(count: Int): Boolean = count >= first && count <= last

/** How a captured figure is played.
  *
  * countRange: only these counts of the figure (None: all). loop: repeat the range, otherwise play it once and hold its
  * last pose. mirrored: show the dancers mirrored left/right. phaseOffset: start that many counts into the range.
  */
final case class CaptureControls(
    countRange: Option[CountRange] = None,
    loop: Boolean = true,
    mirrored: Boolean = false,
    phaseOffset: Double = 0.0
)

/** A figure whose dancers are shown with captured motion: the figure gives counts, name and timing; the clip gives the
  * bodies. The figure itself is unchanged, so its footwork, validation and timeline stay as written in the DSL.
  */
final case class CapturedFigure(figure: Figure, binding: CaptureBinding, controls: CaptureControls = CaptureControls()):
  require(
    binding.counts == figure.counts,
    s"binding of ${binding.counts} counts does not match '${figure.name}' (${figure.counts} counts)"
  )
  /** Total whole counts covered by the clip from count 1 on (barsInClip * figure.counts, at least figure.counts). */
  def totalCounts: Int = math.max(figure.counts, binding.barsInClip * figure.counts)

  controls.countRange.foreach(r =>
    require(r.last <= totalCounts, s"counts ${r.first}-${r.last} are outside '${figure.name}' (${totalCounts} clip counts)")
  )
  def name: String     = s"${figure.name} (captured: ${binding.clip.name})"
  def counts: Int      = figure.counts
  def clip: MotionClip = binding.clip

  /** The counts of the figure that are played. */
  def playedCounts: CountRange = controls.countRange.getOrElse(CountRange(1, counts))

  /** Position (in counts, 0.0 = first played count) inside the played range for a playback position. */
  def rangePositionAt(position: Double): Double =
    val n = playedCounts.length.toDouble
    val p = position + controls.phaseOffset
    // a looping capture never plays before its first count: a slightly negative position (the latency-compensated
    // picture clock right after Play starts) holds the first count instead of wrapping to the end of the range
    if controls.loop then (if p < 0.0 then 0.0 else p % n) else math.max(0.0, math.min(n, p))

  /** The clip time to show at a playback position (0.0 = the first played count, 1.0 the next one, ...). */
  def clipTimeAt(position: Double): Double =
    binding.firstCountAt + (playedCounts.first - 1 + rangePositionAt(position)) * binding.secondsPerCount

  /** The 1-based count (1..figure.counts) of the figure being danced at a playback position. */
  def countAt(position: Double): Int =
    val r   = playedCounts
    val abs = math.min(r.last, r.first + math.floor(rangePositionAt(position) + 1e-9).toInt)
    ((abs - 1) % counts) + 1

  /** Whether a playback that does not loop has reached the end of its range. */
  def isFinishedAt(position: Double): Boolean = !controls.loop && position + controls.phaseOffset >= playedCounts.length

  // DSL syntax for the controls
  def onCounts(first: Int, last: Int): CapturedFigure = copy(controls = controls.copy(countRange = Some(CountRange(first, last))))
  def allCounts: CapturedFigure                       = copy(controls = controls.copy(countRange = None))
  def once: CapturedFigure                            = copy(controls = controls.copy(loop = false))
  def looped: CapturedFigure                          = copy(controls = controls.copy(loop = true))
  def mirrored: CapturedFigure                        = copy(controls = controls.copy(mirrored = !controls.mirrored))
  def phaseShifted(counts: Double): CapturedFigure    = copy(controls = controls.copy(phaseOffset = counts))

  /** The same counts on bar n (1-based) of the clip: bar 2 starts one figure length after count 1. */
  def onBar(n: Int): CapturedFigure =
    require(n >= 1, "bars start at 1")
    copy(binding = binding.shiftedBy((n - 1) * counts))

  /** The same figure, timing and controls on another clip of the same video (stand-in <-> GVHMR). */
  def withClip(other: MotionClip): CapturedFigure = copy(binding = binding.onClip(other))

/** DSL syntax: BasicStep.figure(Closed).capturedFrom(clip, firstCountAt = 1.2, secondsPerCount = 0.43). */
extension (figure: Figure)
  def capturedFrom(clip: MotionClip, firstCountAt: Double, secondsPerCount: Double): CapturedFigure =
    CapturedFigure(figure, CaptureBinding(clip, firstCountAt, secondsPerCount, figure.counts))
