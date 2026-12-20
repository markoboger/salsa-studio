package salsa.engine

/** Variant B ("Bar Strip with Range Bracket") bar selection in the bottom Steps bar, before the counts 1-8:
  * a "Bar" label followed by a compact dark rounded strip holding one chip per bar (1..N) wrapped by a draggable
  * gold range bracket [from..to] with left/right handles and a separate current-bar playhead ring.
  *
  * Rules:
  *  - Default selected range is the full clip (1..N) so the gold bracket spans all bars by default.
  *  - Dragging the left handle moves from within [1..to]; dragging the right handle moves to within [from..N].
  *  - Tapping a bar chip b immediately jumps playback to bar b (count 1 of bar b); if b lies outside
  *    [from..to], the range expands to include b so playback stays inside the active loop range.
  *  - Double-clicking resets the range to full clip (1..N).
  *  - Single-bar figures (N == 1) have range (1..1) and no draggable handles.
  */
object BarButton:
  val VideoSteps: Set[String] = Set("BasicStep", "Crossbody Lead", "Spot Turn", "She Goes, He Goes, She Goes")
  val CountsPerBar: Int       = 8

  /** A contiguous, 1-based selected bar range [from..to] with 1 <= from <= to <= bars. */
  final case class Range(from: Int, to: Int):
    def contains(b: Int): Boolean      = b >= from && b <= to
    def isFullClip(bars: Int): Boolean = from == 1 && to >= math.max(1, bars)
    def countRange: (Int, Int)         = ((from - 1) * CountsPerBar + 1, to * CountsPerBar)
    def label: String                  = s"$from-$to"

  /** Outcome of tapping a bar chip: the (possibly expanded) range and the target bar to jump to. */
  final case class TapResult(range: Range, seekBar: Int)

  def hasVideo(step: String): Boolean = VideoSteps.contains(step)

  /** Bars shown for a step: steps without a video have only one bar. */
  def bars(step: String, clipBars: Int): Int = if hasVideo(step) then math.max(1, clipBars) else 1

  /** Whether draggable start/end handles are shown (hidden for single-bar figures). */
  def showHandles(bars: Int): Boolean = bars > 1

  /** Clamps a range to valid 1..bars bounds with from <= to. */
  def clamp(r: Range, bars: Int): Range =
    val n = math.max(1, bars)
    val f = math.max(1, math.min(r.from, n))
    val t = math.max(f, math.min(r.to, n))
    Range(f, t)

  /** Default selection: full clip (1..bars). */
  def defaultRange(step: String, clipBars: Int = 1): Range =
    Range(1, bars(step, clipBars))

  def contains(r: Range, b: Int): Boolean = r.contains(b)

  /** Selection after dragging the left (start) handle to bar target: clamped to [1..current.to]. */
  def dragStart(r: Range, target: Int, bars: Int): Range =
    val c = clamp(r, bars)
    val f = math.max(1, math.min(target, c.to))
    Range(f, c.to)

  /** Selection after dragging the right (end) handle to bar target: clamped to [current.from..bars]. */
  def dragEnd(r: Range, target: Int, bars: Int): Range =
    val c = clamp(r, bars)
    val n = math.max(1, bars)
    val t = math.max(c.from, math.min(target, n))
    Range(c.from, t)

  /** Keyboard adjustment on the start handle (delta = -1 or +1). */
  def stepStart(r: Range, delta: Int, bars: Int): Range =
    val c = clamp(r, bars)
    dragStart(c, c.from + delta, bars)

  /** Keyboard adjustment on the end handle (delta = -1 or +1). */
  def stepEnd(r: Range, delta: Int, bars: Int): Range =
    val c = clamp(r, bars)
    dragEnd(c, c.to + delta, bars)

  /** Tapping bar chip b: jumps to bar b. If b is outside [from..to], expands the range to include b. */
  def tap(r: Range, b: Int, bars: Int): TapResult =
    val n = math.max(1, bars)
    val c = clamp(r, n)
    val k = math.max(1, math.min(b, n))
    val next =
      if k < c.from then Range(k, c.to)
      else if k > c.to then Range(c.from, k)
      else c
    TapResult(next, k)

  /** Resets the range to the full clip (1..bars). */
  def fullClip(bars: Int): Range = Range(1, math.max(1, bars))

  /** Maps a pointer X coordinate relative to the bar strip left edge into a 1-based bar index [1..bars]. */
  def barAtX(x: Double, stripWidth: Double, bars: Int): Int =
    val n = math.max(1, bars)
    if stripWidth <= 0.0 then 1
    else
      val idx = math.floor((x / stripWidth) * n).toInt + 1
      math.max(1, math.min(idx, n))

  /** Relative beat (0.0 = start of range.from) for count 1 of bar b inside r. */
  def beatOfBar(r: Range, b: Int): Double =
    val k = math.max(r.from, math.min(b, r.to))
    (k - r.from) * CountsPerBar.toDouble

  /** Re-anchors a relative playback beat when the selected range changes from oldRange to newRange.
    * If the currently playing bar stays inside newRange, preserves the exact bar and intra-bar offset;
    * otherwise clamps to count 1 of newRange.from (if before) or newRange.to (if after).
    */
  def reanchorBeat(oldRange: Range, newRange: Range, relativeBeat: Double, looped: Boolean): Double =
    val oldLen = (oldRange.to - oldRange.from + 1) * CountsPerBar.toDouble
    val pos =
      if oldLen <= 0.0 || relativeBeat < 0.0 then 0.0
      else if looped then ((relativeBeat % oldLen) + oldLen) % oldLen
      else math.max(0.0, math.min(oldLen - 1e-6, relativeBeat))
    val absBeat = (oldRange.from - 1) * CountsPerBar.toDouble + pos
    val curBar  = math.floor(absBeat / CountsPerBar.toDouble).toInt + 1
    val intra   = absBeat - (curBar - 1) * CountsPerBar.toDouble
    if curBar < newRange.from then 0.0
    else if curBar > newRange.to then (newRange.to - newRange.from) * CountsPerBar.toDouble
    else (curBar - newRange.from) * CountsPerBar.toDouble + intra

  /** The clip counts (first, last) played for a selection, or None when it covers the full clip. */
  def counts(r: Range, totalBars: Int): Option[(Int, Int)] =
    val c = clamp(r, totalBars)
    if c.isFullClip(totalBars) then None else Some(c.countRange)

  /** The bar range covering a clip count range [first..last]. */
  def rangeOfCounts(first: Int, last: Int, totalBars: Int): Range =
    val n = math.max(1, totalBars)
    val s = ((math.max(1, first) - 1) / CountsPerBar) + 1
    val e = ((math.max(first, last) - 1) / CountsPerBar) + 1
    clamp(Range(s, e), n)
