package salsa.engine

/** The bar selection in the bottom step bar, before the counts 1-8 (migrated from the "Bar" dropdown of the video /
  * capture bar): a "Bar" label followed by one toggle button per bar of the clip (1..4 for a 4-bar clip).
  *
  * The selected bars always form one contiguous range [start..end]:
  *  - no bar selected: the whole clip plays (the full-clip default);
  *  - with nothing selected, clicking bar b selects [b..b] (that bar's 8 counts, e.g. bar 2 = counts 9..16);
  *  - clicking a bar outside [start..end] extends the range to include it ([1..1] + 3 -> [1..3]);
  *  - clicking the only selected bar (start == end == b) clears the selection (whole clip again);
  *  - clicking a boundary of a wider range removes that boundary ([1..3] + 3 -> [1..2], [1..3] + 1 -> [2..3]);
  *  - clicking an interior bar b shrinks the range to [start..b] ([1..4] + 2 -> [1..2]).
  * Default: nothing selected for steps that have a video (BasicStep, Crossbody Lead); steps without a video have only
  * one bar.
  */
object BarButton:
  val VideoSteps: Set[String] = Set("BasicStep", "Crossbody Lead")

  type Range = Option[(Int, Int)]

  def hasVideo(step: String): Boolean = VideoSteps.contains(step)

  /** Bars shown for a step: steps without a video have only one bar. */
  def bars(step: String, clipBars: Int): Int = if hasVideo(step) then math.max(1, clipBars) else 1

  /** Default selection of a step: none for video steps; the single bar for steps without a video. */
  def defaultRange(step: String): Range = if hasVideo(step) then None else Some((1, 1))

  def contains(r: Range, b: Int): Boolean = r.exists((s, e) => b >= s && b <= e)

  /** Selection after clicking bar b. */
  def click(r: Range, b: Int, bars: Int): Range =
    val n = math.max(1, bars)
    val k = math.max(1, math.min(b, n))
    r match
      case None => Some((k, k))
      case Some((s, e)) =>
        if k < s then Some((k, e))
        else if k > e then Some((s, k))
        else if s == e then None
        else if k == s then Some((s + 1, e))
        else if k == e then Some((s, e - 1))
        else Some((s, k))

  /** The clip counts (first, last) played for a selection; None = the whole clip. */
  def counts(r: Range): Option[(Int, Int)] = r.map((s, e) => ((s - 1) * 8 + 1, e * 8))

  /** The selection matching a clip count range, if it covers whole bars; None otherwise. */
  def rangeOfCounts(first: Int, last: Int, totalBars: Int): Range =
    if (first - 1) % 8 == 0 && last % 8 == 0 && first <= last then
      val s = (first - 1) / 8 + 1
      val e = last / 8
      if s == 1 && e >= totalBars then None else Some((s, e))
    else None
