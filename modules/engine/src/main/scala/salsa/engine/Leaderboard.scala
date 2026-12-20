package salsa.engine

import salsa.dsl.{Dancer, Foot, FootContact, FootstepRule, Move, Step, Timeline}

/** Where the Leaderboard whiteboard wall stands in the 3D studio: a vertical dry-erase board mounted to the left of the
  * Video Wall (along -videoWall.edge, facing the same normal toward the dancers and default camera), never overlapping
  * the Video Wall even when the video's aspect ratio changes.
  */
final case class LeaderboardLayout(center: Vec3, yaw: Double, width: Double, height: Double):
  /** Unit normal pointing from the whiteboard face toward the studio floor and camera. */
  def normal: Vec3 = Vec3(math.sin(yaw), 0, math.cos(yaw))
  /** Unit vector along the whiteboard's horizontal axis (left-to-right when facing the board). */
  def edge: Vec3 = Vec3(math.cos(yaw), 0, -math.sin(yaw))
  def bottom: Double = center.y - height / 2
  def top: Double    = center.y + height / 2
  def leftEdge: Vec3  = center - edge * (width / 2)
  def rightEdge: Vec3 = center + edge * (width / 2)

object LeaderboardLayout:
  val DefaultWidth: Double   = 3.4
  val DefaultHeight: Double  = 2.2
  val DefaultBottom: Double  = 0.45
  val GapToVideoWall: Double = 0.35

  /** Places the Leaderboard whiteboard cleanly to the left of the given Video Wall, in the same plane and facing the
    * same direction (+z for the default slot-parallel wall).
    */
  def leftOf(
      videoWall: VideoWallLayout,
      width: Double = DefaultWidth,
      height: Double = DefaultHeight,
      bottom: Double = DefaultBottom,
      gap: Double = GapToVideoWall
  ): LeaderboardLayout =
    val shift = videoWall.width / 2 + gap + width / 2
    val c     = videoWall.center - videoWall.edge * shift
    LeaderboardLayout(Vec3(c.x, bottom + height / 2, c.z), videoWall.yaw, width, height)

  val Default: LeaderboardLayout = leftOf(VideoWallLayout.Default)

/** How a Leader step row on the Leaderboard compares to the default FootstepRule (odd footsteps Leader left, even
  * reversed; counts 4 and 8 are pauses).
  */
enum LeaderboardRuleStatus(val label: String):
  /** Matches FootstepRule (or a pause on pause counts 4 / 8). */
  case Valid extends LeaderboardRuleStatus("OK")
  /** Explicit exception (from DSL .asException or toggled on the Leaderboard). */
  case Exception extends LeaderboardRuleStatus("Exception")
  /** Foot differs from FootstepRule.expectedFoot(Leader, n) and is not marked as an exception. */
  case FlaggedOtherFoot extends LeaderboardRuleStatus("Other foot")
  /** Footstep occurs on a pause count (4 or 8) and is not marked as an exception. */
  case FlaggedPauseCount extends LeaderboardRuleStatus("Pause count")

  def isFlagged: Boolean = this == FlaggedOtherFoot || this == FlaggedPauseCount
  def isExceptionOrFlagged: Boolean = this != Valid

/** Step category suggestions for the Leaderboard's free-text category input. Starts with the known categories and grows
  * with any custom category the user discovers and enters.
  */
object LeaderboardCategory:
  val BuiltIn: Vector[String] = Vector("Step", "Rock", "Pause", "Tap", "Tipp")

  def defaultFor(step: Option[Step], contact: FootContact = FootContact.Whole): String = step match
    case None => "Pause"
    case Some(s) =>
      s.move match
        case Move.Rock | Move.Replace => "Rock"
        case _ =>
          contact match
            case FootContact.Ball  => "Tap"
            case FootContact.Toe   => "Tipp"
            case FootContact.Whole => "Step"

  def defaultNoteFor(step: Option[Step]): String = step match
    case None => ""
    case Some(s) =>
      s.move match
        case Move.Forward      => "forward"
        case Move.Back         => "back"
        case Move.Side         => "side"
        case Move.Replace      => "replace"
        case Move.Close        => "close"
        case Move.InPlace      => "in place"
        case Move.Cells(n)     => if n > 0 then "+" + fmt(n) else fmt(n)
        case Move.SideCells(n) => "side " + (if n > 0 then "+" + fmt(n) else fmt(n))
        case Move.Rock         => "weight"
        case Move.Home         => "home"
        case Move.BothHome     => "both home"

  private def fmt(v: Double): String =
    val r = math.rint(v)
    if math.abs(v - r) < 1e-6 then r.toInt.toString else f"$v%.2f".replaceAll("0+$", "").replaceAll("\\.$", "")

  /** Built-in suggestions followed by any unique non-empty custom categories (case-insensitive deduplication). */
  def suggestions(extraCategories: Iterable[String]): Vector[String] =
    val seen = scala.collection.mutable.LinkedHashSet.empty[String]
    val out  = Vector.newBuilder[String]
    for raw <- BuiltIn ++ extraCategories do
      val trimmed = raw.trim
      if trimmed.nonEmpty && seen.add(trimmed.toLowerCase) then out += trimmed
    out.result()

/** Unique key for one row of a figure's Leaderboard table (1-based bar and 1..8 count). */
final case class LeaderboardRowKey(bar: Int, count: Int)

/** User edits applied to a single Leader row on the Leaderboard. None fields inherit the figure's default. */
final case class LeaderboardRowEdit(
    category: Option[String] = None,
    foot: Option[Option[Foot]] = None,
    exception: Option[Boolean] = None,
    note: Option[String] = None
):
  def isEmpty: Boolean = category.isEmpty && foot.isEmpty && exception.isEmpty && note.isEmpty

object LeaderboardRowEdit:
  val Empty: LeaderboardRowEdit = LeaderboardRowEdit()

/** One row on the Leaderboard table (strictly Leader steps/counts). */
final case class LeaderboardRow(
    bar: Int,
    count: Int,
    beat: Int,
    stepNumber: Option[Int],
    category: String,
    foot: Option[Foot],
    expectedFoot: Option[Foot],
    exception: Boolean,
    ruleStatus: LeaderboardRuleStatus,
    note: String,
    edited: Boolean
):
  def key: LeaderboardRowKey = LeaderboardRowKey(bar, count)
  def footLabel: String = foot.fold("\u2014")(f => if f == Foot.Left then "L" else "R")
  def expectedFootLabel: String = expectedFoot.fold("\u2014")(f => if f == Foot.Left then "L" else "R")

/** Editable Leader-only step & exception table shown on the Leaderboard whiteboard. */
final case class LeaderboardTable(
    figureName: String,
    rows: Vector[LeaderboardRow],
    activeBar: Int = 1,
    activeCount: Int = 0,
    customCategories: Vector[String] = Vector.empty
):
  def exceptions: Vector[LeaderboardRow] = rows.filter(_.ruleStatus.isExceptionOrFlagged)
  def flaggedCount: Int                  = rows.count(_.ruleStatus.isFlagged)
  def exceptionCount: Int                = rows.count(_.ruleStatus == LeaderboardRuleStatus.Exception)
  def hasEdits: Boolean                  = rows.exists(_.edited)
  def barCount: Int                      = rows.map(_.bar).maxOption.getOrElse(1)
  def isActive(row: LeaderboardRow): Boolean = row.bar == activeBar && row.count == activeCount
  def categorySuggestions: Vector[String] =
    LeaderboardCategory.suggestions(rows.map(_.category) ++ customCategories)

object LeaderboardTable:
  /** Evaluates a Leader row against FootstepRule. */
  def statusOf(count: Int, foot: Option[Foot], exception: Boolean): LeaderboardRuleStatus =
    foot match
      case None =>
        if exception then LeaderboardRuleStatus.Exception else LeaderboardRuleStatus.Valid
      case Some(f) =>
        FootstepRule.numberOfCount(count) match
          case None =>
            if exception then LeaderboardRuleStatus.Exception else LeaderboardRuleStatus.FlaggedPauseCount
          case Some(n) =>
            val expected = FootstepRule.expectedFoot(Dancer.Leader, n)
            if exception then LeaderboardRuleStatus.Exception
            else if f == expected then LeaderboardRuleStatus.Valid
            else LeaderboardRuleStatus.FlaggedOtherFoot

  /** Builds the Leader-only Leaderboard table from a compiled DSL Timeline. */
  def fromTimeline(
      timeline: Timeline,
      edits: LeaderboardEdits = LeaderboardEdits.Empty,
      activeBeat: Option[Int] = None
  ): LeaderboardTable =
    val figName = timeline.figureName
    val rows = timeline.frames.map { frame =>
      val bar      = (frame.beat / 8) + 1
      val count    = frame.count
      val key      = LeaderboardRowKey(bar, count)
      val step     = frame.leader.step
      val defCat   = LeaderboardCategory.defaultFor(step, frame.leader.contact)
      val defFoot  = step.map(_.foot)
      val defExc   = step.exists(_.exception)
      val defNote  = LeaderboardCategory.defaultNoteFor(step)
      val stepNum  = FootstepRule.numberOfCount(count)
      val expected = stepNum.map(n => FootstepRule.expectedFoot(Dancer.Leader, n))
      val edit     = edits.get(figName, key)

      val category  = edit.flatMap(_.category).getOrElse(defCat)
      val foot      = edit.flatMap(_.foot).getOrElse(defFoot)
      val exception = edit.flatMap(_.exception).getOrElse(defExc)
      val note      = edit.flatMap(_.note).getOrElse(defNote)
      val edited    = edit.exists(!_.isEmpty)
      val status    = statusOf(count, foot, exception)

      LeaderboardRow(
        bar = bar,
        count = count,
        beat = frame.beat,
        stepNumber = stepNum,
        category = category,
        foot = foot,
        expectedFoot = expected,
        exception = exception,
        ruleStatus = status,
        note = note,
        edited = edited
      )
    }
    val (aBar, aCount) = activeBeat match
      case Some(b) if timeline.beats > 0 =>
        val idx = Math.floorMod(b, timeline.beats)
        val f   = timeline.frames(idx)
        ((f.beat / 8) + 1, f.count)
      case _ => (1, 0)
    LeaderboardTable(figName, rows, aBar, aCount, edits.customCategories)

  /** Builds the Leader-only Leaderboard table for a captured figure (e.g. Crossbody Lead), combining valid Leader
    * footprints and any FootstepReview flags so exceptions are immediately visible.
    */
  def fromCaptured(
      figureName: String,
      totalCounts: Int,
      prints: Vector[Footprint],
      reviews: Vector[FootstepReview],
      dslExceptions: FootstepReview.Exceptions = FootstepReview.NoExceptions,
      edits: LeaderboardEdits = LeaderboardEdits.Empty,
      activeBeat: Option[Int] = None
  ): LeaderboardTable =
    val leaderPrints  = prints.filter(p => p.dancer == Dancer.Leader && !p.stance)
    val leaderReviews = reviews.filter(_.dancer == Dancer.Leader)

    val footByBeat = scala.collection.mutable.Map.empty[Int, Foot]
    for p <- leaderPrints; b <- p.beats do footByBeat.getOrElseUpdate(b, p.foot)
    for r <- leaderReviews do footByBeat.getOrElseUpdate(r.beat, r.foot)

    val reviewByBeat = leaderReviews.map(r => r.beat -> r).toMap
    val countTotal   = math.max(8, totalCounts)

    val rows = (0 until countTotal).toVector.map { beat =>
      val bar      = (beat / 8) + 1
      val count    = MotionFootprints.countOf(beat)
      val key      = LeaderboardRowKey(bar, count)
      val defFoot  = footByBeat.get(beat)
      val defCat   = if defFoot.isDefined then "Step" else "Pause"
      val defExc   = dslExceptions(Dancer.Leader, count)
      val defNote  = reviewByBeat.get(beat).map { r =>
        r.reason match
          case FootstepReviewReason.PauseCount => "captured on pause"
          case FootstepReviewReason.OtherFoot  => "captured " + (if r.foot == Foot.Left then "L" else "R")
      }.getOrElse("")
      val stepNum  = FootstepRule.numberOfCount(count)
      val expected = stepNum.map(n => FootstepRule.expectedFoot(Dancer.Leader, n))
      val edit     = edits.get(figureName, key)

      val category  = edit.flatMap(_.category).getOrElse(defCat)
      val foot      = edit.flatMap(_.foot).getOrElse(defFoot)
      val exception = edit.flatMap(_.exception).getOrElse(defExc)
      val note      = edit.flatMap(_.note).getOrElse(defNote)
      val edited    = edit.exists(!_.isEmpty)
      val status    = statusOf(count, foot, exception)

      LeaderboardRow(
        bar = bar,
        count = count,
        beat = beat,
        stepNumber = stepNum,
        category = category,
        foot = foot,
        expectedFoot = expected,
        exception = exception,
        ruleStatus = status,
        note = note,
        edited = edited
      )
    }

    val (aBar, aCount) = activeBeat match
      case Some(b) if b >= 0 =>
        val clamped = math.min(countTotal - 1, b)
        ((clamped / 8) + 1, MotionFootprints.countOf(clamped))
      case _ => (1, 0)

    LeaderboardTable(figureName, rows, aBar, aCount, edits.customCategories)

/** Persistent user edits for the Leaderboard across figures. */
final case class LeaderboardEdits(byFigure: Map[String, Map[LeaderboardRowKey, LeaderboardRowEdit]] = Map.empty):
  def get(figureName: String, key: LeaderboardRowKey): Option[LeaderboardRowEdit] =
    byFigure.get(figureName).flatMap(_.get(key))

  def set(figureName: String, key: LeaderboardRowKey, edit: LeaderboardRowEdit): LeaderboardEdits =
    val current = byFigure.getOrElse(figureName, Map.empty)
    val updated = if edit.isEmpty then current - key else current.updated(key, edit)
    if updated.isEmpty then LeaderboardEdits(byFigure - figureName)
    else LeaderboardEdits(byFigure.updated(figureName, updated))

  def resetFigure(figureName: String): LeaderboardEdits =
    LeaderboardEdits(byFigure - figureName)

  def hasEdits(figureName: String): Boolean =
    byFigure.get(figureName).exists(_.values.exists(!_.isEmpty))

  /** All custom categories entered by the user across all figures. */
  def customCategories: Vector[String] =
    val cats = for
      figMap <- byFigure.values
      edit   <- figMap.values
      cat    <- edit.category
      t       = cat.trim
      if t.nonEmpty
    yield t
    LeaderboardCategory.suggestions(cats).filterNot(c => LeaderboardCategory.BuiltIn.exists(_.equalsIgnoreCase(c)))

  /** Exception predicate for FootstepReview reflecting Leader exception toggles on the Leaderboard.
    * Falls back to baseExceptions when the user has not explicitly overridden a count.
    */
  def exceptionPredicate(figureName: String, baseExceptions: FootstepReview.Exceptions = FootstepReview.NoExceptions): FootstepReview.Exceptions =
    val figMap = byFigure.getOrElse(figureName, Map.empty)
    (dancer: Dancer, count: Int) =>
      if dancer != Dancer.Leader then baseExceptions(dancer, count)
      else
        val overrides = figMap.collect { case (k, e) if k.count == count && e.exception.isDefined => e.exception.get }
        if overrides.nonEmpty then overrides.exists(identity)
        else baseExceptions(dancer, count)

object LeaderboardEdits:
  val Empty: LeaderboardEdits = LeaderboardEdits()
  val StorageKey: String = "salsa-studio.leaderboard.edits.v1"

  private def esc(s: String): String =
    s.replace("%", "%25").replace("\n", "%0A").replace("\t", "%09").replace("|", "%7C").replace("=", "%3D")
  private def unesc(s: String): String =
    s.replace("%3D", "=").replace("%7C", "|").replace("%09", "\t").replace("%0A", "\n").replace("%25", "%")

  private def encFoot(f: Option[Foot]): String = f match
    case None             => "-"
    case Some(Foot.Left)  => "L"
    case Some(Foot.Right) => "R"

  private def decFoot(s: String): Option[Option[Foot]] = s match
    case "-" => Some(None)
    case "L" => Some(Some(Foot.Left))
    case "R" => Some(Some(Foot.Right))
    case _   => None

  def encode(edits: LeaderboardEdits): String =
    val lines = Vector.newBuilder[String]
    lines += "lb1"
    for
      (fig, rows) <- edits.byFigure.toVector.sortBy(_._1)
      (key, e)    <- rows.toVector.sortBy(x => (x._1.bar, x._1.count))
      if !e.isEmpty
    do
      val fields = Vector.newBuilder[String]
      e.category.foreach(c => fields += ("c=" + esc(c)))
      e.foot.foreach(f => fields += ("f=" + encFoot(f)))
      e.exception.foreach(x => fields += ("e=" + (if x then "1" else "0")))
      e.note.foreach(n => fields += ("n=" + esc(n)))
      lines += (esc(fig) + "\t" + key.bar + "\t" + key.count + "\t" + fields.result().mkString("|"))
    lines.result().mkString("\n")

  def decode(raw: String): LeaderboardEdits =
    if raw == null || raw.isEmpty then Empty
    else
      val lines = raw.split("\n").toList
      if !lines.headOption.contains("lb1") then Empty
      else
        lines.tail.foldLeft(Empty) { (acc, line) =>
          line.split("\t", 4) match
            case Array(figRaw, barRaw, countRaw, fieldsRaw) =>
              (barRaw.toIntOption, countRaw.toIntOption) match
                case (Some(bar), Some(count)) if bar >= 1 && count >= 1 && count <= 8 =>
                  val kv = fieldsRaw.split("\\|").flatMap { part =>
                    part.split("=", 2) match
                      case Array(k, v) => Some(k -> v)
                      case _           => None
                  }.toMap
                  val edit = LeaderboardRowEdit(
                    category  = kv.get("c").map(unesc),
                    foot      = kv.get("f").flatMap(decFoot),
                    exception = kv.get("e").collect { case "1" => true; case "0" => false },
                    note      = kv.get("n").map(unesc)
                  )
                  acc.set(unesc(figRaw), LeaderboardRowKey(bar, count), edit)
                case _ => acc
            case _ => acc
        }
