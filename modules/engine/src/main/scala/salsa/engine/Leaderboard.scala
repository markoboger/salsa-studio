package salsa.engine

import salsa.dsl.{ArmOrder, Dancer, Foot, FootContact, FootstepRule, HandHold, HandPlane, Holds, Move, Position, Step, Timeline, Vec2}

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

  /** Half length of the yellow slot line (the studio's centre beam along the world x axis, ends at x = -3 and x = +3). */
  val SlotHalfLength: Double = 3.0
  /** Distance of the left whiteboard wall beyond the left end of the yellow slot line. */
  val LeftWallGap: Double = 0.3

  /** The Leaderboard as a second wall on the LEFT side of the studio: turned 90 degrees against the video wall, standing
    * across the left end of the yellow slot line (x = -SlotHalfLength - gap), centred on the line (z = 0) and facing +x
    * into the room towards the dancers.
    */
  def onLeftWall(width: Double = DefaultWidth, height: Double = DefaultHeight, bottom: Double = DefaultBottom,
      slotHalfLength: Double = SlotHalfLength, gap: Double = LeftWallGap): LeaderboardLayout =
    LeaderboardLayout(Vec3(-slotHalfLength - gap, bottom + height / 2, 0.0), math.Pi / 2, width, height)

  /** Triptych wing angle (45 degrees) so Leaderboard (left) and Followerboard (right) angle forward from the Video Wall. */
  val WingAngle: Double = math.Pi / 4
  /** Small clean seam gap (m) between the Video Wall edge and each angled wing's inner edge so frames never clip. */
  val WingGap: Double = 0.22

  /** Left triptych wing: angled +45 deg from the Video Wall so its inner (right) edge closes flush against the Video
    * Wall's left edge (with a small seam gap), angling forward into the studio and facing (+cos 45, 0, +sin 45).
    */
  def leftWingOf(
      videoWall: VideoWallLayout,
      width: Double = DefaultWidth,
      height: Double = DefaultHeight,
      angle: Double = WingAngle,
      gap: Double = WingGap
  ): LeaderboardLayout =
    val yaw       = videoWall.yaw + angle
    val wingEdge  = Vec3(math.cos(yaw), 0, -math.sin(yaw))
    val vwLeft    = videoWall.center - videoWall.edge * (videoWall.width / 2)
    val innerEdge = vwLeft - videoWall.edge * gap
    val c         = innerEdge - wingEdge * (width / 2)
    LeaderboardLayout(Vec3(c.x, videoWall.center.y, c.z), yaw, width, height)

  /** Right triptych wing (Followerboard): symmetric mirror of leftWingOf across the Video Wall centre, angled -45 deg
    * so its inner (left) edge closes flush against the Video Wall's right edge, angling forward into the studio.
    */
  def rightWingOf(
      videoWall: VideoWallLayout,
      width: Double = DefaultWidth,
      height: Double = DefaultHeight,
      angle: Double = WingAngle,
      gap: Double = WingGap
  ): LeaderboardLayout =
    val yaw       = videoWall.yaw - angle
    val wingEdge  = Vec3(math.cos(yaw), 0, -math.sin(yaw))
    val vwRight   = videoWall.center + videoWall.edge * (videoWall.width / 2)
    val innerEdge = vwRight + videoWall.edge * gap
    val c         = innerEdge + wingEdge * (width / 2)
    LeaderboardLayout(Vec3(c.x, videoWall.center.y, c.z), yaw, width, height)

  val Default: LeaderboardLayout         = leftWingOf(VideoWallLayout.Default)
  val FollowerDefault: LeaderboardLayout = rightWingOf(VideoWallLayout.Default)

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
  val BuiltIn: Vector[String] = Vector("Step", "Turn", "Rock", "Pause", "Tap", "Tipp")

  /** Short explanation of a category (tooltips): Step turns the foot in the air, Turn pivots it on the floor. */
  def describe(category: String): String = category.trim.toLowerCase match
    case "step"  => "Step: the foot moves; any turn happens while the foot is in the air"
    case "turn"  => "Turn: the foot turns while it stays on the floor (pivot)"
    case "rock"  => "Rock: weight change, no foot moves"
    case "pause" => "Pause: everything holds"
    case "tap"   => "Tap: only the ball of the foot touches the floor"
    case "tipp"  => "Tipp: only the tip of the toes touches the floor"
    case _       => "Custom category"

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
    note: Option[String] = None,
    turn: Option[Option[Double]] = None,
    direction: Option[Option[LeaderboardDirection]] = None,
    pivot: Option[Option[Double]] = None,
    handHold: Option[Option[HandHold]] = None,
    handLevel: Option[Option[HandPlane]] = None
):
  def isEmpty: Boolean = category.isEmpty && foot.isEmpty && exception.isEmpty && note.isEmpty && turn.isEmpty && direction.isEmpty && pivot.isEmpty && handHold.isEmpty && handLevel.isEmpty

object LeaderboardRowEdit:
  val Empty: LeaderboardRowEdit = LeaderboardRowEdit()

/** One row on the Leaderboard table (strictly Leader steps/counts). */
/** Hand-plane level labels and parsing for the Leaderboard / Followerboard Level column. */
object LeaderboardHandLevel:
  val Choices: Vector[HandPlane] = HandPlaneHeights.byHeightDesc.toVector

  def label(p: HandPlane): String = p match
    case HandPlane.TopShelf      => "Top Shelf"
    case HandPlane.Halo          => "Halo"
    case HandPlane.NeckShoulder  => "Neck / Shoulder"
    case HandPlane.ShoulderBlade => "Shoulder Blade"
    case HandPlane.Chest         => "Chest"
    case HandPlane.SolarPlexus   => "Solar Plexus"
    case HandPlane.Hip           => "Hip"

  def shortLabel(p: HandPlane): String = p match
    case HandPlane.TopShelf      => "Top Shelf"
    case HandPlane.Halo          => "Halo"
    case HandPlane.NeckShoulder  => "Neck/Shld"
    case HandPlane.ShoulderBlade => "Shld Blade"
    case HandPlane.Chest         => "Chest"
    case HandPlane.SolarPlexus   => "Solar Plx"
    case HandPlane.Hip           => "Hip"

  def value(p: HandPlane): String = p.toString

  def parse(raw: String): Option[HandPlane] =
    val t = Option(raw).getOrElse("").trim.toLowerCase
    if t.isEmpty || t == "none" || t == "-" then None
    else
      Choices.find(p =>
        p.toString.toLowerCase == t || label(p).toLowerCase == t || shortLabel(p).toLowerCase == t
      ).orElse {
        t match
          case "bellybutton" | "belly" | "solar plexus" | "solar_plexus" => Some(HandPlane.SolarPlexus)
          case "shoulder or neck" | "shoulder/neck" | "neck_shoulder" | "neck" | "shoulder" => Some(HandPlane.NeckShoulder)
          case "shoulder_blade" | "shoulderblade" => Some(HandPlane.ShoulderBlade)
          case "top_shelf" | "topshelf" => Some(HandPlane.TopShelf)
          case _ => None
      }

  def encode(p: Option[HandPlane]): String = p.fold("-")(_.toString)

  def decode(s: String): Option[Option[HandPlane]] =
    if s == "-" then Some(None) else parse(s).map(Some(_))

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
    edited: Boolean,
    turn: Option[Double] = None,
    direction: Option[LeaderboardDirection] = None,
    pivot: Option[Double] = None,
    handHold: Option[HandHold] = None,
    handHoldChanged: Boolean = false,
    handLevel: Option[HandPlane] = None,
    handLevelChanged: Boolean = false
):
  def key: LeaderboardRowKey = LeaderboardRowKey(bar, count)
  def footLabel: String = foot.fold("\u2014")(f => if f == Foot.Left then "L" else "R")
  def turnLabel: String = LeaderboardTurn.label(turn)
  def pivotLabel: String = LeaderboardTurn.label(pivot)
  def directionLabel: String = direction.fold("\u2014")(_.label)
  def directionShortLabel: String = direction.fold("\u2014")(_.shortLabel)
  def expectedFootLabel: String = expectedFoot.fold("\u2014")(f => if f == Foot.Left then "L" else "R")
  def handHoldLabel: String = handHold.fold("")(HandHoldChoice.label)
  /** Shown in the Handhold column ONLY when the handhold changes (or first appears); blank otherwise. */
  def handHoldDisplayLabel: String = if handHoldChanged then handHoldLabel else ""
  def handLevelLabel: String = handLevel.fold("")(LeaderboardHandLevel.label)
  def handLevelShortLabel: String = handLevel.fold("")(LeaderboardHandLevel.shortLabel)
  /** Shown in the Level column ONLY when the hand level changes (or first appears); blank otherwise (same rule as Handhold). */
  def handLevelDisplayLabel: String = if handLevelChanged then handLevelLabel else ""
  def handLevelDisplayShortLabel: String = if handLevelChanged then handLevelShortLabel else ""

/** Editable Leader-only step & exception table shown on the Leaderboard whiteboard. */
final case class LeaderboardTable(
    figureName: String,
    rows: Vector[LeaderboardRow],
    activeBar: Int = 1,
    activeCount: Int = 0,
    customCategories: Vector[String] = Vector.empty,
    dancer: Dancer = Dancer.Leader,
    barMoves: Map[Int, String] = Map.empty,
    editedBarMoves: Set[Int] = Set.empty,
    /** Handhold in effect at the start (count 1) of each bar: the bar's first row handhold, else the last known one before it. */
    barStartHandHolds: Map[Int, Option[HandHold]] = Map.empty,
    /** Position (from the Positions list) at the start (count 1) of each bar. */
    barStartPositions: Map[Int, Option[Position]] = Map.empty,
    /** Motion-detected turns starting in each Phrase (Leader and Follower). */
    barTurns: Map[Int, Vector[PhraseTurn]] = Map.empty
):
  def barStartPosition(bar: Int): Option[Position] = barStartPositions.get(bar).flatten
  def barStartPositionLabel(bar: Int): String = barStartPosition(bar).fold("")(_.toString)
  /** Starting state of this bar: "<Position>, <Handhold>" (only the known parts, no dangling comma). */
  def barStartStateLabel(bar: Int): String =
    Vector(barStartPositionLabel(bar), barStartHandHoldLabel(bar)).filter(_.nonEmpty).mkString(", ")
  def barStartHandHold(bar: Int): Option[HandHold] = barStartHandHolds.get(bar).flatten
  def barStartHandHoldLabel(bar: Int): String = barStartHandHold(bar).fold("")(HandHoldChoice.label)
  def barTurnsOf(bar: Int): Vector[PhraseTurn] = barTurns.getOrElse(bar, Vector.empty)
  def barTurnsLabel(bar: Int): String = barTurnsOf(bar).map(_.label).mkString(", ")
  /** Bar header text: the bar's Move name plus Position, Handhold, and detected Turns of this bar. */
  def barHeaderLabel(bar: Int): String =
    Vector(moveOf(bar), barStartStateLabel(bar), barTurnsLabel(bar)).filter(_.nonEmpty).mkString(" · ")
  def moveOf(bar: Int): String =
    // YouTube clip boards: the internal "yt:..." key is never a label; each bar shows the step recognized in that bar
    // (Step Pattern Library), unless the bar's Move was renamed by hand.
    if StepPatternLibrary.isInternalClipKey(figureName) && !editedBarMoves.contains(bar) then
      StepPatternLibrary.recognizedStep(this, bar)
    else barMoves.getOrElse(bar, LeaderboardBarMove.defaultFor(figureName, bar))
  def exceptions: Vector[LeaderboardRow] = rows.filter(_.ruleStatus.isExceptionOrFlagged)
  def flaggedCount: Int                  = rows.count(_.ruleStatus.isFlagged)
  def exceptionCount: Int                = rows.count(_.ruleStatus == LeaderboardRuleStatus.Exception)
  def hasEdits: Boolean                  = rows.exists(_.edited) || editedBarMoves.nonEmpty
  def barCount: Int                      = rows.map(_.bar).maxOption.getOrElse(1)
  def bars: Vector[Int]                  = rows.map(_.bar).distinct
  def isActive(row: LeaderboardRow): Boolean = row.bar == activeBar && row.count == activeCount
  def categorySuggestions: Vector[String] =
    LeaderboardCategory.suggestions(rows.map(_.category) ++ customCategories)

object LeaderboardTable:
  /** Fills the per-bar Move names: user edits over the figure's defaults. */
  def withMoves(t: LeaderboardTable, edits: LeaderboardEdits): LeaderboardTable =
    val own = edits.barMoves.getOrElse(t.figureName, Map.empty)
    val moves = t.bars.map(b => b -> own.getOrElse(b, LeaderboardBarMove.defaultFor(t.figureName, b))).toMap
    t.copy(barMoves = moves, editedBarMoves = own.keySet.filter(t.bars.contains))

  /** Evaluates a dancer's row against FootstepRule (Leader by default, or Follower for Followerboard). */
  def statusOf(count: Int, foot: Option[Foot], exception: Boolean, dancer: Dancer = Dancer.Leader, category: String = ""): LeaderboardRuleStatus =
    // a Turn pivots on the standing foot: it is not a new step, so it never breaks FootstepRule
    if category.trim.equalsIgnoreCase("Turn") && foot.isDefined then
      return if exception then LeaderboardRuleStatus.Exception else LeaderboardRuleStatus.Valid
    foot match
      case None =>
        if exception then LeaderboardRuleStatus.Exception else LeaderboardRuleStatus.Valid
      case Some(f) =>
        FootstepRule.numberOfCount(count) match
          case None =>
            if exception then LeaderboardRuleStatus.Exception else LeaderboardRuleStatus.FlaggedPauseCount
          case Some(n) =>
            val expected = FootstepRule.expectedFoot(dancer, n)
            if exception then LeaderboardRuleStatus.Exception
            else if f == expected then LeaderboardRuleStatus.Valid
            else LeaderboardRuleStatus.FlaggedOtherFoot

  /** Marks handHoldChanged = true only on rows where a non-empty handHold differs from the previous non-empty one. */
  def markHandHoldChanges(rows: Vector[LeaderboardRow]): Vector[LeaderboardRow] =
    var prev: Option[HandHold] = None
    rows.map { r =>
      r.handHold match
        case Some(h) if !prev.contains(h) =>
          prev = Some(h)
          r.copy(handHoldChanged = true)
        case _ =>
          r.copy(handHoldChanged = false)
    }

  /** Marks handLevelChanged = true only on rows where a non-empty handLevel differs from the previous non-empty one. */
  def markHandLevelChanges(rows: Vector[LeaderboardRow]): Vector[LeaderboardRow] =
    var prev: Option[HandPlane] = None
    rows.map { r =>
      r.handLevel match
        case Some(l) if !prev.contains(l) =>
          prev = Some(l)
          r.copy(handLevelChanged = true)
        case _ =>
          r.copy(handLevelChanged = false)
    }

  /** Fills rows without a handhold / hand level (e.g. the DSL BasicStep timeline, whose Closed position has no hand-to-hand
    * hold and no hand planes) from the video hand analysis, then recomputes the change-only flags and bar start handholds.
    * Existing row values (DSL holds, captured ML defaults, user edits) stay authoritative.
    */
  def withAnalyzedHands(t: LeaderboardTable, analyzed: Map[(Int, Int), StepPrediction]): LeaderboardTable =
    if analyzed.isEmpty then t
    else
      val filled = t.rows.map { r =>
        val a = analyzed.get((r.bar, r.count))
        r.copy(handHold = r.handHold.orElse(a.flatMap(_.handHold)), handLevel = r.handLevel.orElse(a.flatMap(_.handLevel)))
      }
      finishHands(filled_table(t, filled))

  private def filled_table(t: LeaderboardTable, rows: Vector[LeaderboardRow]): LeaderboardTable = t.copy(rows = rows)

  /** Handhold in effect at count 1 of each bar (carried over from earlier rows when the bar starts without one). */
  def barStartHandHoldsOf(rows: Vector[LeaderboardRow]): Map[Int, Option[HandHold]] =
    var last: Option[HandHold] = None
    val out = Map.newBuilder[Int, Option[HandHold]]
    val seen = scala.collection.mutable.Set.empty[Int]
    for r <- rows do
      if !seen.contains(r.bar) then
        seen += r.bar
        out += r.bar -> r.handHold.orElse(last)
      r.handHold.foreach(h => last = Some(h))
    out.result()

  /** Starting position of the captured Library of Dance takes that have no DSL timeline: the BasicStep take is danced in
    * Closed position, the Crossbody Lead is danced in Half Open position through all its bars, the other takes (Spot Turn,
    * She Goes He Goes She Goes, Behind-the-Back Hand Change Spot Turn, Inside Turn) start in Open position. Unknown
    * figures get no position.
    */
  def capturedStartPosition(figureName: String): Option[Position] =
    CaptureTake.parse(figureName).map {
      case CaptureTake.BasicStep     => Position.Closed
      case CaptureTake.CrossbodyLead => Position.HalfOpen
      case _                         => Position.Open
    }

  private def finishHands(t: LeaderboardTable): LeaderboardTable =
    val rows = markHandLevelChanges(markHandHoldChanges(t.rows))
    t.copy(rows = rows, barStartHandHolds = barStartHandHoldsOf(rows))

  /** Maps a DSL Holds set to one of the 7 HandHoldChoice values when applicable. */
  def handHoldOf(holds: Holds): Option[HandHold] =
    val hs = holds.handholds
    if hs.contains(HandHold.CrossHandsRightUp) then Some(HandHold.CrossHandsRightUp)
    else if hs.contains(HandHold.CrossHandsLeftUp) then Some(HandHold.CrossHandsLeftUp)
    else if hs.contains(HandHold.RightRight) && hs.contains(HandHold.LeftLeft) then
      holds.order match
        case Some(ArmOrder.LeftOver) => Some(HandHold.CrossHandsLeftUp)
        case _                       => Some(HandHold.CrossHandsRightUp)
    else if hs.contains(HandHold.BothHands) || (hs.contains(HandHold.LeftRight) && hs.contains(HandHold.RightLeft)) then
      Some(HandHold.BothHands)
    else HandHoldChoice.Options.map(_._1).find(hs.contains)

  /** Builds a dancer's whiteboard table from a compiled DSL Timeline (Leader for Leaderboard, Follower for Followerboard). */
  def fromTimeline(
      timeline: Timeline,
      edits: LeaderboardEdits = LeaderboardEdits.Empty,
      activeBeat: Option[Int] = None,
      dancer: Dancer = Dancer.Leader
  ): LeaderboardTable =
    val figName = timeline.figureName
    val rows = timeline.frames.zipWithIndex.map { (frame, idx) =>
      val bar      = (frame.beat / 8) + 1
      val count    = frame.count
      val key      = LeaderboardRowKey(bar, count)
      val state    = if dancer == Dancer.Leader then frame.leader else frame.follower
      val prevYaw  = if idx > 0 then (if dancer == Dancer.Leader then timeline.frames(idx - 1).leader else timeline.frames(idx - 1).follower).placement.yaw else state.placement.yaw
      val dslPivot = CapturedStepAnalysis.turnOf(prevYaw, state.placement.yaw)
      val step     = state.step
      val defCat   = LeaderboardCategory.defaultFor(step, state.contact)
      val defFoot  = step.map(_.foot)
      val defExc   = step.exists(_.exception)
      val defNote  = LeaderboardCategory.defaultNoteFor(step)
      val stepNum  = FootstepRule.numberOfCount(count)
      val expected = stepNum.map(n => FootstepRule.expectedFoot(dancer, n))
      val edit     = edits.get(figName, key)

      val category  = edit.flatMap(_.category).getOrElse(defCat)
      val foot      = edit.flatMap(_.foot).getOrElse(defFoot)
      val exception = edit.flatMap(_.exception).getOrElse(defExc)
      val note      = edit.flatMap(_.note).getOrElse(defNote)
      val edited    = edit.exists(!_.isEmpty)
      val turn      = edit.flatMap(_.turn).getOrElse(defFoot.map(_ => 0.0))
      val defPivot  = if dslPivot != 0.0 then Some(dslPivot) else defFoot.map(_ => 0.0)
      val pivot     = edit.flatMap(_.pivot).getOrElse(defPivot)
      val direction = edit.flatMap(_.direction).getOrElse(LeaderboardDirection.defaultFor(step))
      val status    = statusOf(count, foot, exception, dancer, category)
      val defHold   = handHoldOf(frame.holds)
      val defLevel  = frame.holds.planes.left.orElse(frame.holds.planes.right)
      val handHold  = edit.flatMap(_.handHold).getOrElse(defHold)
      val handLevel = edit.flatMap(_.handLevel).getOrElse(defLevel)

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
        edited = edited,
        turn = turn,
        direction = direction,
        pivot = pivot,
        handHold = handHold,
        handLevel = handLevel
      )
    }
    val (aBar, aCount) = activeBeat match
      case Some(b) if timeline.beats > 0 =>
        val idx = Math.floorMod(b, timeline.beats)
        val f   = timeline.frames(idx)
        ((f.beat / 8) + 1, f.count)
      case _ => (1, 0)
    val finished = finishHands(LeaderboardTable(figName, rows, aBar, aCount, edits.customCategories, dancer))
    val posOfBeat = timeline.frames.map(f => f.beat -> f.position).toMap
    val starts = finished.bars.map { b =>
      val barRows = rows.filter(_.bar == b)
      val first   = barRows.find(_.count == 1).orElse(barRows.headOption)
      b -> first.flatMap(r => posOfBeat.get(r.beat))
    }.toMap
    LeaderboardTable.withMoves(finished.copy(barStartPositions = starts), edits)

  /** Builds a dancer's whiteboard table for a captured figure (e.g. Crossbody Lead), combining valid footprints and
    * any FootstepReview flags for that dancer so exceptions are immediately visible.
    */
  def fromCaptured(
      figureName: String,
      totalCounts: Int,
      prints: Vector[Footprint],
      reviews: Vector[FootstepReview],
      dslExceptions: FootstepReview.Exceptions = FootstepReview.NoExceptions,
      edits: LeaderboardEdits = LeaderboardEdits.Empty,
      activeBeat: Option[Int] = None,
      directionsByBeat: Map[Int, LeaderboardDirection] = Map.empty,
      dancer: Dancer = Dancer.Leader,
      soleAt: (Foot, Int) => Option[SoleMark] = (_, _) => None,
      mlPredictions: Map[(Int, Int), StepPrediction] = Map.empty
  ): LeaderboardTable =
    val dancerPrints  = prints.filter(p => p.dancer == dancer && !p.stance)
    val dancerReviews = reviews.filter(_.dancer == dancer)

    // the foot of each beat; when both feet are marked on one beat, the foot this dancer's FootstepRule expects wins
    // (Follower mirrored: R-L-R / L-R-L), so the Followerboard is not read with Leader-oriented defaults
    val feetByBeat = scala.collection.mutable.Map.empty[Int, Vector[Foot]]
    for p <- dancerPrints; b <- p.beats do feetByBeat.update(b, feetByBeat.getOrElse(b, Vector.empty) :+ p.foot)
    for r <- dancerReviews if !feetByBeat.contains(r.beat) do feetByBeat.update(r.beat, Vector(r.foot))
    val footByBeat: Map[Int, Foot] = feetByBeat.toMap.map { (b, feet) =>
      val exp = FootstepRule.numberOfCount(MotionFootprints.countOf(b)).map(n => FootstepRule.expectedFoot(dancer, n))
      b -> exp.filter(feet.contains).getOrElse(feet.head)
    }

    val reviewByBeat = dancerReviews.map(r => r.beat -> r).toMap
    val auto = CapturedStepAnalysis.analyze(dancerPrints)
    val countTotal   = math.max(8, totalCounts)
    val autoPivots = CapturedStepAnalysis.analyzePivots(dancer, countTotal, footByBeat, soleAt)

    val rows = (0 until countTotal).toVector.map { beat =>
      val bar      = (beat / 8) + 1
      val count    = MotionFootprints.countOf(beat)
      val key      = LeaderboardRowKey(bar, count)
      val mlPred    = mlPredictions.get((bar, count))
      val defFoot   = mlPred.map(_.foot).getOrElse(footByBeat.get(beat))
      val autoStep0 = auto.get(beat)
      val defCat    = mlPred.map(_.category).getOrElse(CapturedStepAnalysis.categoryOf(dancer, count, defFoot, autoStep0))
      val defExc   = dslExceptions(dancer, count)
      val defNote  = reviewByBeat.get(beat).map { r =>
        r.reason match
          case FootstepReviewReason.PauseCount => "captured on pause"
          case FootstepReviewReason.OtherFoot  => "captured " + (if r.foot == Foot.Left then "L" else "R")
      }.getOrElse("")
      val stepNum  = FootstepRule.numberOfCount(count)
      val expected = stepNum.map(n => FootstepRule.expectedFoot(dancer, n))
      val edit     = edits.get(figureName, key)

      val category  = edit.flatMap(_.category).getOrElse(defCat)
      val foot      = edit.flatMap(_.foot).getOrElse(defFoot)
      val exception = edit.flatMap(_.exception).getOrElse(defExc)
      val note      = edit.flatMap(_.note).getOrElse(defNote)
      val edited    = edit.exists(!_.isEmpty)
      val autoStep  = auto.get(beat)
      val turn      = edit.flatMap(_.turn).getOrElse(defFoot.map(_ => autoStep.fold(0.0)(_.turn)))
      val defPivot  = mlPred.flatMap(_.pivot) match
        case Some(p) if p != 0.0 => Some(p)
        case Some(_)             => defFoot.map(_ => 0.0)
        case None =>
          autoPivots.get(beat) match
            case Some(p) if p != 0.0 => Some(p)
            case _                   => defFoot.map(_ => 0.0)
      val pivot     = edit.flatMap(_.pivot).getOrElse(defPivot)
      val autoDir   = mlPred.map(_.direction).getOrElse(if defCat == "Rock" || defCat == "Turn" then None else autoStep.flatMap(_.direction))
      val direction = edit.flatMap(_.direction).getOrElse(directionsByBeat.get(beat).orElse(autoDir))
      val status    = statusOf(count, foot, exception, dancer, category)
      val handHold  = edit.flatMap(_.handHold).getOrElse(mlPred.flatMap(_.handHold))
      val handLevel = edit.flatMap(_.handLevel).getOrElse(mlPred.flatMap(_.handLevel))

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
        edited = edited,
        turn = turn,
        direction = direction,
        pivot = pivot,
        handHold = handHold,
        handLevel = handLevel
      )
    }

    val (aBar, aCount) = activeBeat match
      case Some(b) if b >= 0 =>
        val clamped = math.min(countTotal - 1, b)
        ((clamped / 8) + 1, MotionFootprints.countOf(clamped))
      case _ => (1, 0)

    val finished = finishHands(LeaderboardTable(figureName, rows, aBar, aCount, edits.customCategories, dancer))
    val pos      = capturedStartPosition(figureName)
    LeaderboardTable.withMoves(finished.copy(barStartPositions = finished.bars.map(b => b -> pos).toMap), edits)

/** Persistent user edits for the Leaderboard across figures. */
final case class LeaderboardEdits(
    byFigure: Map[String, Map[LeaderboardRowKey, LeaderboardRowEdit]] = Map.empty,
    barMoves: Map[String, Map[Int, String]] = Map.empty
):
  /** Sets (or with None clears) the Move name of a bar. */
  def setMove(figureName: String, bar: Int, move: Option[String]): LeaderboardEdits =
    val cur = barMoves.getOrElse(figureName, Map.empty)
    val upd = move.fold(cur - bar)(m => cur.updated(bar, m))
    copy(barMoves = if upd.isEmpty then barMoves - figureName else barMoves.updated(figureName, upd))
  def moveOf(figureName: String, bar: Int): Option[String] = barMoves.get(figureName).flatMap(_.get(bar))
  def get(figureName: String, key: LeaderboardRowKey): Option[LeaderboardRowEdit] =
    byFigure.get(figureName).flatMap(_.get(key))

  def set(figureName: String, key: LeaderboardRowKey, edit: LeaderboardRowEdit): LeaderboardEdits =
    val current = byFigure.getOrElse(figureName, Map.empty)
    val updated = if edit.isEmpty then current - key else current.updated(key, edit)
    if updated.isEmpty then copy(byFigure = byFigure - figureName)
    else copy(byFigure = byFigure.updated(figureName, updated))

  def resetFigure(figureName: String): LeaderboardEdits =
    LeaderboardEdits(byFigure - figureName, barMoves - figureName)

  def hasEdits(figureName: String): Boolean =
    byFigure.get(figureName).exists(_.values.exists(!_.isEmpty)) || barMoves.get(figureName).exists(_.nonEmpty)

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
  def exceptionPredicate(
      figureName: String,
      baseExceptions: FootstepReview.Exceptions = FootstepReview.NoExceptions,
      targetDancer: Dancer = Dancer.Leader
  ): FootstepReview.Exceptions =
    val figMap = byFigure.getOrElse(figureName, Map.empty)
    (dancer: Dancer, count: Int) =>
      if dancer != targetDancer then baseExceptions(dancer, count)
      else
        val overrides = figMap.collect { case (k, e) if k.count == count && e.exception.isDefined => e.exception.get }
        if overrides.nonEmpty then overrides.exists(identity)
        else baseExceptions(dancer, count)

object LeaderboardEdits:
  val Empty: LeaderboardEdits = LeaderboardEdits()
    val StorageKey: String         = "salsa-studio.leaderboard.edits.v1"
  val FollowerStorageKey: String = "salsa-studio.followerboard.edits.v1"
  def storageKey(dancer: Dancer): String =
    if dancer == Dancer.Leader then StorageKey else FollowerStorageKey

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
      e.turn.foreach(t => fields += ("t=" + t.fold("-")(_.toString)))
      e.direction.foreach(d => fields += ("d=" + LeaderboardDirection.encode(d)))
      e.pivot.foreach(p => fields += ("p=" + p.fold("-")(_.toString)))
      e.handHold.foreach(h => fields += ("hh=" + h.fold("-")(HandHoldChoice.value)))
      e.handLevel.foreach(l => fields += ("hl=" + LeaderboardHandLevel.encode(l)))
      lines += (esc(fig) + "\t" + key.bar + "\t" + key.count + "\t" + fields.result().mkString("|"))
    // per-bar Move names: count 0 marks a bar line (older decoders skip it)
    for (fig, moves) <- edits.barMoves.toVector.sortBy(_._1); (bar, m) <- moves.toVector.sortBy(_._1) do
      lines += (esc(fig) + "\t" + bar + "\t0\tm=" + esc(m))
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
                case (Some(bar), Some(0)) if bar >= 1 && fieldsRaw.startsWith("m=") =>
                  acc.setMove(unesc(figRaw), bar, Some(unesc(fieldsRaw.drop(2))))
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
                    note      = kv.get("n").map(unesc),
                    turn      = kv.get("t").flatMap(v => if v == "-" then Some(None) else v.toDoubleOption.map(Some(_))),
                    direction = kv.get("d").flatMap(LeaderboardDirection.decode),
                    pivot     = kv.get("p").flatMap(v => if v == "-" then Some(None) else v.toDoubleOption.map(Some(_))),
                    handHold  = kv.get("hh").flatMap(v => if v == "-" then Some(None) else HandHoldChoice.parse(v).map(Some(_))),
                    handLevel = kv.get("hl").flatMap(LeaderboardHandLevel.decode)
                  )
                  acc.set(unesc(figRaw), LeaderboardRowKey(bar, count), edit)
                case _ => acc
            case _ => acc
        }

/** The foot turn of a Leaderboard row in degrees (positive = counter-clockwise seen from above). The DSL has no
  * per-step foot rotation, so every step defaults to 0 degrees and a pause to no value; the real amount is entered on
  * the board.
  */
object LeaderboardTurn:
  /** "90", "90°", " -45 deg " parse to Some(Some(deg)); an empty text clears the value (Some(None)); garbage is None. */
  def parse(text: String): Option[Option[Double]] =
    val t = text.trim.replace("°", "").replace("deg", "").trim
    if t.isEmpty then Some(None)
    else t.replace(",", ".").toDoubleOption.filter(d => !d.isNaN && !d.isInfinite).map(Some(_))

  def label(turn: Option[Double]): String = turn.fold("—")(d => fmt(d) + "°")

  /** The text shown in the editable field (empty for no value). */
  def text(turn: Option[Double]): String = turn.fold("")(d => fmt(d) + "°")

  private def fmt(v: Double): String =
    val r = math.rint(v)
    if math.abs(v - r) < 1e-6 then r.toLong.toString else f"$v%.1f"

/** Previous / next bar on the Leaderboard, clamped to 1..bars. */
object LeaderboardNav:
  def step(current: Int, delta: Int, bars: Int): Int =
    val n = math.max(1, bars)
    math.max(1, math.min(n, current + delta))
  def canStep(current: Int, delta: Int, bars: Int): Boolean = step(current, delta, bars) != current

  /** The absolute beat (0-based, from the first bar of the clip) of a playback beat counted from the selected range's
    * first bar (the capture clock starts at count 1 of range.from); it wraps inside the range.
    */
  def absoluteBeat(relativeBeat: Int, rangeFrom: Int, rangeTo: Int): Int =
    val len = math.max(1, rangeTo - rangeFrom + 1) * 8
    Math.floorMod(relativeBeat, len) + (math.max(1, rangeFrom) - 1) * 8

/** Movement direction of a Leader step on the Leaderboard. */
enum LeaderboardDirection(val label: String, val shortLabel: String, val code: String):
  case Forward  extends LeaderboardDirection("Forward", "Fwd", "F")
  case Backward extends LeaderboardDirection("Backward", "Back", "B")
  case Left     extends LeaderboardDirection("Left", "Left", "L")
  case Right    extends LeaderboardDirection("Right", "Right", "R")

object LeaderboardDirection:
  val Choices: Vector[LeaderboardDirection] = values.toVector

  def parse(s: String): Option[LeaderboardDirection] =
    val t = Option(s).getOrElse("").trim.toLowerCase
    values.find(d => d.label.toLowerCase == t || d.shortLabel.toLowerCase == t || d.code.toLowerCase == t)

  def encode(d: Option[LeaderboardDirection]): String = d.fold("-")(_.code)

  def decode(s: String): Option[Option[LeaderboardDirection]] =
    if s == "-" then Some(None) else parse(s).map(Some(_))

  def defaultFor(step: Option[Step]): Option[LeaderboardDirection] = step.flatMap { s =>
    s.move match
      case Move.Forward               => Some(Forward)
      case Move.Back                  => Some(Backward)
      case Move.Cells(n) if n > 0     => Some(Forward)
      case Move.Cells(n) if n < 0     => Some(Backward)
      case Move.Side                  => Some(if s.foot == Foot.Left then Left else Right)
      case Move.SideCells(n) if n > 0 => Some(if s.foot == Foot.Left then Left else Right)
      case Move.SideCells(n) if n < 0 => Some(if s.foot == Foot.Left then Right else Left)
      case _                          => None
  }

/** Scrollable 2-bar viewport for the 3D Leaderboard whiteboard so text stays large and readable even on 4+ bar figures. */
final case class LeaderboardViewportWindow(
    topBar: Int,
    startBar: Int,
    endBar: Int,
    totalBars: Int,
    scrollable: Boolean,
    thumbTop: Double,
    thumbHeight: Double
):
  def label: String =
    if startBar == endBar then s"Phrase $startBar / $totalBars"
    else s"Phrases $startBar\u2013$endBar / $totalBars"

object LeaderboardViewport:
  /** Number of 8-count bars shown at once on the 3D whiteboard (2 bars = 16 rows). */
  val VisibleBars: Int = 2

  def maxTopBar(totalBars: Int): Int = math.max(1, math.max(1, totalBars) - VisibleBars + 1)

  def clampTopBar(topBar: Int, totalBars: Int): Int =
    math.max(1, math.min(maxTopBar(totalBars), topBar))

  def window(totalBars0: Int, topBar0: Int): LeaderboardViewportWindow =
    val total   = math.max(1, totalBars0)
    val top     = clampTopBar(topBar0, total)
    val end     = math.min(total, top + VisibleBars - 1)
    val scroll  = total > VisibleBars
    val thumbH  = if !scroll then 1.0 else VisibleBars.toDouble / total.toDouble
    val thumbT  = if !scroll then 0.0 else (top - 1).toDouble / total.toDouble
    LeaderboardViewportWindow(top, top, end, total, scroll, thumbT, thumbH)

  /** Shifts topBar only if activeBar falls outside the currently visible 2-bar window. */
  def followActive(currentTopBar: Int, activeBar: Int, totalBars: Int): Int =
    val w = window(totalBars, currentTopBar)
    val a = math.max(1, math.min(w.totalBars, activeBar))
    if a < w.startBar then clampTopBar(a, w.totalBars)
    else if a > w.endBar then clampTopBar(a - VisibleBars + 1, w.totalBars)
    else w.topBar

  /** Steps the viewport by delta bars (-1 or +1) like a scrollbar step. */
  def step(currentTopBar: Int, delta: Int, totalBars: Int): Int =
    clampTopBar(clampTopBar(currentTopBar, totalBars) + delta, totalBars)

  def canStep(currentTopBar: Int, delta: Int, totalBars: Int): Boolean =
    step(currentTopBar, delta, totalBars) != clampTopBar(currentTopBar, totalBars)

/** Where the interactive Leaderboard editor opens: centered when in the Leaderboard camera view, or docked on the right
  * side (leaving the dancers visible) from any other camera perspective.
  */
enum LeaderboardEditorPlacement(val cssClass: String):
  case Centered  extends LeaderboardEditorPlacement("centered")
  case SideRight extends LeaderboardEditorPlacement("side-right")

object LeaderboardEditorPlacement:
  def of(preset: CameraPreset, dancer: Dancer = Dancer.Leader): LeaderboardEditorPlacement =
    val ownPreset = if dancer == Dancer.Leader then CameraPreset.Leaderboard else CameraPreset.Followerboard
    if preset == ownPreset then Centered else SideRight


/** The Move of each bar (a section header row on the boards), e.g. Basic Step / Crossbody Lead. */
object LeaderboardBarMove:
  val Suggestions: Vector[String] = Vector(
    "Basic Step", "Crossbody Lead", "Spot Turn", "She Goes", "He Goes, She Goes",
    "Behind-the-Back Hand Change", "Inside Turn",
    "Cucaracha", "Guapea", "Right Turn", "Left Turn"
  )

  /** Defaults: the Crossbody Lead capture alternates Basic Step (bars 1, 3) and Crossbody Lead (bars 2, 4); Spot Turn
    * dances Basic Step (bar 1), Spot Turn (bar 2), Basic Step (bar 3); She Goes, He Goes, She Goes dances Basic Step
    * (bar 1), She Goes (bar 2), He Goes, She Goes (bar 3), Basic Step (bar 4); BasicStep is Basic Step; any other
    * figure defaults to its own name.
    */
  def defaultFor(figureName: String, bar: Int): String =
    val f = figureName.trim
    if f.equalsIgnoreCase("Crossbody Lead") then (if bar % 2 == 1 then "Basic Step" else "Crossbody Lead")
    else if f.equalsIgnoreCase("Spot Turn") then (if bar == 2 then "Spot Turn" else "Basic Step")
    else if f.equalsIgnoreCase("She Goes, He Goes, She Goes") then
      bar match
        case 2 => "She Goes"
        case 3 => "He Goes, She Goes"
        case _ => "Basic Step"
    else if f.equalsIgnoreCase("Behind-the-Back Hand Change, Spot Turn") then
      bar match
        case 2 => "Behind-the-Back Hand Change"
        case 3 => "Spot Turn"
        case _ => "Basic Step"
    else if f.equalsIgnoreCase("Inside Turn") then
      if bar % 2 == 1 then "Basic Step" else "Inside Turn"
    else if f.equalsIgnoreCase("BasicStep") || f.equalsIgnoreCase("Basic Step") then "Basic Step"
    else f

  def suggestions(custom: Iterable[String]): Vector[String] =
    (Suggestions ++ custom.map(_.trim).filter(_.nonEmpty)).distinct

/** Automatic Direction and Turn of captured steps: each placed foot is compared with the previous print of the same foot.
  * Direction: the displacement in the dancer's frame (forward = (0, 1) rotated by the dancer's yaw, right = (-f.z, f.x))
  * above MinStep metres, classified by its larger component. Turn: the wrapped yaw change of the foot in degrees
  * (+ = counter-clockwise from above), tracking noise below NoiseDegrees snapped to 0, rounded to RoundDegrees.
  */
object CapturedStepAnalysis:
  final case class Auto(direction: Option[LeaderboardDirection], turn: Double, moved: Double = 1.0)
  val MinStep: Double      = 0.09
  val NoiseDegrees: Double = 8.0
  val RoundDegrees: Double = 5.0

  def wrapDegrees(d: Double): Double =
    val w = ((d + 180.0) % 360.0 + 360.0) % 360.0 - 180.0
    if w == -180.0 then 180.0 else w

  def turnOf(prevYaw: Double, yaw: Double): Double =
    val d = wrapDegrees(math.toDegrees(yaw - prevYaw))
    if math.abs(d) < NoiseDegrees then 0.0 else math.round(d / RoundDegrees) * RoundDegrees

  def directionOf(delta: Vec2, dancerYaw: Double): Option[LeaderboardDirection] =
    if delta.length < MinStep then None
    else
      val f  = Vec2(0, 1).rotated(dancerYaw)
      val r  = Vec2(-f.z, f.x)
      val fw = delta.x * f.x + delta.z * f.z
      val rt = delta.x * r.x + delta.z * r.z
      if math.abs(fw) >= math.abs(rt) then Some(if fw > 0 then LeaderboardDirection.Forward else LeaderboardDirection.Backward)
      else Some(if rt > 0 then LeaderboardDirection.Right else LeaderboardDirection.Left)

  /** Category of a captured count by the dancer's own FootstepRule: no foot = Pause; the foot turning on the spot =
    * Turn; the rule's rock counts (2 and 6: Leader R / L, Follower L / R) with the expected foot = Rock; else Step.
    */
  def categoryOf(dancer: Dancer, count: Int, foot: Option[Foot], auto: Option[Auto]): String = foot match
    case None => "Pause"
    case Some(f) =>
      val onSpot = auto.exists(a => a.moved < MinStep && a.turn != 0.0)
      val rockCount = (count == 2 || count == 6) &&
        FootstepRule.numberOfCount(count).exists(n => FootstepRule.expectedFoot(dancer, n) == f)
      if onSpot then "Turn" else if rockCount then "Rock" else "Step"

  /** Auto values per beat for one dancer's (non-stance) prints. */
  def analyze(prints: Vector[Footprint]): Map[Int, Auto] =
    val byBeat = prints.flatMap(p => p.beats.map(b => b -> p)).sortBy(_._1)
    var last = Map.empty[Foot, Footprint]
    val out  = Map.newBuilder[Int, Auto]
    for (b, p) <- byBeat do
      last.get(p.foot) match
        case Some(prev) => out += b -> Auto(directionOf(p.center - prev.center, prev.dancerYaw), turnOf(prev.yaw, p.yaw), (p.center - prev.center).length)
        case None       => out += b -> Auto(None, 0.0)
      last = last.updated(p.foot, p)
    out.result()

  /** Maximum floor drift (m) of the supporting foot across one count to still count as an on-floor Pivot. */
  val MaxPivotDrift: Double = 0.35

  private def otherFoot(f: Foot): Foot = if f == Foot.Left then Foot.Right else Foot.Left

  /** Automatic supporting-foot Pivot (degrees, + = CCW, - = CW) per beat from captured SoleMarks.
    * On a step count, the supporting foot is the foot opposite the stepping foot; on a pause count, it is the foot
    * that stepped most recently (currently bearing weight).
    */
  def analyzePivots(
      dancer: Dancer,
      totalCounts: Int,
      footByBeat: Map[Int, Foot],
      soleAt: (Foot, Int) => Option[SoleMark]
  ): Map[Int, Double] =
    var lastWeight: Option[Foot] = None
    val out = Map.newBuilder[Int, Double]
    for beat <- 0 until totalCounts do
      val support: Option[Foot] = footByBeat.get(beat) match
        case Some(stepping) =>
          val sup = otherFoot(stepping)
          lastWeight = Some(stepping)
          Some(sup)
        case None =>
          lastWeight.orElse {
            // fallback: lower foot on the floor
            (soleAt(Foot.Left, beat), soleAt(Foot.Right, beat)) match
              case (Some(l), Some(r)) => Some(if l.soleY <= r.soleY then Foot.Left else Foot.Right)
              case (Some(_), None)    => Some(Foot.Left)
              case (None, Some(_))    => Some(Foot.Right)
              case _                  => None
          }
      val pivotOpt: Option[Double] =
        if beat == 0 then support.flatMap(sf => soleAt(sf, 0).map(_ => 0.0))
        else
          support.flatMap { sf =>
            for prev <- soleAt(sf, beat - 1); curr <- soleAt(sf, beat) yield
              if (curr.center - prev.center).length < MaxPivotDrift then turnOf(prev.yaw, curr.yaw)
              else 0.0
          }
      pivotOpt.foreach(p => out += beat -> p)
    out.result()
