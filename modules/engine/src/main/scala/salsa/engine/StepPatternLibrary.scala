package salsa.engine

import salsa.dsl.{Dancer, Foot}

/** One count of a canonical 8-count step pattern, written in the LEADER's frame (On1: leader steps L-R-L / R-L-R).
  *
  * @param direction
  *   expected direction of a moving step; None = in place / no direction expected (rock, pause) or unknown
  * @param pivot
  *   expected supporting-foot floor pivot: 0 = none, +1 = counter-clockwise (left), -1 = clockwise (right), None = don't care
  */
final case class StepPatternCount(
    count: Int,
    category: String,
    foot: Option[Foot],
    direction: Option[LeaderboardDirection] = None,
    pivot: Option[Int] = None
)

/** A named canonical 8-count step / figure pattern of the Step Pattern Library. */
final case class StepPattern(name: String, counts: Vector[StepPatternCount], aliases: Vector[String] = Vector.empty)

/** Result of matching one bar against the library. */
final case class StepPatternMatch(name: String, score: Double, runnerUp: Option[(String, Double)] = None)

/** Step Pattern Library: canonical 8-count Salsa On1 step patterns, grounded in the known Library of Dance captures
  * (BasicStep, Crossbody Lead, Spot Turn, Inside Turn, She Goes, Behind-the-Back Hand Change) and the canonical basic
  * steps (Side Basic / Cucaracha, Back Basic, Guapea). Every 8-count bar of any video (Dance Dojo, Yant y Polina,
  * jose lunares 2, Library of Dance) is matched count by count (category, foot, direction, pivot) against these entries;
  * the best entry names the step danced in that bar.
  *
  * Adding a new reference pattern = adding one [[StepPattern]] to [[Patterns]].
  */
object StepPatternLibrary:
  import LeaderboardDirection.{Forward as F, Backward as B, Left as L, Right as R}
  private val LF = Some(Foot.Left)
  private val RF = Some(Foot.Right)

  val BasicStep: String          = "Basic Step"
  val SideStep: String           = "Side Step"
  val BackBasic: String          = "Back Basic"
  val Cucaracha: String          = "Cucaracha"
  val Butterfly: String          = "Butterfly (Mariposa)"
  val Guapea: String             = "Guapea"
  val RightTurn: String          = "Right Turn"
  val LeftTurn: String           = "Left Turn"
  val CrossbodyLead: String      = "Crossbody Lead"
  val SpotTurn: String           = "Spot Turn"
  val InsideTurn: String         = "Inside Turn"
  /** Shown when a bar has no recognized steps at all (no foot placed on any count). */
  val NoSteps: String            = "\u2014"

  private def c(count: Int, cat: String, foot: Option[Foot], dir: Option[LeaderboardDirection] = None, piv: Option[Int] = Some(0)) =
    StepPatternCount(count, cat, foot, dir, piv)

  /** Forward-back basic (Library of Dance BasicStep, bars 2-4): L forward, rock, L back, pause, R back, rock, R forward, pause. */
  private val basicCounts = Vector(
    c(1, "Step", LF, Some(F)), c(2, "Rock", RF), c(3, "Step", LF, Some(B)), c(4, "Pause", None),
    c(5, "Step", RF, Some(B)), c(6, "Rock", LF), c(7, "Step", RF, Some(F)), c(8, "Pause", None)
  )

  /** Side basic: L to the left, rock, L back, pause, R to the right, rock, R back, pause. */
  private val sideCounts = Vector(
    c(1, "Step", LF, Some(L)), c(2, "Rock", RF), c(3, "Step", LF, Some(R)), c(4, "Pause", None),
    c(5, "Step", RF, Some(R)), c(6, "Rock", LF), c(7, "Step", RF, Some(L)), c(8, "Pause", None)
  )

  val Patterns: Vector[StepPattern] = Vector(
    StepPattern(BasicStep, basicCounts),
    // Side Step and Cucaracha share the side-basic footwork; Side Step is the library name, Cucaracha its alias.
    StepPattern(SideStep, sideCounts, aliases = Vector(Cucaracha)),
    StepPattern(
      BackBasic,
      Vector(
        c(1, "Step", LF, Some(B)), c(2, "Rock", RF), c(3, "Step", LF, Some(F)), c(4, "Pause", None),
        c(5, "Step", RF, Some(F)), c(6, "Rock", LF), c(7, "Step", RF, Some(B)), c(8, "Pause", None)
      )
    ),
    // Butterfly / Mariposa: side basic footwork while the partners circle; the leader turns on the floor (pivot) in the
    // second half, unlike the plain Side Step.
    StepPattern(
      Butterfly,
      Vector(
        c(1, "Step", LF, Some(L), None), c(2, "Rock", RF, None, None), c(3, "Step", LF, Some(R), None), c(4, "Pause", None, None),
        c(5, "Step", RF, Some(R), Some(-1)), c(6, "Rock", LF, None, Some(-1)), c(7, "Step", RF, Some(L), Some(-1)), c(8, "Pause", None, None)
      )
    ),
    // Guapea (DSL Guapea): L back on 1, R sideways on 5.
    StepPattern(
      Guapea,
      Vector(
        c(1, "Step", LF, Some(B)), c(2, "Rock", RF), c(3, "Step", LF, Some(F)), c(4, "Pause", None),
        c(5, "Step", RF, Some(R)), c(6, "Rock", LF), c(7, "Step", RF, Some(L)), c(8, "Pause", None)
      )
    ),
    // Crossbody Lead (Library of Dance, leader bar 2): basic footwork, leader pivots left (+90) on 6.
    StepPattern(
      CrossbodyLead,
      Vector(
        c(1, "Step", LF, Some(F)), c(2, "Rock", RF), c(3, "Step", LF, Some(B)), c(4, "Pause", None),
        c(5, "Step", RF, Some(B)), c(6, "Turn", LF, None, Some(1)), c(7, "Step", RF, Some(F)), c(8, "Pause", None, None)
      )
    ),
    // Inside Turn (Library of Dance, leader bar 2): R forward turning right (-90) on 5, pivot continues on 6.
    StepPattern(
      InsideTurn,
      Vector(
        c(1, "Step", LF, Some(F)), c(2, "Rock", RF), c(3, "Step", LF, Some(B)), c(4, "Pause", None),
        c(5, "Step", RF, Some(F), Some(-1)), c(6, "Rock", LF, None, Some(-1)), c(7, "Step", RF, Some(F)), c(8, "Pause", None)
      )
    ),
    // Spot Turn (Library of Dance, follower bar 2 mirrored into the leader frame): turns on the spot in the second half.
    StepPattern(
      SpotTurn,
      Vector(
        c(1, "Step", LF, Some(F)), c(2, "Rock", RF), c(3, "Step", LF, Some(B)), c(4, "Pause", None, None, Some(1)),
        c(5, "Step", RF, Some(B), Some(1)), c(6, "Turn", LF, None, Some(1)), c(7, "Step", RF, Some(B), Some(1)), c(8, "Pause", None, None, Some(1))
      )
    ),
    // Right / Left Turn of the dancer on the board: basic footwork with a sustained floor pivot in one direction.
    StepPattern(
      RightTurn,
      Vector(
        c(1, "Step", LF, None, Some(-1)), c(2, "Rock", RF, None, Some(-1)), c(3, "Step", LF, None, Some(-1)), c(4, "Pause", None, None, Some(-1)),
        c(5, "Step", RF, None, Some(-1)), c(6, "Rock", LF, None, Some(-1)), c(7, "Step", RF, None, Some(-1)), c(8, "Pause", None, None, Some(-1))
      )
    ),
    StepPattern(
      LeftTurn,
      Vector(
        c(1, "Step", LF, None, Some(1)), c(2, "Rock", RF, None, Some(1)), c(3, "Step", LF, None, Some(1)), c(4, "Pause", None, None, Some(1)),
        c(5, "Step", RF, None, Some(1)), c(6, "Rock", LF, None, Some(1)), c(7, "Step", RF, None, Some(1)), c(8, "Pause", None, None, Some(1))
      )
    )
  )

  /** Minimum floor pivot (degrees) counted as a pivot in one direction. */
  val PivotDegrees: Double = 30.0

  private def otherFoot(f: Foot): Foot = if f == Foot.Left then Foot.Right else Foot.Left

  private def mirrorDirection(d: LeaderboardDirection): LeaderboardDirection = d match
    case LeaderboardDirection.Forward  => LeaderboardDirection.Backward
    case LeaderboardDirection.Backward => LeaderboardDirection.Forward
    case LeaderboardDirection.Left     => LeaderboardDirection.Right
    case LeaderboardDirection.Right    => LeaderboardDirection.Left

  /** A follower row mirrored into the leader frame: feet swapped, forward/back and left/right swapped, pivot sign flipped
    * (the follower faces the leader, and her Basic Step is the leader's mirrored).
    */
  private def leaderFrame(row: LeaderboardRow, dancer: Dancer): LeaderboardRow =
    if dancer == Dancer.Leader then row
    else
      row.copy(
        foot = row.foot.map(otherFoot),
        direction = row.direction.map(mirrorDirection),
        pivot = row.pivot.map(p => -p)
      )

  private def pivotClass(p: Option[Double]): Int =
    p match
      case Some(v) if v >= PivotDegrees  => 1
      case Some(v) if v <= -PivotDegrees => -1
      case _                             => 0

  private def normCategory(cat: String): String =
    val t = cat.trim.toLowerCase
    if t == "tap" || t == "tipp" then "step" else t

  private def countScore(p: StepPatternCount, row: LeaderboardRow): (Double, Double) =
    var s = 0.0
    var w = 0.0
    // category
    w += 1.0
    val pc = normCategory(p.category)
    val rc = normCategory(row.category)
    if pc == rc then s += 1.0
    else if (pc == "rock" && rc == "step") || (pc == "step" && rc == "rock") then s += 0.25
    else if (pc == "turn" && rc == "step") || (pc == "step" && rc == "turn") then s += 0.5
    // foot (only where the pattern places a foot)
    p.foot.foreach { pf =>
      w += 0.5
      row.foot.foreach(rf => if rf == pf then s += 0.5)
    }
    // direction of moving steps
    if pc == "step" then
      p.direction.foreach { pd =>
        w += 2.0
        row.direction match
          case Some(rd) if rd == pd => s += 2.0
          case Some(_)              => ()
          case None                 => s += 0.6 // no measurable displacement: weak, neutral evidence
      }
    // pivot
    p.pivot.foreach { pp =>
      w += 1.5
      if pivotClass(row.pivot) == pp then s += 1.5
    }
    (s, w)

  /** Similarity in [0, 1] of a bar's rows (already in the leader frame) to a pattern. */
  def similarity(pattern: StepPattern, rows: Vector[LeaderboardRow]): Double =
    val byCount = rows.map(r => r.count -> r).toMap
    var s       = 0.0
    var w       = 0.0
    for p <- pattern.counts; row <- byCount.get(p.count) do
      val (cs, cw) = countScore(p, row)
      s += cs
      w += cw
    if w <= 0.0 then 0.0 else s / w

  /** Matches one bar's rows against the library. Follower rows are mirrored into the leader frame first. */
  def recognize(barRows: Vector[LeaderboardRow], dancer: Dancer): StepPatternMatch =
    val rows = barRows.map(leaderFrame(_, dancer))
    if rows.isEmpty || rows.forall(r => r.foot.isEmpty && normCategory(r.category) == "pause") then
      StepPatternMatch(NoSteps, 0.0)
    else
      val scored = Patterns.map(p => p.name -> similarity(p, rows)).sortBy(-_._2)
      val best   = scored.head
      StepPatternMatch(best._1, best._2, scored.drop(1).headOption)

  /** Recognized step name of one bar of a board table. */
  def recognizedStep(table: LeaderboardTable, bar: Int): String =
    recognize(table.rows.filter(_.bar == bar), table.dancer).name

  /** True for the internal board key of a YouTube training clip ("yt:..."), which must never be shown as a label. */
  def isInternalClipKey(figureName: String): Boolean =
    figureName != null && figureName.trim.startsWith("yt:")

  /** Bar header move names for a YouTube clip board: every bar not renamed by hand shows the step recognized in THAT bar. */
  def withRecognizedBarMoves(t: LeaderboardTable): LeaderboardTable =
    if !isInternalClipKey(t.figureName) then t
    else
      val moves = t.bars.map { b =>
        val edited = t.editedBarMoves.contains(b)
        b -> (if edited then t.barMoves.getOrElse(b, recognizedStep(t, b)) else recognizedStep(t, b))
      }.toMap
      t.copy(barMoves = moves)
