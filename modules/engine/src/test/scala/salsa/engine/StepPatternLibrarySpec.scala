package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import salsa.dsl.{Dancer, Foot}

class StepPatternLibrarySpec extends AnyFunSuite:
  import LeaderboardDirection.*

  /** (count, category, foot, direction, pivot) */
  type C = (Int, String, Option[Foot], Option[LeaderboardDirection], Double)
  val L = Some(Foot.Left)
  val Rt = Some(Foot.Right)

  def rows(cs: Vector[C], bar: Int = 1): Vector[LeaderboardRow] =
    cs.map { (cnt, cat, foot, dir, piv) =>
      LeaderboardRow(bar = bar, count = cnt, beat = (bar - 1) * 8 + cnt - 1, stepNumber = None, category = cat, foot = foot,
        expectedFoot = None, exception = false, ruleStatus = LeaderboardRuleStatus.Valid, note = "", edited = false,
        pivot = Some(piv), direction = dir)
    }

  def leaderBasic(shift: Option[LeaderboardDirection] = None): Vector[C] = Vector(
    (1, "Step", L, Some(Forward), 0), (2, "Rock", Rt, None, 0), (3, "Step", L, Some(Backward), 0), (4, "Pause", None, None, 0),
    (5, "Step", Rt, Some(Backward), 0), (6, "Rock", L, None, 0), (7, "Step", Rt, Some(Forward), 0), (8, "Pause", None, None, 0))

  val followerBasic: Vector[C] = Vector(
    (1, "Step", Rt, Some(Backward), 0), (2, "Rock", L, None, 0), (3, "Step", Rt, Some(Forward), 0), (4, "Pause", None, None, 0),
    (5, "Step", L, Some(Forward), 0), (6, "Rock", Rt, None, 0), (7, "Step", L, Some(Backward), 0), (8, "Pause", None, None, 0))

  val leaderSide: Vector[C] = Vector(
    (1, "Step", L, Some(Left), 0), (2, "Rock", Rt, None, 0), (3, "Step", L, Some(Right), 0), (4, "Pause", None, None, 0),
    (5, "Step", Rt, Some(Right), 0), (6, "Rock", L, None, 0), (7, "Step", Rt, Some(Left), 0), (8, "Pause", None, None, 0))

  def name(cs: Vector[C], d: Dancer = Dancer.Leader): String = StepPatternLibrary.recognize(rows(cs), d).name

  test("library contains the canonical basic steps and is extensible by named entries") {
    val names = StepPatternLibrary.Patterns.map(_.name)
    for n <- Seq("Basic Step", "Side Step", "Back Basic", "Butterfly (Mariposa)", "Guapea", "Right Turn", "Left Turn", "Crossbody Lead") do
      assert(names.contains(n), n)
    assert(names.distinct.size == names.size)
    assert(StepPatternLibrary.Patterns.forall(_.counts.map(_.count) == (1 to 8).toVector))
    assert(StepPatternLibrary.Patterns.find(_.name == "Side Step").exists(_.aliases.contains("Cucaracha")))
  }

  test("Basic Step (Library of Dance leader and mirrored follower)") {
    assert(name(leaderBasic()) == "Basic Step")
    assert(name(followerBasic, Dancer.Follower) == "Basic Step")
    // first count of a clip without previous print has no direction
    assert(name(leaderBasic().updated(0, (1, "Step", L, None, 0))) == "Basic Step")
  }

  test("Side Step / Cucaracha: side basic footwork") {
    assert(name(leaderSide) == "Side Step")
    val followerSide: Vector[C] = Vector(
      (1, "Step", Rt, Some(Right), 0), (2, "Rock", L, None, 0), (3, "Step", Rt, Some(Left), 0), (4, "Pause", None, None, 0),
      (5, "Step", L, Some(Left), 0), (6, "Rock", Rt, None, 0), (7, "Step", L, Some(Right), 0), (8, "Pause", None, None, 0))
    assert(name(followerSide, Dancer.Follower) == "Side Step")
  }

  test("Back Basic: L back on 1, R forward on 5") {
    val back: Vector[C] = Vector(
      (1, "Step", L, Some(Backward), 0), (2, "Rock", Rt, None, 0), (3, "Step", L, Some(Forward), 0), (4, "Pause", None, None, 0),
      (5, "Step", Rt, Some(Forward), 0), (6, "Rock", L, None, 0), (7, "Step", Rt, Some(Backward), 0), (8, "Pause", None, None, 0))
    assert(name(back) == "Back Basic")
  }

  test("Guapea: L back on 1, R sideways on 5") {
    val g: Vector[C] = Vector(
      (1, "Step", L, Some(Backward), 0), (2, "Rock", Rt, None, 0), (3, "Step", L, Some(Forward), 0), (4, "Pause", None, None, 0),
      (5, "Step", Rt, Some(Right), 0), (6, "Rock", L, None, 0), (7, "Step", Rt, Some(Left), 0), (8, "Pause", None, None, 0))
    assert(name(g) == "Guapea")
  }

  test("Butterfly (Mariposa): side basic with a floor pivot in the second half") {
    val b = leaderSide.map {
      case (5, c, f, d, _) => (5, c, f, d, -60.0)
      case (6, c, f, d, _) => (6, c, f, d, -45.0)
      case (7, c, f, d, _) => (7, c, f, d, -45.0)
      case x               => x
    }
    assert(name(b) == "Butterfly (Mariposa)")
  }

  test("Crossbody Lead (Library of Dance leader bar 2: Turn L +90 on 6)") {
    val cb: Vector[C] = Vector(
      (1, "Step", L, Some(Forward), 0), (2, "Rock", Rt, None, 0), (3, "Step", L, Some(Backward), 0), (4, "Pause", None, None, 0),
      (5, "Step", Rt, Some(Backward), 0), (6, "Turn", L, None, 90), (7, "Step", Rt, Some(Forward), 0), (8, "Pause", None, None, 90))
    assert(name(cb) == "Crossbody Lead")
  }

  test("Inside Turn (Library of Dance leader bar 2)") {
    val it: Vector[C] = Vector(
      (1, "Step", L, Some(Forward), 0), (2, "Rock", Rt, None, 0), (3, "Step", L, Some(Backward), 0), (4, "Pause", None, None, 0),
      (5, "Step", Rt, Some(Forward), -90), (6, "Rock", L, None, -90), (7, "Step", Rt, Some(Forward), 0), (8, "Pause", None, None, 0))
    assert(name(it) == "Inside Turn")
  }

  test("Right Turn and Left Turn: sustained pivot through the bar") {
    val right = leaderBasic().map((cnt, c, f, d, _) => (cnt, c, f, d, -45.0))
    val left  = leaderBasic().map((cnt, c, f, d, _) => (cnt, c, f, d, 45.0))
    assert(name(right) == "Right Turn")
    assert(name(left) == "Left Turn")
  }

  test("a bar without steps is not given a step name") {
    val empty = (1 to 8).toVector.map(i => (i, "Pause", None, None, 0.0))
    assert(name(empty) == StepPatternLibrary.NoSteps)
  }

  // ---- Bar headers of YouTube clip boards ----

  def clipTable(key: String, bars: Vector[Vector[C]], dancer: Dancer = Dancer.Leader): LeaderboardTable =
    val rs = bars.zipWithIndex.flatMap((b, i) => rows(b, i + 1))
    LeaderboardTable.withMoves(LeaderboardTable(key, rs, dancer = dancer), LeaderboardEdits.Empty)

  val ddKey = "yt:dance_dojo_on1:01 \u00b7 Dance Dojo \u00b7 Basic Salsa Steps for Beginners On1 - Side Basic & Front-Back Basic"

  test("YouTube clip bar headers show the step recognized in each bar, never the yt: key or video title") {
    val t = clipTable(ddKey, Vector(leaderBasic(), leaderBasic(), leaderSide, leaderSide))
    assert(t.bars == Vector(1, 2, 3, 4))
    assert(t.moveOf(1) == "Basic Step")
    assert(t.moveOf(3) == "Side Step")
    for b <- t.bars do
      assert(!t.moveOf(b).contains("yt:"), t.moveOf(b))
      assert(!t.barHeaderLabel(b).contains("yt:"), t.barHeaderLabel(b))
      assert(!t.barHeaderLabel(b).contains("Dance Dojo"), t.barHeaderLabel(b))
    val withState = t.copy(barStartPositions = Map(1 -> Some(salsa.dsl.Position.Open)))
    assert(withState.barHeaderLabel(1) == "Basic Step \u00b7 Open")
    assert(withState.barHeaderLabel(3) == "Side Step \u00b7 Open" || withState.barStartStateLabel(3).isEmpty)
  }

  test("works for every YouTube author: Yant y Polina, jose lunares 2, Dance Dojo, further Library of Dance clips") {
    val keys = YoutubeTrainingClips.All.map(YoutubeClipBoard.boardKey)
    assert(keys.nonEmpty)
    for k <- keys do
      val t = clipTable(k, Vector(leaderSide, leaderBasic()))
      assert(t.moveOf(1) == "Side Step", k)
      assert(t.moveOf(2) == "Basic Step", k)
      assert(!t.barHeaderLabel(1).contains("yt:"), k)
    // extra-batch clips (Dance Dojo, further Library of Dance) join the catalog once their index is loaded
    val dd = clipTable("yt:dance_dojo_on1:01 \u00b7 Dance Dojo \u00b7 Side Basic", Vector(leaderSide))
    assert(dd.moveOf(1) == "Side Step")
    val more = clipTable("yt:library_of_dance_more:tin \u00b7 Library of Dance \u00b7 Arch Turn", Vector(leaderBasic()))
    assert(more.moveOf(1) == "Basic Step")
  }

  test("a hand-renamed bar keeps Marko's own Move name") {
    val edits = LeaderboardEdits.Empty.setMove(ddKey, 2, Some("Mein Schritt"))
    val rs = rows(leaderBasic(), 1) ++ rows(leaderSide, 2)
    val t = LeaderboardTable.withMoves(LeaderboardTable(ddKey, rs), edits)
    assert(t.moveOf(1) == "Basic Step")
    assert(t.moveOf(2) == "Mein Schritt")
  }

  test("Library of Dance takes and DSL figures keep their existing bar Move defaults") {
    val cb = clipTable("Crossbody Lead", Vector(leaderBasic(), leaderBasic(), leaderBasic(), leaderBasic()))
    assert(cb.bars.map(cb.moveOf) == Vector("Basic Step", "Crossbody Lead", "Basic Step", "Crossbody Lead"))
    val st = clipTable("Spot Turn", Vector(leaderBasic(), leaderBasic(), leaderBasic()))
    assert(st.bars.map(st.moveOf) == Vector("Basic Step", "Spot Turn", "Basic Step"))
  }

  test("board title never shows the raw yt: prefix") {
    for c <- YoutubeTrainingClips.All do
      assert(!YoutubeClipBoard.displayName(YoutubeClipBoard.boardKey(c)).startsWith("yt:"), c.id)
      assert(!YoutubeClipBoard.displayName(c.id).startsWith("yt:"), c.id)
  }
