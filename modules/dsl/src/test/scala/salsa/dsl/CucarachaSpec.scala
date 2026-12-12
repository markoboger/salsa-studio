package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Cucaracha (first draft): L side 1 cell, R rock, L home, pause, R side 1 cell, L rock, R home, pause. */
class CucarachaSpec extends AnyFunSuite with Matchers:
  private val Tol  = 1e-9
  private val Cell = Timeline.CellSize
  private val Home = Timeline.HalfStance
  private val Off  = Position.Closed.footOffset(Dancer.Follower).x // closed: her feet are shifted 0.10 m towards her left

  private val t = Timeline.compileOrThrow(Cucaracha.figure(Position.Closed))

  private def local(d: Dancer, f: Foot): Vector[Vec2] = t.frames.map(_.dancer(d).foot(f))
  private def xs(d: Dancer, f: Foot): Vector[Double] = local(d, f).map(_.x)
  private def near(actual: Vector[Double], expected: Vector[Double]) =
    actual.size shouldBe expected.size
    actual.zip(expected).zipWithIndex.foreach { case ((a, e), i) => withClue("count " + (i + 1) + ": ") { a shouldBe e +- Tol } }

  test("one valid 8-count named Cucaracha, no stance, with the steps L R L . R L R . and pauses on 4 and 8") {
    val fig = Cucaracha.figure(Position.Closed)
    fig.name shouldBe "Cucaracha"
    fig.counts shouldBe 8
    fig.stance shouldBe Vector.empty
    Validation.validate(fig) shouldBe Nil
    Cucaracha.Counts.map { case s: Step => Some(s.foot); case _ => None } shouldBe
      Vector(Some(LF), Some(RF), Some(LF), None, Some(RF), Some(LF), Some(RF), None)
    for p <- List(Position.Closed, Position.Open, Position.HalfOpen, Position.Cuddle); timing <- Timing.values do
      withClue(p.toString + " " + timing) { Timeline.compile(Cucaracha.figure(Position.Closed).startingFrom(p), timing).isRight shouldBe true }
  }

  test("the side step is one grid cell (0.24 m) from home, forward/back stays 0") {
    Timeline.target(LF.sideCells(1), Vec2(0.11, 0.5)) shouldBe Vec2(Home + Cell, 0.0)
    Timeline.target(RF.sideCells(1), Vec2(-0.11, -0.5)) shouldBe Vec2(-Home - Cell, 0.0)
    Timeline.target(LF.sideCells(2), Vec2.Zero) shouldBe Vec2(Home + 2 * Cell, 0.0)
  }

  test("leader feet per count (dancer-local x, left positive): L out on 1 and back on 3, R out on 5 and back on 7; z always 0") {
    near(xs(Dancer.Leader, LF), Vector(Home + Cell, Home + Cell, Home, Home, Home, Home, Home, Home))
    near(xs(Dancer.Leader, RF), Vector(-Home, -Home, -Home, -Home, -Home - Cell, -Home - Cell, -Home, -Home))
    for f <- Foot.values; p <- local(Dancer.Leader, f) do p.z shouldBe 0.0 +- Tol
  }

  test("follower, in HER own facing: R foot one cell to HER right on 1 and home on 3, L foot one cell to HER left on 5 and home on 7") {
    // her local x is positive to HER left; her feet carry the closed offset
    near(xs(Dancer.Follower, RF), Vector(-Home - Cell + Off, -Home - Cell + Off, -Home + Off, -Home + Off, -Home + Off, -Home + Off, -Home + Off, -Home + Off))
    near(xs(Dancer.Follower, LF), Vector(Home + Off, Home + Off, Home + Off, Home + Off, Home + Cell + Off, Home + Cell + Off, Home + Off, Home + Off))
    for f <- Foot.values; p <- local(Dancer.Follower, f) do p.z shouldBe 0.0 +- Tol
    // her first step is the RIGHT foot to the right (count 1), the second the LEFT foot to the left (count 5): the opposite of him
    t.frames(0).follower.step shouldBe Some(RF.sideCells(1))
    t.frames(4).follower.step shouldBe Some(LF.sideCells(1))
    t.frames(0).follower.foot(RF).x should be < t.frames(7).follower.foot(RF).x // right = negative local x
    t.frames(4).follower.foot(LF).x should be > t.frames(7).follower.foot(LF).x // left = positive local x
  }

  test("face to face she travels to the same side of the room as he does: her R on 1 with his L on 1, her L on 5 with his R on 5") {
    def d(dancer: Dancer, foot: Foot, k: Int) = t.frames(k).dancer(dancer).worldFoot(foot) - t.frames(7).dancer(dancer).worldFoot(foot)
    val leaderL1   = d(Dancer.Leader, LF, 0);   val followerR1 = d(Dancer.Follower, RF, 0)
    val leaderR5   = d(Dancer.Leader, RF, 4);   val followerL5 = d(Dancer.Follower, LF, 4)
    for v <- List(leaderL1, followerR1, leaderR5, followerL5) do { v.x shouldBe 0.0 +- Tol; math.abs(v.z) shouldBe Cell +- Tol }
    math.signum(leaderL1.z) shouldBe math.signum(followerR1.z) // count 1: same side
    math.signum(leaderR5.z) shouldBe math.signum(followerL5.z) // count 5: same side
    math.signum(leaderL1.z) shouldBe -math.signum(leaderR5.z)  // and the two sides differ
  }

  test("the loop closes: after count 8 every foot of both dancers is where it was before count 1 (feet together at home), same weight") {
    for d <- Dancer.values; f <- Foot.values do
      t.frame(-1).dancer(d).foot(f) shouldBe t.frames(7).dancer(d).foot(f) // cyclic: before count 1 is after count 8
      t.frames(7).dancer(d).foot(f) shouldBe (Timeline.home(f) + Position.Closed.footOffset(d))
    t.frames(7).leader.weight shouldBe Validation.LeaderStartWeight
    t.frames(7).follower.weight shouldBe Validation.LeaderStartWeight.other
    t.frames(7).leader.worldFoot(LF) shouldBe t.frames(3).leader.worldFoot(LF)
    t.frames(7).leader.worldFoot(RF) shouldBe t.frames(3).leader.worldFoot(RF) // 4 and 8 are the same feet-together stance
  }

  test("weight: leader L R L L R L R R, follower the opposite foot each count; the pauses keep the weight") {
    val lw = Vector(LF, RF, LF, LF, RF, LF, RF, RF)
    t.frames.map(_.leader.weight) shouldBe lw
    t.frames.map(_.follower.weight) shouldBe lw.map(_.other)
    t.frames(1).leader.step shouldBe Some(RF.rock)
    t.frames(5).leader.step shouldBe Some(LF.rock)
    t.frames(2).leader.step shouldBe Some(LF.home)
    t.frames(6).leader.step shouldBe Some(RF.home)
  }

  test("the feet never collide: every shoe pair is at least a shoe width (0.09 m) apart sideways, on every count") {
    val Width = 0.09
    for fr <- t.frames do
      val lead = Foot.values.toList.map(f => fr.leader.worldFoot(f))
      val foll = Foot.values.toList.map(f => fr.follower.worldFoot(f))
      math.abs(lead(0).z - lead(1).z) should be >= Width // his own feet
      math.abs(foll(0).z - foll(1).z) should be >= Width // her own feet
      // their shoes overlap in x, so the sideways gap decides
      for a <- lead; b <- foll do withClue("count " + fr.count + ": ") { math.abs(a.z - b.z) should be >= (Width - 1e-9) }
  }

  test("the partners stay face to face at the same distance: the body anchors do not move in this figure") {
    for f <- t.frames do
      (f.leader.placement.anchor - f.follower.placement.anchor).length shouldBe 0.30 +- Tol
  }
