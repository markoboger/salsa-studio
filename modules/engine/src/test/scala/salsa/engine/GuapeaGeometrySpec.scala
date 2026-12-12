package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Guapea in the engine: the partners' shoes and bodies on every count, and the heel plan and foot waves of the new steps. */
class GuapeaGeometrySpec extends AnyFunSuite with Matchers:
  private val shoeLength = CoupleShift.ShoeLength // along the dancer's facing, which is world x (closed: east/west)
  private val shoeWidth  = CoupleShift.ShoeWidth
  private val feet       = List(Foot.Left, Foot.Right)
  private val timeline0  = Timeline.compileOrThrow(Guapea.figure(Position.Closed))

  private def timeline(f: Figure) = Timeline.compileOrThrow(f.startingFrom(Position.Closed))
  private val guapea = timeline(Guapea.figure(Position.Closed))
  private val basic  = timeline(BasicStep.figure(Position.Closed))

  /** The clear gap between two shoes (axis-aligned rectangles shoeLength x shoeWidth): negative when they overlap. */
  private def gap(a: Vec2, b: Vec2): Double = math.max(math.abs(a.x - b.x) - shoeLength, math.abs(a.z - b.z) - shoeWidth)

  /** The smallest gap between any leader shoe and any follower shoe on a count (landed positions). */
  private def minShoeGap(t: Timeline, k: Int): Double =
    (for l <- feet; f <- feet yield gap(t.frame(k).leader.worldFoot(l), t.frame(k).follower.worldFoot(f))).min

  test("count 5: her L lands between his feet with room to spare; the gap to each of his shoes (m)") {
    val her = guapea.frame(4).follower.worldFoot(Foot.Left)
    val hisL = guapea.frame(4).leader.worldFoot(Foot.Left); val hisR = guapea.frame(4).leader.worldFoot(Foot.Right)
    println(f"GUAPEA count 5: her L (${her.x}%.3f, ${her.z}%.3f), his L (${hisL.x}%.3f, ${hisL.z}%.3f), his R (${hisR.x}%.3f, ${hisR.z}%.3f); gap to his L ${gap(her, hisL)}%.3f, to his R ${gap(her, hisR)}%.3f")
    her.z should be > hisL.z // between his legs: his L is at -0.11, his R further out than she is
    her.z should be < hisR.z
    gap(her, hisL) should be >= 0.01
    gap(her, hisR) should be >= 0.01 - 1e-9
    minShoeGap(guapea, 4) should be >= 0.01 - 1e-9
  }

  test("the sideways step is the smallest round size that clears: 0.10 to 0.12 m would leave his R under her L, 0.19 m just touches") {
    def withStep(m: Double) = timeline(salsa.dsl.figure("probe", Position.Closed)(Guapea.Counts.updated(4, RF.sideCells(m / Timeline.CellSize))*)
      .withStance(BasicStep.Stance*).followerDances(BasicStep.Counts*))
    for m <- List(0.10, 0.11, 0.12) do
      withClue(s"side step $m: ") { minShoeGap(withStep(m), 4) should be < 0.0 }
    minShoeGap(withStep(0.19), 4) shouldBe 0.0 +- 1e-9
    minShoeGap(withStep(Guapea.SideStepMetres), 4) shouldBe 0.01 +- 1e-9
  }

  test("no two shoes of the partners overlap on any count (landed positions), and the table of the closest approach per count") {
    for k <- 0 until 8 do
      val g = minShoeGap(guapea, k)
      println(f"GUAPEA count ${k + 1}: smallest gap between the partners' shoes ${g}%.3f m (BasicStep ${minShoeGap(basic, k)}%.3f m)")
      withClue(s"count ${k + 1}: ") { g should be >= 0.01 - 1e-9 }
  }

  test("what the shoes do between counts 4 and 5 (information): the sideways step and her forward step cross for a moment") {
    var worst = Double.MaxValue
    for i <- 0 to 100 do
      val t = Interpolation.smoothstep(i / 100.0)
      def at(d: Dancer, f: Foot): Vec2 =
        val a = guapea.frame(3).dancer(d).worldFoot(f); val b = guapea.frame(4).dancer(d).worldFoot(f)
        Vec2(a.x + (b.x - a.x) * t, a.z + (b.z - a.z) * t)
      worst = math.min(worst, (for l <- feet; f <- feet yield gap(at(Dancer.Leader, l), at(Dancer.Follower, f))).min)
    println(f"GUAPEA between counts 4 and 5 the smallest shoe gap is ${worst}%.3f m (negative: the shoes cross in plan view, as feet lifted by the step)")
  }

  private def centreDistances(t: Timeline): Vector[Double] =
    val p = TimelinePlayer(t, SimpleBodySolver(), Some(LeadIn(StaticPose.footPose(Position.Closed, Dancer.Leader), StaticPose.footPose(Position.Closed, Dancer.Follower))))
    Vector.tabulate(8) { k =>
      val s = p.poseAt(k.toDouble)
      def world(d: DancerPose) = d.placement.toWorld(Vec2(d.pelvis.x, d.pelvis.z)) // the pelvis reference is dancer-local
      val (l, f) = (world(s.leader), world(s.follower))
      math.hypot(l.x - f.x, l.z - f.z)
    }

  test("the distance between the partners' body centres (pelvis reference, hips included) on each count: widest on 1 where they move apart, closest on 5 where he does not go back") {
    val g = centreDistances(guapea); val b = centreDistances(basic)
    for k <- 0 until 8 do println(f"GUAPEA count ${k + 1}: body centres ${g(k)}%.3f m apart (BasicStep ${b(k)}%.3f m)")
    g(0) shouldBe g.max   // count 1: his L back, her R back: the couple moves apart (0.47 m, BasicStep 0.32 m)
    g(0) should be > b(0)
    g(4) shouldBe g.min   // count 5: he steps sideways instead of back while she steps forward: the closest approach
    g(4) should be < b(4) // closer than the BasicStep's (0.24 m against 0.32 m): a decision for Marko
    g.foreach(_ should be > 0.2)
    for k <- List(1, 2, 3, 5, 6, 7) do g(k) shouldBe b(k) +- 1e-9 // all other counts as in the BasicStep
  }

  private def player(t: Timeline) = TimelinePlayer(t)

  test("heel plan: the leader's heels follow the backward step on 1 (planted R rises, held through the rock, falls as L closes on 3); the sideways step on 5 lifts no heel") {
    val plan = player(guapea).heelPlan
    plan.event(Dancer.Leader, Foot.Right, 0) shouldBe HeelEvent.Rise // L steps back on 1: the front foot, R, is the planted one
    plan.event(Dancer.Leader, Foot.Right, 2) shouldBe HeelEvent.Fall // L forward on 3 is the return step
    for foot <- feet do
      plan.event(Dancer.Leader, foot, 4) shouldBe HeelEvent.Hold // count 5: his R steps sideways: neither a forward nor a backward step
      // changed for the pause rule (Marko, 19:41): on the pauses 4 (beat 3) and 8 (beat 7) his free foot is raised (R on 4, L on 8),
      // held through the first half after the pause, down in the second half; the sideways step on 5 still lifts no heel
      val w4 = timeline0.frame(3).leader.weight
      for b <- List(4.0, 4.5, 5.0, 5.5, 6.0) do withClue(s"leader $foot beat $b: ") { plan.angle(b, Dancer.Leader, foot) shouldBe 0.0 }
      withClue(s"leader $foot beat 3.5: ") { plan.angle(3.5, Dancer.Leader, foot) shouldBe (if foot == w4 then 0.0 else FootModel.RaiseAngleRad) +- 1e-9 }
      val w8 = timeline0.frame(7).leader.weight
      withClue(s"leader $foot beat 7.0: ") { plan.angle(7.0, Dancer.Leader, foot) shouldBe (if foot == w8 then 0.0 else FootModel.RaiseAngleRad) +- 1e-9 }
      withClue(s"leader $foot beat 6.5: ") { plan.angle(6.5, Dancer.Leader, foot) shouldBe 0.0 +- 1e-9 } // the second half only starts here
      withClue(s"leader $foot beat 6.75: ") { plan.angle(6.75, Dancer.Leader, foot) shouldBe (if foot == w8 then 0.0 else FootModel.RaiseAngleRad / 2) +- 1e-9 }
    plan.angle(0.0, Dancer.Leader, Foot.Right) shouldBe FootModel.RaiseAngleRad +- 1e-9 // landed on 1: raised
    plan.angle(0.5, Dancer.Leader, Foot.Right) shouldBe FootModel.RaiseAngleRad +- 1e-9 // still raised on the way into the rock
    plan.angle(1.0, Dancer.Leader, Foot.Right) shouldBe FootModel.RaiseAngleRad +- 1e-9 // held through the rock on 2
  }

  test("heel plan: the follower's heels are exactly the BasicStep's, over the whole 8-count") {
    val pg = player(guapea).heelPlan; val pb = player(basic).heelPlan
    for i <- 0 to 160; foot <- feet do
      val b = i / 20.0
      withClue(s"beat $b $foot: ") { pg.angle(b, Dancer.Follower, foot) shouldBe pb.angle(b, Dancer.Follower, foot) +- 1e-12 }
  }

  test("foot waves: single waves on counts 1 2 3 5 6 7 for both dancers; the rocks are weight changes, the count-5 sideways step is a step wave; the follower's waves are the BasicStep's") {
    val ev = FootWave.events(guapea)
    for d <- Dancer.values do ev.filter(_.dancer == d).map(_.count) shouldBe Vector(1, 2, 3, 5, 6, 7)
    val leader = ev.filter(_.dancer == Dancer.Leader)
    leader.map(_.source) shouldBe Vector(WaveSource.Step, WaveSource.WeightChange, WaveSource.Step, WaveSource.Step, WaveSource.WeightChange, WaveSource.Step)
    leader.find(_.count == 5).map(e => (e.foot, e.source)) shouldBe Some((Foot.Right, WaveSource.Step))
    ev.filter(_.dancer == Dancer.Follower) shouldBe FootWave.events(basic).filter(_.dancer == Dancer.Follower)
  }
