package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The footprint edits change the dance (TimelinePlayer.withFootprintEdits) and the rotation handle's math (Footprints). */
class FootprintDanceSpec extends AnyFunSuite with Matchers:
  private def playerOf(f: Figure, pos: Position = Position.Closed) =
    TimelinePlayer(Timeline.compileOrThrow(f, Timing.On1), SimpleBodySolver(),
      Some(LeadIn(StaticPose.footPose(pos, Dancer.Leader), StaticPose.footPose(pos, Dancer.Follower))))
  private val basic = playerOf(BasicStep.figure(Position.Closed))
  private val open  = playerOf(BasicStep.figure(Position.Open), Position.Open)
  private val adelante = playerOf(Koordination.figure(Position.Closed, CoordinationTravel.Forward))
  private val Turn  = FigureVariant.LadyRightTurn
  private val Hold  = Some(HandHold.Left)

  private def poseOf(p: TimelinePlayer, b: Double, turn: Boolean = false) =
    if turn then p.poseAt(b, None, p.heels, Hold, Turn) else p.poseAt(b)
  private def printsOf(p: TimelinePlayer, beat: Double, turn: Boolean = false) =
    Footprints.at(p, beat, k => poseOf(p, k.toDouble, turn))
  private def withCount(ps: Vector[Footprint], d: Dancer, c: Int) = ps.filter(_.dancer == d).find(_.counts.contains(c)).get
  private def dp(s: ScenePose, d: Dancer) = if d == Dancer.Leader then s.leader else s.follower
  private def ankle(s: ScenePose, d: Dancer, f: Foot): Vec2 =
    val p = dp(s, d)
    val a = if f == Foot.Left then p.leftLeg.ankle else p.rightLeg.ankle
    p.placement.toWorld(Vec2(a.x, a.z))
  private def footYaw(s: ScenePose, d: Dancer, f: Foot) = if f == Foot.Left then dp(s, d).leftFootYaw else dp(s, d).rightFootYaw
  private val beats = (-8 to 72).map(_ * 0.25)

  test("regression: without edits (or with edits of other figures, timings or variants) every pose is identical") {
    val other = FootprintEdits.Empty
      .moveBy(Seq(FootprintKey("Guapea", Timing.On1, Dancer.Leader, 0)), Vec2(0.1, 0))
      .moveBy(Seq(FootprintKey(basic.timeline.figureName, Timing.On2, Dancer.Leader, 0)), Vec2(0.1, 0))
      .moveBy(Seq(FootprintKey(basic.timeline.figureName, Timing.On1, Dancer.Leader, 0, "LadyRightTurn")), Vec2(0.1, 0))
    for p <- Seq(basic, adelante) do
      for e <- Seq(FootprintEdits.Empty, other) do
        val q = p.withFootprintEdits(e, "")
        q.hasFootEdits shouldBe false
        for b <- beats do q.poseAt(b) shouldBe p.poseAt(b)
    val q = open.withFootprintEdits(FootprintEdits.Empty, "LadyRightTurn")
    for b <- beats do poseOf(q, b, turn = true) shouldBe poseOf(open, b, turn = true)
  }

  test("an edited step: on its beat the solved foot centre and yaw are the edited ones (leader and follower)") {
    val base = printsOf(basic, -1.0)
    for (d, c) <- Seq(Dancer.Leader -> 1, Dancer.Follower -> 1, Dancer.Leader -> 5, Dancer.Follower -> 3) do
      val fp = withCount(base, d, c)
      val e  = FootprintEdits.Empty.moveBy(fp.keys, Vec2(0.07, -0.04), fp.dancerYaw).rotateBy(fp.keys, 0.4)
      val q  = basic.withFootprintEdits(e, "")
      val want = e.placed(fp)
      val k    = fp.beats.head
      val s    = q.poseAt(k.toDouble)
      // the mannequin's foot: ankle + CentreAhead along the foot is the edited centre, the foot turned by the edit
      val yaw    = dp(s, d).placement.yaw + footYaw(s, d, fp.foot)
      val centre = ankle(s, d, fp.foot) + Vec2(0, Footprints.CentreAhead).rotated(yaw)
      (centre - want.center).length shouldBe 0.0 +- 1e-6
      Footprints.angleDelta(yaw, want.yaw) shouldBe 0.0 +- 1e-9
      footYaw(s, d, fp.foot) shouldBe footYaw(basic.poseAt(k.toDouble), d, fp.foot) + 0.4 +- 1e-9
      // and the footprint drawn there agrees with the mannequin
      val shown = withCount(printsOf(q, -1.0), d, c)
      (shown.center - want.center).length shouldBe 0.0 +- 1e-6
      shown.yaw shouldBe want.yaw +- 1e-9
      shown.edited shouldBe true
  }

  test("the edit holds for that foot until its next step and the feet move continuously; the other foot is untouched") {
    val fp = withCount(printsOf(basic, -1.0), Dancer.Leader, 1) // L forward on 1, R rock on 2, L back on 3
    val e  = FootprintEdits.Empty.moveBy(fp.keys, Vec2(0.0, 0.1).rotated(fp.dancerYaw), fp.dancerYaw)
    val q  = basic.withFootprintEdits(e, "")
    def l(p: TimelinePlayer, b: Double) = ankle(p.poseAt(b), Dancer.Leader, Foot.Left)
    def r(p: TimelinePlayer, b: Double) = ankle(p.poseAt(b), Dancer.Leader, Foot.Right)
    (l(q, 0.0) - l(basic, 0.0)).length shouldBe 0.1 +- 1e-6
    (l(q, 1.0) - l(basic, 1.0)).length shouldBe 0.1 +- 1e-6 // count 2: the left foot still stands on the edited spot
    (l(q, 2.0) - l(basic, 2.0)).length shouldBe 0.0 +- 1e-6 // count 3: it has stepped on, unedited
    for b <- beats do (r(q, b) - r(basic, b)).length shouldBe 0.0 +- 1e-6
    // continuous: no jump between neighbouring frames of the animation (60 fps at 180 bpm, ~1/20 beat)
    val fine = (-40 to 360).map(_ / 40.0)
    fine.sliding(2).foreach { case Seq(a, b) => (l(q, b) - l(q, a)).length should be < 0.08 }
    // the lead-in fades the edit in: the static start pose is unchanged
    (l(q, -1.0) - l(basic, -1.0)).length shouldBe 0.0 +- 1e-9
  }

  test("a travelling figure (Koordination Adelante): the edit is the same on every bar, following the travel") {
    val fp = withCount(printsOf(adelante, -1.0), Dancer.Follower, 5)
    val e  = FootprintEdits.Empty.moveBy(fp.keys, Vec2(0.06, 0.03), fp.dancerYaw).rotateBy(fp.keys, -0.3)
    val q  = adelante.withFootprintEdits(e, "")
    for bar <- 0 to 2 do
      val beat = bar * 8 - 1.0
      val a = withCount(printsOf(adelante, beat), Dancer.Follower, 5)
      val b = withCount(printsOf(q, beat), Dancer.Follower, 5)
      (b.center - e.placed(a).center).length shouldBe 0.0 +- 1e-6
      b.yaw shouldBe a.yaw - 0.3 +- 1e-9
    adelante.travels shouldBe true
    for b <- beats do q.travelAt(b) shouldBe adelante.travelAt(b)
  }

  test("the Damenrechtsdrehung: an edited follower step lands on the edited spot, display and mannequin agree") {
    val base = printsOf(open.withFootprintEdits(FootprintEdits.Empty, "LadyRightTurn"), -1.0, turn = true) // keys with the variant
    for c <- Seq(1, 5, 7) do
      val fp = withCount(base, Dancer.Follower, c)
      val e  = FootprintEdits.Empty.moveBy(fp.keys, Vec2(0.05, 0.05), fp.dancerYaw).rotateBy(fp.keys, 0.25)
      val q  = open.withFootprintEdits(e, "LadyRightTurn")
      val s  = poseOf(q, fp.beats.head.toDouble, turn = true)
      val yaw    = dp(s, Dancer.Follower).placement.yaw + footYaw(s, Dancer.Follower, fp.foot)
      val centre = ankle(s, Dancer.Follower, fp.foot) + Vec2(0, Footprints.CentreAhead).rotated(yaw)
      val shown  = withCount(printsOf(q, -1.0, turn = true), Dancer.Follower, c)
      (shown.center - centre).length shouldBe 0.0 +- 1e-9
      withClue(s"count $c: " + (shown.center - fp.center) + " vs " + (e.placed(fp).center - fp.center)) { (shown.center - e.placed(fp).center).length shouldBe 0.0 +- 1e-6 }
      Footprints.angleDelta(shown.yaw, e.placed(fp).yaw) shouldBe 0.0 +- 1e-6
  }

  test("rotation handle: a ball beyond the toe on a short stem, picked before the foot") {
    val fp = withCount(printsOf(basic, -1.0), Dancer.Leader, 1)
    val h  = Footprints.handlePosition(fp)
    (h - fp.center).length shouldBe FootprintShape.Leader.length / 2 + Footprints.HandleGap +- 1e-9
    Footprints.angleDelta(Footprints.yawTowards(fp.center, h), fp.yaw) shouldBe 0.0 +- 1e-9 // straight ahead of the toe
    fp.contains(h) shouldBe false // outside the foot
    Footprints.onHandle(fp, h + Vec2(0.02, 0)) shouldBe true
    Footprints.onHandle(fp, fp.center) shouldBe false
    Footprints.pickHandle(Seq(fp), h).map(_.keys) shouldBe Some(fp.keys)
    Footprints.pickHandle(Seq.empty, h) shouldBe None
  }

  test("handle angle math: the turn follows the pointer around the centre, across the +-pi seam, and keeps the centre") {
    val c = Vec2(1.0, 2.0)
    Footprints.handleTurn(c, c + Vec2(0, 1), c + Vec2(1, 0)) shouldBe math.Pi / 2 +- 1e-12
    Footprints.handleTurn(c, c + Vec2(1, 0), c + Vec2(0, 1)) shouldBe -math.Pi / 2 +- 1e-12
    Footprints.handleTurn(c, c + Vec2(0.01, -1), c + Vec2(-0.01, -1)) shouldBe 0.02 +- 1e-4 // across the seam: small, not 2 pi
    Footprints.handleTurn(c, c + Vec2(0, 0.5), c + Vec2(0, 3)) shouldBe 0.0 +- 1e-12 // distance does not matter
    Footprints.handleTurn(c, c, c + Vec2(1, 0)) shouldBe 0.0
    // summing small drag steps gives the total turn
    val steps = (0 to 36).map(i => c + Vec2(0, 1).rotated(i * math.Pi / 18))
    steps.sliding(2).map { case Seq(a, b) => Footprints.handleTurn(c, a, b) }.sum shouldBe 2 * math.Pi +- 1e-9
    // turning with the handle keeps the footprint centre on the floor and in the dance
    val fp = withCount(printsOf(basic, -1.0), Dancer.Follower, 1)
    val e  = FootprintEdits.Empty.rotateBy(fp.keys, Footprints.handleTurn(fp.center, Footprints.handlePosition(fp), fp.center + Vec2(1, 0)))
    val shown = withCount(printsOf(basic.withFootprintEdits(e, ""), -1.0), Dancer.Follower, 1)
    (shown.center - fp.center).length shouldBe 0.0 +- 1e-6
    Footprints.angleDelta(shown.yaw, Footprints.yawTowards(fp.center, fp.center + Vec2(1, 0))) shouldBe 0.0 +- 1e-9
  }
