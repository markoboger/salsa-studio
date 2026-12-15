package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The footprints of the figure on screen (Footprints) and the edit-mode overrides (FootprintEdits). */
class FootprintsSpec extends AnyFunSuite with Matchers:
  private def playerOf(f: Figure, timing: Timing = Timing.On1) = TimelinePlayer(Timeline.compileOrThrow(f, timing))
  private val basic  = playerOf(BasicStep.figure(Position.Closed))
  /** The footprints of the player dancing the edits (the solved feet land on the edited spots). */
  private def prints(p: TimelinePlayer, beat: Double, edits: FootprintEdits = FootprintEdits.Empty, variant: String = "") =
    val q = p.withFootprintEdits(edits, variant)
    Footprints.at(q, beat, k => q.poseAt(k.toDouble))
  private def of(ps: Vector[Footprint], d: Dancer) = ps.filter(_.dancer == d)
  private def withCount(ps: Vector[Footprint], d: Dancer, c: Int) = of(ps, d).find(_.counts.contains(c)).get
  private def planned(ps: Vector[Footprint], d: Dancer) = of(ps, d).filter(_.status == FootprintStatus.Planned)

  test("the window rolls: the next 8 counts are looked ahead, the landed beat and the 8 before it back (none before 0)") {
    Footprints.plannedBeats(-1.0) shouldBe Vector.range(0, 8)
    Footprints.dancedBeats(-1.0) shouldBe Vector.empty
    Footprints.plannedBeats(2.0) shouldBe Vector.range(3, 11)
    Footprints.plannedBeats(2.6) shouldBe Vector.range(3, 11)
    Footprints.dancedBeats(2.0) shouldBe Vector(2, 1, 0)
    Footprints.dancedBeats(12.0) shouldBe Vector.range(5, 13).reverse
  }

  test("before the first beat: every step of the first 8-count is planned, the pauses 4 and 8 have none") {
    val ps = prints(basic, -1.0)
    for d <- Dancer.values do
      of(ps, d).flatMap(_.counts).sorted shouldBe Vector(1, 2, 3, 5, 6, 7)
      of(ps, d).map(_.status).toSet shouldBe Set(FootprintStatus.Planned)
  }

  test("leader and follower are separate: the leader steps L on 1, the follower R (mirrored, face to face)") {
    val ps = prints(basic, -1.0)
    withCount(ps, Dancer.Leader, 1).foot shouldBe Foot.Left
    withCount(ps, Dancer.Follower, 1).foot shouldBe Foot.Right
  }

  test("a foot landing twice on the same spot is one mark with both counts (rock on 2, home on 7)") {
    val ps = prints(basic, -1.0)
    val r  = withCount(ps, Dancer.Leader, 2)
    r.counts shouldBe Vector(2, 7)
    r.label shouldBe "2\u00b77 R"
    withCount(ps, Dancer.Leader, 1).label shouldBe "1 L"
  }

  test("planned steps fade subtly and continuously, far below the stance mark; the next one is marked as the target") {
    Footprints.plannedStrength(0) shouldBe 0.34 +- 1e-9
    (0 until 7).map(Footprints.plannedStrength).sliding(2).foreach(w => w(1) should be <= w(0))
    Footprints.plannedStrength(20) shouldBe 0.12 +- 1e-9
    Footprints.plannedStrength(0) should be < Footprints.StanceStrength / 2
    for beat <- Seq(-1.0, 0.0, 2.0, 4.5, 6.0); d <- Dancer.values do
      val ps   = planned(prints(basic, beat), d)
      val next = ps.minBy(_.beats.min)
      next.next shouldBe true
      ps.count(_.next) shouldBe 1
  }

  test("on count 3 (beat 2) the next step is count 5, then 6, 7 and the next bar's 1; danced steps on the same spot merge") {
    val ps = prints(basic, 2.0)
    val l  = planned(ps, Dancer.Leader).sortBy(_.beats.min)
    l.map(_.counts) shouldBe Vector(Vector(5), Vector(6, 3), Vector(7, 2), Vector(1)) // 6·3 and 7·2: one foot, one spot
    l.filterNot(p => p.stance || p.previous).map(_.strength).sliding(2).foreach(w => w(1) should be <= w(0))
    // the just danced 3 L lies on the spot of the upcoming 6 L: one planned mark, as strong as the stronger of the two
    // (and it is the stance mark now: the leader's weight is on the left foot that just stepped on 3)
    withCount(ps, Dancer.Leader, 6).stance shouldBe true
    withCount(ps, Dancer.Leader, 6).strength shouldBe Footprints.StanceStrength +- 1e-9
    of(ps, Dancer.Leader).count(_.status == FootprintStatus.Completed) shouldBe 0
  }

  test("danced steps are faint and fade with age; at most three per dancer stay") {
    Footprints.dancedStrength(0) should be < Footprints.plannedStrength(1)
    Footprints.dancedStrength(1) should be < Footprints.dancedStrength(0)
    Footprints.dancedStrength(2) should be < Footprints.dancedStrength(1)
  }

  test("a travelling Koordination: danced steps lie behind, on their own spots, faint and Completed") {
    val p  = playerOf(Koordination.figure(Position.Closed, CoordinationTravel.Forward))
    val ps = prints(p, 10.0)
    for d <- Dancer.values do
      val done = of(ps, d).filter(_.status == FootprintStatus.Completed)
      done.size should (be > 0 and be <= Footprints.DancedShown)
      done.filterNot(p => p.stance || p.previous).foreach(_.strength should be <= Footprints.dancedStrength(0) + 1e-9)
    val c1 = withCount(prints(p, -1.0), Dancer.Leader, 1).center
    val c2 = planned(prints(p, 7.0), Dancer.Leader).find(_.counts.contains(1)).get.center
    (c2 - c1).length should be > 0.05
  }

  test("each footprint lies where the mannequin's foot lands: the solved ankle plus half the foot ahead, in world space") {
    val fp = withCount(prints(basic, -1.0), Dancer.Leader, 1)
    val p  = basic.poseAt(0.0).leader
    val a  = p.leftLeg.ankle
    val expected = p.placement.toWorld(Vec2(a.x, a.z)) + Vec2(0, Footprints.CentreAhead).rotated(p.placement.yaw)
    fp.center.x shouldBe expected.x +- 1e-9
    fp.center.z shouldBe expected.z +- 1e-9
    fp.yaw shouldBe p.placement.yaw +- 1e-9
    fp.dancerYaw shouldBe p.placement.yaw +- 1e-9
  }

  test("the leader's L steps one cell (0.24 m) back from count 1 to count 3, along his facing") {
    val ps = prints(basic, -1.0)
    val d  = withCount(ps, Dancer.Leader, 1).center - withCount(ps, Dancer.Leader, 3).center
    d.length shouldBe Timeline.CellSize +- 1e-9
    Footprints.yawTowards(Vec2.Zero, d) shouldBe withCount(ps, Dancer.Leader, 1).yaw +- 1e-9
  }

  test("the contact of the figure (Step / Tap / Tipp) is the footprint's contact") {
    val p  = playerOf(BasicStep.figure(Position.Closed).taps(Dancer.Follower, 5).tips(Dancer.Leader, 1))
    val ps = prints(p, -1.0)
    withCount(ps, Dancer.Follower, 5).contact shouldBe FootContact.Ball
    withCount(ps, Dancer.Leader, 1).contact shouldBe FootContact.Toe
    withCount(ps, Dancer.Leader, 5).contact shouldBe FootContact.Whole
    FootContact.values.map(Footprints.contactLabel).toVector shouldBe Vector("Step", "Tap", "Tipp")
  }

  test("contacts cycle Step, Tap, Tipp, Step in the edit mode") {
    Footprints.nextContact(FootContact.Whole) shouldBe FootContact.Ball
    Footprints.nextContact(FootContact.Ball) shouldBe FootContact.Toe
    Footprints.nextContact(FootContact.Toe) shouldBe FootContact.Whole
  }

  test("the follower's footprint is daintier than the leader's: shorter, narrower, with a smaller heel") {
    val l = FootprintShape.Leader; val f = FootprintShape.Follower
    f.length should be < l.length
    f.width should be < l.width
    f.heelRadius should be < l.heelRadius
  }

  test("pick finds the footprint under a floor point, inside its turned outline, and nothing beside it") {
    val ps = prints(basic, -1.0)
    val fp = withCount(ps, Dancer.Leader, 1)
    Footprints.pick(ps, fp.center).map(_.counts) shouldBe Some(fp.counts)
    Footprints.pick(ps, fp.center + Vec2(0, 0.1).rotated(fp.yaw)).map(_.counts) shouldBe Some(fp.counts)
    Footprints.pick(ps, fp.center + Vec2(3, 3)) shouldBe None
  }

  test("contains respects the foot's direction: a point along the foot is inside, the same distance across is not") {
    val fp = Footprint(Dancer.Leader, Foot.Left, Vector(1), Vector(0), Vec2(1, 1), math.Pi / 2, FootContact.Whole, FootprintStatus.Planned, Vector.empty)
    fp.contains(Vec2(1.11, 1.0)) shouldBe true
    fp.contains(Vec2(1.0, 1.11)) shouldBe false
  }

  test("angleDelta is the signed shortest difference") {
    Footprints.angleDelta(0.1, 0.3) shouldBe 0.2 +- 1e-12
    Footprints.angleDelta(math.Pi - 0.1, -math.Pi + 0.1) shouldBe 0.2 +- 1e-12
    Footprints.angleDelta(-math.Pi + 0.1, math.Pi - 0.1) shouldBe -0.2 +- 1e-12
  }

  test("the wheel turns 7.5 degrees per mouse notch, uses deltaX when macOS turns Shift+wheel into a horizontal scroll") {
    Footprints.wheelTurn(0, 100, 0) shouldBe math.Pi / 24 +- 1e-12
    Footprints.wheelTurn(0, -100, 0) shouldBe -math.Pi / 24 +- 1e-12
    Footprints.wheelTurn(100, 0, 0) shouldBe math.Pi / 24 +- 1e-12   // Shift+wheel on macOS: deltaY 0, deltaX set
    Footprints.wheelTurn(0, 3, 1) shouldBe Footprints.wheelTurn(0, 99, 0) +- 1e-12 // line mode
    math.abs(Footprints.wheelTurn(0, 4, 0)) should be < math.Pi / 180 * 0.5  // trackpad: smooth, small steps
    Footprints.wheelTurn(0, 5000, 0) shouldBe math.Pi / 6 +- 1e-12   // capped
    Footprints.wheelTurn(0, 0, 0) shouldBe 0.0
  }

  test("a drag turns while Shift is held NOW or with the right button, else it moves") {
    Footprints.dragRotates(shiftKey = true, buttons = 1) shouldBe true
    Footprints.dragRotates(shiftKey = false, buttons = 2) shouldBe true
    Footprints.dragRotates(shiftKey = false, buttons = 1) shouldBe false
  }

  test("edits move (stored dancer-local), turn and re-type a footprint; the figure's own data is untouched") {
    val fp = withCount(prints(basic, -1.0), Dancer.Leader, 1)
    val e = FootprintEdits.Empty.moveBy(fp.keys, Vec2(0.1, -0.05), fp.dancerYaw).rotateBy(fp.keys, 0.3).withContact(fp.keys, FootContact.Ball)
    val moved = withCount(prints(basic, -1.0, e), Dancer.Leader, 1)
    (moved.center - fp.center - Vec2(0.1, -0.05)).length shouldBe 0.0 +- 1e-9
    moved.yaw shouldBe fp.yaw + 0.3 +- 1e-9
    moved.contact shouldBe FootContact.Ball
    moved.edited shouldBe true
    // the stored offset is in the leader's own frame: he faces +x (yaw pi/2), so world +x is his forward (+z)
    val stored = e.byKey(fp.keys.head).offset
    (stored.rotated(fp.dancerYaw) - Vec2(0.1, -0.05)).length shouldBe 0.0 +- 1e-9
    stored.z shouldBe 0.1 +- 1e-9
    withCount(prints(basic, -1.0, e), Dancer.Leader, 5).edited shouldBe false
    basic.timeline.frame(0).leader.contact shouldBe FootContact.Whole
  }

  test("a dancer-local edit follows the dancer's facing: the same edit in another position moves along her own forward") {
    val fp  = withCount(prints(basic, -1.0), Dancer.Follower, 1)
    val e   = FootprintEdits.Empty.moveBy(fp.keys, Vec2(0, 0.1).rotated(fp.dancerYaw), fp.dancerYaw) // 10 cm forward for her
    val cud = playerOf(BasicStep.figure(Position.Closed).startingFrom(Position.Cuddle))
    val a   = withCount(prints(cud, -1.0), Dancer.Follower, 1)
    val b   = withCount(prints(cud, -1.0, e), Dancer.Follower, 1)
    ((b.center - a.center) - Vec2(0, 0.1).rotated(a.dancerYaw)).length shouldBe 0.0 +- 1e-9
  }

  test("an edit is keyed by figure, timing, variant, dancer and the beat in the cycle, so it applies on every bar") {
    val fp = withCount(prints(basic, -1.0), Dancer.Follower, 3)
    fp.keys.head shouldBe FootprintKey(basic.timeline.figureName, Timing.On1, Dancer.Follower, 2, "")
    val e = FootprintEdits.Empty.moveBy(fp.keys, Vec2(0.2, 0))
    val second = withCount(prints(basic, 7.0, e), Dancer.Follower, 3)
    second.edited shouldBe true
    (second.center - withCount(prints(basic, 7.0), Dancer.Follower, 3).center).length shouldBe 0.2 +- 1e-9
    prints(playerOf(BasicStep.figure(Position.Closed), Timing.On2), -1.0, e).exists(_.edited) shouldBe false
    prints(basic, -1.0, e, variant = "LadyRightTurn").exists(_.edited) shouldBe false
    withCount(prints(basic, -1.0, e, variant = "LadyRightTurn"), Dancer.Follower, 3).keys.head.variant shouldBe "LadyRightTurn"
  }

  test("a merged mark (2 and 7) moves as one; moving back removes the edit; reset drops only this figure's edits") {
    val r = withCount(prints(basic, -1.0), Dancer.Leader, 2)
    val e = FootprintEdits.Empty.moveBy(r.keys, Vec2(0.05, 0))
    e.size shouldBe 2
    withCount(prints(basic, -1.0, e), Dancer.Leader, 7).counts shouldBe Vector(2, 7)
    e.moveBy(r.keys, Vec2(-0.05, 0)).isEmpty shouldBe true
    val other = FootprintKey("Guapea", Timing.On1, Dancer.Leader, 0)
    val both  = e.moveBy(Seq(other), Vec2(0.1, 0))
    both.countFor(basic.timeline.figureName) shouldBe 2
    both.figures shouldBe Set(basic.timeline.figureName, "Guapea")
    both.resetFigure(basic.timeline.figureName).byKey.keySet shouldBe Set(other)
    both.forFigure("Guapea").byKey.keySet shouldBe Set(other)
    both.replaceFigure("Guapea", FootprintEdits.Empty) shouldBe e
  }
