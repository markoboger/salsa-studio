package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Which footprint carries the weight now (stance, filled dark) and which is the next step (neon outline). */
class FootprintHighlightSpec extends AnyFunSuite with Matchers:
  private def playerOf(f: Figure) = TimelinePlayer(Timeline.compileOrThrow(f, Timing.On1))
  private val basic = playerOf(BasicStep.figure(Position.Closed))
  private val tl    = basic.timeline
  private def prints(beat: Double) = Footprints.at(basic, beat, k => basic.poseAt(k.toDouble))
  private def of(ps: Vector[Footprint], d: Dancer) = ps.filter(_.dancer == d)

  test("the stance step is the weight foot's latest step at the landed beat, for leader and follower") {
    for d <- Dancer.values; k <- 0 until 16 do
      val j  = Footprints.stanceBeat(tl, k.toDouble, d).get
      val wf = tl.frame(k).dancer(d).weight
      j should be <= k
      tl.frame(j).dancer(d).step.map(_.foot) shouldBe Some(wf)
      // no later step of that foot up to k
      ((j + 1) to k).foreach(i => tl.frame(i).dancer(d).step.exists(_.foot == wf) shouldBe false)
  }

  test("on a Pause count (4 and 8) the weight stays on the foot of the last step; the next step skips the pause") {
    for d <- Dancer.values do
      Footprints.stanceBeat(tl, 3.0, d) shouldBe Footprints.stanceBeat(tl, 2.0, d) // count 4 = count 3's foot
      Footprints.stanceBeat(tl, 7.0, d) shouldBe Footprints.stanceBeat(tl, 6.0, d) // count 8 = count 7's foot
      Footprints.nextStepBeat(tl, 2.0, d) shouldBe Some(4) // on 3: the next step is 5 (beat 4), not the pause 4
      Footprints.nextStepBeat(tl, 3.0, d) shouldBe Some(4)
      Footprints.nextStepBeat(tl, 7.0, d) shouldBe Some(8) // on 8: the next bar's 1
  }

  test("the follower mirrors the leader: her stance foot is the other foot") {
    for k <- Seq(0, 1, 2, 4, 5, 6) do
      val l = Footprints.stanceBeat(tl, k.toDouble, Dancer.Leader).get
      val f = Footprints.stanceBeat(tl, k.toDouble, Dancer.Follower).get
      l shouldBe f
      tl.frame(l).leader.step.get.foot shouldBe tl.frame(f).follower.step.get.foot.other
  }

  test("exactly one stance mark and one next mark per dancer, distinct, with the stance far stronger than the rest") {
    for beat <- Seq(0.0, 1.0, 2.0, 3.0, 4.5, 6.0, 7.0, 12.0); d <- Dancer.values do
      val ps = of(prints(beat), d)
      ps.count(_.stance) shouldBe 1
      ps.count(_.next) shouldBe 1
      val s = ps.find(_.stance).get; val n = ps.find(_.next).get
      s should not be n
      s.strength shouldBe Footprints.StanceStrength
      s.foot shouldBe tl.frame(Footprints.landedBeat(beat)).dancer(d).weight
      n.status shouldBe FootprintStatus.Planned
      n.beats should contain (Footprints.nextStepBeat(tl, beat, d).get)
      ps.filterNot(_.stance).foreach(_.strength should be <= Footprints.StanceStrength / 2 + 0.05) // the second-to-last print (PreviousStrength 0.5) included
  }

  test("before the first beat nothing bears weight yet; the next mark is count 1") {
    for d <- Dancer.values do
      val ps = of(prints(-1.0), d)
      ps.count(_.stance) shouldBe 0
      ps.find(_.next).get.counts should contain (1)
  }

  test("the numbers written inside a footprint are its counts") {
    val ps = of(prints(-1.0), Dancer.Leader)
    ps.find(_.counts == Vector(2, 7)).get.numbers shouldBe "2\u00b77"
    ps.find(_.counts == Vector(1)).get.numbers shouldBe "1"
  }

  test("the strength order for both dancers: current (stance) > second-to-last (the other foot's latest print) > every older one; the next step's ring separately") {
    for b <- (0 until 32).map(_ * 0.5); d <- Dancer.values do
      val ps = of(prints(b), d)
      withClue(d.toString + " beat " + b + ": ") {
        val stance = ps.filter(_.stance); val prev = ps.filter(_.previous); val next = ps.filter(_.next)
        stance.size shouldBe 1
        prev.size shouldBe 1
        next.size shouldBe 1
        prev.head.foot shouldBe stance.head.foot.other // both feet are visible
        prev.head.stance shouldBe false
        stance.head.strength shouldBe Footprints.StanceStrength
        prev.head.strength shouldBe Footprints.PreviousStrength
        stance.head.strength should be > prev.head.strength
        (stance.head.strength - prev.head.strength) should be >= 0.3 // clearly weaker than the current foot
        ps.filterNot(p => p.stance || p.previous).foreach(o => o.strength should be < prev.head.strength)
        // the next step keeps its ring (a style of its own, FootprintGlow) whatever its fill
        FootprintGlow.nextRing(next.head, FootprintGlow.Default) shouldBe true
        Footprints.previousBeat(tl, b, d) shouldBe defined
      }
    // the follower's second-to-last print is her other foot, mirrored to the leader's
    val l = of(prints(4.0), Dancer.Leader).find(_.previous).get
    val f = of(prints(4.0), Dancer.Follower).find(_.previous).get
    f.foot shouldBe l.foot.other
  }
