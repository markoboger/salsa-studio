package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class FootprintGlowSpec extends AnyFunSuite with Matchers:
  private val basic  = TimelinePlayer(Timeline.compileOrThrow(BasicStep.figure(Position.Closed), Timing.On1))
  private val prints = Footprints.at(basic, 2.0, k => basic.poseAt(k.toDouble))

  test("both switches are on by default; they round-trip through localStorage, garbage gives the default") {
    FootprintGlow.Default shouldBe FootprintGlow(nextStep = true, steps = true)
    for n <- Seq(true, false); s <- Seq(true, false) do
      FootprintGlow.parse(FootprintGlow(n, s).encode) shouldBe FootprintGlow(n, s)
    FootprintGlow.parse("") shouldBe FootprintGlow.Default
    FootprintGlow.parse(null) shouldBe FootprintGlow.Default
    FootprintGlow.parse("v2;next=false") shouldBe FootprintGlow.Default
    FootprintGlow.parse("v1;next=false") shouldBe FootprintGlow(nextStep = false, steps = true)
  }

  test("Next Step switches the next step's ring; Steps switches the subtle edge of every other numbered print") {
    val next   = prints.filter(_.next)
    val others = prints.filterNot(_.next)
    next.size shouldBe 2; others should not be empty
    next.foreach(fp => FootprintGlow.nextRing(fp, FootprintGlow.Default) shouldBe true)
    next.foreach(fp => FootprintGlow.nextRing(fp, FootprintGlow(nextStep = false)) shouldBe false)
    next.foreach(fp => FootprintGlow.stepEdge(fp, FootprintGlow.Default) shouldBe None) // the next step has its ring, no second edge
    others.foreach(fp => FootprintGlow.nextRing(fp, FootprintGlow.Default) shouldBe false)
    others.foreach(fp => FootprintGlow.stepEdge(fp, FootprintGlow.Default) shouldBe defined)
    others.foreach(fp => FootprintGlow.stepEdge(fp, FootprintGlow(steps = false)) shouldBe None)
    // the switches are independent
    next.foreach(fp => FootprintGlow.nextRing(fp, FootprintGlow(steps = false)) shouldBe true)
    others.foreach(fp => FootprintGlow.stepEdge(fp, FootprintGlow(nextStep = false)) shouldBe defined)
  }

  test("the step edge is clearly weaker than the next step's ring; switched off, the prints and the dark stance fill stay") {
    FootprintGlow.StepEdgeOpacity should be <= 0.5 * FootprintGlow.NextRingOpacity
    FootprintGlow.DancedEdgeOpacity should be < FootprintGlow.StepEdgeOpacity
    FootprintGlow.StepEdgeWidth should be < 0.0055 // the next ring's crisp line is 5.5 mm wide, plus its halo
    // the glow is only a style: the prints themselves (count, stance, strength) do not depend on it
    val stance = prints.filter(_.stance)
    stance.size shouldBe 2
    stance.foreach(_.strength shouldBe Footprints.StanceStrength)
    FootprintGlow.stepEdge(stance.head, FootprintGlow.Default) shouldBe Some(FootprintGlow.StepEdgeOpacity)
  }
