package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Arrow-key stepping through the 8-count (Transport.stepBeat, stepForKey). */
class TransportStepSpec extends AnyFunSuite with Matchers:
  import Transport.BeatStep.*
  private def s(b: Double, st: Transport.BeatStep) = Transport.stepBeat(b, st)

  test("whole beats: forward 1 to 2 to ... 8 and back to 1; back 8 to 7 ... 1 and back to 8") {
    (0 until 8).map(b => s(b.toDouble, NextBeat)) shouldBe Vector(1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 0.0)
    (0 until 8).map(b => s(b.toDouble, PreviousBeat)) shouldBe Vector(7.0, 0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0)
  }

  test("whole beats snap to the next / previous FULL beat from between the beats") {
    s(2.3, NextBeat) shouldBe 3.0
    s(2.3, PreviousBeat) shouldBe 2.0
    s(7.6, NextBeat) shouldBe 0.0     // wraps to count 1
    s(0.4, PreviousBeat) shouldBe 0.0 // snaps back to count 1 first
    s(2.0 + 1e-12, NextBeat) shouldBe 3.0 // float noise on a whole beat still steps a whole beat
    s(3.0 - 1e-12, PreviousBeat) shouldBe 2.0
  }

  test("quarter steps on the quarter grid, wrapping at both ends") {
    s(2.0, QuarterForward) shouldBe 2.25
    s(2.25, QuarterBack) shouldBe 2.0
    s(2.3, QuarterForward) shouldBe 2.5
    s(2.3, QuarterBack) shouldBe 2.25
    s(7.75, QuarterForward) shouldBe 0.0
    s(0.0, QuarterBack) shouldBe 7.75
    // four quarters are one beat
    Iterator.iterate(1.0)(s(_, QuarterForward)).drop(4).next() shouldBe 2.0
    Iterator.iterate(5.0)(s(_, QuarterBack)).drop(8).next() shouldBe 3.0
    // a full round of 32 quarters comes back
    Iterator.iterate(0.0)(s(_, QuarterForward)).drop(32).next() shouldBe 0.0
  }

  test("from the lead-in (before count 1): forward goes towards count 1, back wraps to the end") {
    s(-1.0, NextBeat) shouldBe 0.0
    s(-1.0, QuarterForward) shouldBe -0.75
    s(-0.25, QuarterForward) shouldBe 0.0
    s(-1.0, PreviousBeat) shouldBe 7.0
    s(-0.5, QuarterBack) shouldBe 7.75
    s(Double.NaN, NextBeat) shouldBe 0.0
  }

  test("keys: Right/Down forward, Left/Up back; Shift+Left/Right quarter steps; other keys nothing") {
    Transport.stepForKey("ArrowRight", false) shouldBe Some(NextBeat)
    Transport.stepForKey("ArrowLeft", false) shouldBe Some(PreviousBeat)
    Transport.stepForKey("ArrowDown", false) shouldBe Some(NextBeat)
    Transport.stepForKey("ArrowUp", false) shouldBe Some(PreviousBeat)
    Transport.stepForKey("ArrowRight", true) shouldBe Some(QuarterForward)
    Transport.stepForKey("ArrowLeft", true) shouldBe Some(QuarterBack)
    Transport.stepForKey("ArrowDown", true) shouldBe Some(NextBeat)
    Transport.stepForKey("a", false) shouldBe None
    Transport.stepForKey(" ", false) shouldBe None
  }

  test("stepping pauses at the stepped beat") {
    Transport(playing = true, beat = 2.3).stepFrom(2.3, NextBeat) shouldBe Transport(playing = false, beat = 3.0)
  }
