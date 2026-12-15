package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** The metronome's level per count (ClickLevel): 1 and 5 accented, 4 and 8 a soft click, the others normal. */
class ClickLevelSpec extends AnyFunSuite with Matchers:
  test("the beat-to-level mapping over the 8-count") {
    (1 to 8).map(ClickLevel.ofCount) shouldBe Vector(
      ClickLevel.Accent, ClickLevel.Normal, ClickLevel.Normal, ClickLevel.Soft,
      ClickLevel.Accent, ClickLevel.Normal, ClickLevel.Normal, ClickLevel.Soft)
  }

  test("the clicks of the track carry the level of their count; accent is unchanged (1 and 5)") {
    val clock  = BeatClock.start(120.0, 0.0)
    val clicks = ClickTrack.clicksBetweenBeats(clock, 0.0, 16.0)
    clicks.size shouldBe 16
    clicks.foreach { c =>
      c.level shouldBe ClickLevel.ofCount(c.count)
      c.accent shouldBe (c.count == 1 || c.count == 5)
      (c.level == ClickLevel.Accent) shouldBe c.accent
    }
    clicks.filter(_.level == ClickLevel.Soft).map(_.count).distinct.sorted shouldBe Vector(4, 8)
  }

  test("accented and normal clicks sound exactly as before") {
    ClickLevel.Accent.sound shouldBe ClickSound("square", 1760, 0.35, 0.002, 0.05, 0.06)
    ClickLevel.Normal.sound shouldBe ClickSound("square", 1100, 0.18, 0.002, 0.05, 0.06)
  }

  test("the soft click is lighter: a high, low-gain sine tick with a fast decay, still audible, on time") {
    val s = ClickLevel.Soft.sound
    val n = ClickLevel.Normal.sound
    s.waveform shouldBe "sine"
    s.frequency should be > n.frequency
    s.peak should be < n.peak / 2
    s.peak should be > 0.02 // still audible
    s.decay should be < n.decay / 2
    s.stop should be > s.decay
    s.attack shouldBe n.attack // heard at the same moment as the other clicks
  }
