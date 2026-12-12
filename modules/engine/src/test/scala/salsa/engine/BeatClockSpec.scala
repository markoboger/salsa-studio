package salsa.engine

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class BeatClockSpec extends AnyFunSuite with Matchers with ScalaCheckPropertyChecks:
  test("at 180 bpm a beat lasts 1/3 s and an 8-count 2.667 s") {
    val c = BeatClock.start(180, time = 10.0)
    c.secondsPerBeat shouldBe (1.0 / 3) +- 1e-12
    c.timeOf(8) shouldBe (10.0 + 8.0 / 3) +- 1e-12
    c.beatAt(11.0) shouldBe 3.0 +- 1e-12
  }

  test("beatAt and timeOf are inverse") {
    forAll(Gen.choose(80.0, 220.0), Gen.choose(0.0, 1000.0), Gen.choose(-50.0, 50.0)) { (bpm, t0, beat) =>
      val c = BeatClock.start(bpm, t0)
      c.beatAt(c.timeOf(beat)) shouldBe beat +- 1e-9
    }
  }

  test("changing the tempo keeps the beat position continuous") {
    forAll(Gen.choose(80.0, 220.0), Gen.choose(80.0, 220.0), Gen.choose(0.0, 30.0)) { (a, b, at) =>
      val c  = BeatClock.start(a, 0)
      val c2 = c.withBpm(b, at)
      c2.beatAt(at) shouldBe c.beatAt(at) +- 1e-9
      (c2.beatAt(at + 1) - c2.beatAt(at)) shouldBe (b / 60) +- 1e-9
    }
  }

  test("clicks land on every beat, accented on 1 and 5") {
    val c      = BeatClock.start(120, 0)
    val clicks = ClickTrack.clicksBetween(c, 0, 4.0)
    clicks.map(_.time) shouldBe (0 until 8).map(_ * 0.5).toVector
    clicks.map(_.count) shouldBe (1 to 8).toVector
    clicks.filter(_.accent).map(_.count) shouldBe Vector(1, 5)
  }

  test("look-ahead windows never schedule a click twice or skip one") {
    val c       = BeatClock.start(180, 0, beat = 2.4)
    val windows = (0 until 40).map(i => ClickTrack.clicksBetween(c, i * 0.025 * 4, (i + 1) * 0.025 * 4))
    val beats   = windows.flatten.map(_.beat)
    beats shouldBe beats.distinct
    beats shouldBe (beats.head to beats.last).toVector
  }

  test("tempo is clamped to 80-220") {
    Tempo.clamp(10) shouldBe 80
    Tempo.clamp(500) shouldBe 220
    Tempo.clamp(180) shouldBe 180
  }
