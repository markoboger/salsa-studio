package salsa.engine

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import salsa.dsl.Timing

class PlaybackStateSpec extends AnyFunSuite with Matchers with ScalaCheckPropertyChecks:
  val coord = Gen.choose(-20.0, 20.0)
  val camera = for a <- coord; b <- coord; c <- coord; d <- coord; e <- coord; f <- coord
  yield CameraState(Vec3(a, b, c), Vec3(d, e, f))
  val states = for
    bpm    <- Gen.choose(80.0, 220.0)
    beat   <- Gen.choose(0.0, 10000.0)
    timing <- Gen.oneOf(Timing.values.toIndexedSeq)
    name   <- Gen.oneOf("basic", "basic (open)", "x;y=z%")
    cam    <- Gen.option(camera)
  yield PlaybackState(bpm, beat, timing, name, cam)

  test("encode/decode round-trips") {
    forAll(states)(s => PlaybackState.decode(PlaybackState.encode(s)) shouldBe Some(s))
  }

  test("garbage decodes to None") {
    PlaybackState.decode("") shouldBe None
    PlaybackState.decode("v2;bpm=1") shouldBe None
    PlaybackState.decode("v1;bpm=abc;beat=1;timing=On1") shouldBe None
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On3") shouldBe None
  }

  test("tempo outside 80-220 is clamped and a broken camera is dropped") {
    val s = PlaybackState.decode("v1;bpm=999;beat=3;timing=On2;cam=1,2").get
    s.bpm shouldBe 220
    s.timing shouldBe Timing.On2
    s.camera shouldBe None
  }
