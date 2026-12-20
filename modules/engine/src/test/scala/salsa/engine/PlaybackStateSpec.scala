package salsa.engine

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import salsa.dsl.{Position, Timing}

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
    pos    <- Gen.option(Gen.oneOf(Position.values.toIndexedSeq))
  yield PlaybackState(bpm, beat, timing, name, cam, pos)

  test("encode/decode round-trips") {
    forAll(states)(s => PlaybackState.decode(PlaybackState.encode(s)) shouldBe Some(s))
  }

  test("a selected static position is persisted, no position means the figure plays") {
    val s = PlaybackState.Default.copy(position = Some(Position.SieteFollower))
    PlaybackState.encode(s) should include("pos=SieteFollower")
    PlaybackState.decode(PlaybackState.encode(s)).get.position shouldBe Some(Position.SieteFollower)
    PlaybackState.encode(PlaybackState.Default) should not include "pos="
    PlaybackState.decode(PlaybackState.encode(PlaybackState.Default)).get.position shouldBe None
  }

  test("an unknown position name is ignored and old states without one still decode") {
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1;pos=Nowhere").get.position shouldBe None
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1").get.position shouldBe None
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

  test("cameraPreset round-trips through PlaybackState, including Leaderboard") {
    val s = PlaybackState.Default.copy(cameraPreset = CameraPreset.Leaderboard)
    PlaybackState.encode(s) should include("camPreset=Leaderboard")
    PlaybackState.decode(PlaybackState.encode(s)).get.cameraPreset shouldBe CameraPreset.Leaderboard
    PlaybackState.encode(PlaybackState.Default) should not include "camPreset="
    PlaybackState.decode(PlaybackState.encode(PlaybackState.Default)).get.cameraPreset shouldBe CameraPreset.Free
  }
