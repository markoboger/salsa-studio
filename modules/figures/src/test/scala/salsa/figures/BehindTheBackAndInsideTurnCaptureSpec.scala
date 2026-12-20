package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import CapturedFigures.*

class BehindTheBackAndInsideTurnCaptureSpec extends AnyFunSuite with Matchers:

  test("the Behind-the-Back Hand Change, Spot Turn clip: 362 frames at 29.97 fps, 12.0454 s, on plain and clothed SMPL-X GLB") {
    behindTheBackSpotTurnSmplxClip.durationSeconds shouldBe (361.0 / videoFps) +- 1e-4
    behindTheBackSpotTurnSmplxClip.fps shouldBe videoFps
    behindTheBackSpotTurnSmplxClip.frameAt(behindTheBackSpotTurnSmplxClip.durationSeconds) shouldBe 361
    behindTheBackSpotTurnSmplxClip.asset shouldBe "mocap/salsa_behind_the_back_gvhmr_smplx.glb"
    behindTheBackSpotTurnSmplxClothedClip.asset shouldBe "mocap/salsa_behind_the_back_gvhmr_smplx_clothed.glb"
    behindTheBackSpotTurnSmplxClip.source shouldBe CaptureSource.Smplx
    behindTheBackSpotTurnSmplxClothedClip.source shouldBe CaptureSource.SmplxClothed
    BehindTheBackSpotTurnName shouldBe "Behind-the-Back Hand Change, Spot Turn"
  }

  test("Behind-the-Back Hand Change, Spot Turn beat calibration: count 1 at 1.23 s, 0.2981 s/count (201.3 bpm), 4 whole bars") {
    val b = behindTheBackSpotTurnSmplxCapture.binding
    b.firstCountAt shouldBe 1.23
    b.secondsPerCount shouldBe 0.2981
    b.sourceBpm shouldBe 201.3 +- 0.05
    b.barsInClip shouldBe 4
    b.firstCountAt + (4 * 8 - 1) * b.secondsPerCount should be < behindTheBackSpotTurnSmplxClip.durationSeconds
    for bar <- 1 to 4; n <- 1 to 8 do
      behindTheBackSpotTurnSmplxClothedCapture.onBar(bar).clipTimeAt(n - 1.0) shouldBe
        1.23 + (8 * (bar - 1) + n - 1) * 0.2981 +- 1e-9
  }

  test("the Inside Turn clip: 373 frames at 29.97 fps, 12.4124 s, on plain and clothed SMPL-X GLB") {
    insideTurnSmplxClip.durationSeconds shouldBe (372.0 / videoFps) +- 1e-4
    insideTurnSmplxClip.fps shouldBe videoFps
    insideTurnSmplxClip.frameAt(insideTurnSmplxClip.durationSeconds) shouldBe 372
    insideTurnSmplxClip.asset shouldBe "mocap/salsa_inside_turn_gvhmr_smplx.glb"
    insideTurnSmplxClothedClip.asset shouldBe "mocap/salsa_inside_turn_gvhmr_smplx_clothed.glb"
    insideTurnSmplxClip.source shouldBe CaptureSource.Smplx
    insideTurnSmplxClothedClip.source shouldBe CaptureSource.SmplxClothed
    InsideTurnName shouldBe "Inside Turn"
  }

  test("Inside Turn beat calibration: count 1 at 0.981 s, 0.315 s/count (190.5 bpm), 4 whole bars") {
    val b = insideTurnSmplxCapture.binding
    b.firstCountAt shouldBe 0.981
    b.secondsPerCount shouldBe 0.315
    b.sourceBpm shouldBe 190.5 +- 0.05
    b.barsInClip shouldBe 4
    b.firstCountAt + (4 * 8 - 1) * b.secondsPerCount should be < insideTurnSmplxClip.durationSeconds
    for bar <- 1 to 4; n <- 1 to 8 do
      insideTurnSmplxClothedCapture.onBar(bar).clipTimeAt(n - 1.0) shouldBe
        0.981 + (8 * (bar - 1) + n - 1) * 0.315 +- 1e-9
  }

  test("CapturedFigures.forTake resolves Behind-the-Back Hand Change, Spot Turn and Inside Turn on plain and clothed SMPL-X") {
    forTake(CaptureSource.Smplx, "behind-the-back-spot-turn") shouldBe behindTheBackSpotTurnSmplxCapture
    forTake(CaptureSource.SmplxClothed, "behind-the-back-spot-turn") shouldBe behindTheBackSpotTurnSmplxClothedCapture
    forTake(CaptureSource.Gvhmr, "behind-the-back-spot-turn") shouldBe basicStepGvhmrCapture
    forTake(CaptureSource.Smplx, "inside-turn") shouldBe insideTurnSmplxCapture
    forTake(CaptureSource.SmplxClothed, "inside-turn") shouldBe insideTurnSmplxClothedCapture
    forTake(CaptureSource.Gvhmr, "inside-turn") shouldBe basicStepGvhmrCapture
  }
