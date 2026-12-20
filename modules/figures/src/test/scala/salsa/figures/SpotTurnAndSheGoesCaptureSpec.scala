package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import CapturedFigures.*

class SpotTurnAndSheGoesCaptureSpec extends AnyFunSuite with Matchers:

  test("the Spot Turn clip: 265 frames at 29.97 fps, 8.8088 s, on plain and clothed SMPL-X GLB") {
    spotTurnSmplxClip.durationSeconds shouldBe (264.0 / videoFps) +- 1e-4
    spotTurnSmplxClip.fps shouldBe videoFps
    spotTurnSmplxClip.frameAt(spotTurnSmplxClip.durationSeconds) shouldBe 264
    spotTurnSmplxClip.asset shouldBe "mocap/salsa_spot_turn_gvhmr_smplx.glb"
    spotTurnSmplxClothedClip.asset shouldBe "mocap/salsa_spot_turn_gvhmr_smplx_clothed.glb"
    spotTurnSmplxClip.source shouldBe CaptureSource.Smplx
    spotTurnSmplxClothedClip.source shouldBe CaptureSource.SmplxClothed
    SpotTurnName shouldBe "Spot Turn"
  }

  test("Spot Turn beat calibration: count 1 at 1.069 s, 0.3143 s/count (190.9 bpm), 3 whole bars in the clip") {
    val b = spotTurnSmplxCapture.binding
    b.firstCountAt shouldBe 1.069
    b.secondsPerCount shouldBe 0.3143
    b.sourceBpm shouldBe 190.9 +- 0.05
    b.barsInClip shouldBe 3
    b.firstCountAt + (3 * 8 - 1) * b.secondsPerCount should be < spotTurnSmplxClip.durationSeconds
    for bar <- 1 to 3; n <- 1 to 8 do
      spotTurnSmplxClothedCapture.onBar(bar).clipTimeAt(n - 1.0) shouldBe
        1.069 + (8 * (bar - 1) + n - 1) * 0.3143 +- 1e-9
  }

  test("the She Goes, He Goes, She Goes clip: 317 frames at 29.97 fps, 10.5439 s, on plain and clothed SMPL-X GLB") {
    sheGoesSmplxClip.durationSeconds shouldBe (316.0 / videoFps) +- 1e-4
    sheGoesSmplxClip.fps shouldBe videoFps
    sheGoesSmplxClip.frameAt(sheGoesSmplxClip.durationSeconds) shouldBe 316
    sheGoesSmplxClip.asset shouldBe "mocap/salsa_she_goes_gvhmr_smplx.glb"
    sheGoesSmplxClothedClip.asset shouldBe "mocap/salsa_she_goes_gvhmr_smplx_clothed.glb"
    sheGoesSmplxClip.source shouldBe CaptureSource.Smplx
    sheGoesSmplxClothedClip.source shouldBe CaptureSource.SmplxClothed
    SheGoesName shouldBe "She Goes, He Goes, She Goes"
  }

  test("She Goes beat calibration: count 1 at 1.053 s, 0.2996 s/count (200.25 bpm), 3 whole bars in the clip") {
    val b = sheGoesSmplxCapture.binding
    b.firstCountAt shouldBe 1.053
    b.secondsPerCount shouldBe 0.2996
    b.sourceBpm shouldBe 200.27 +- 0.05
    b.barsInClip shouldBe 3
    b.firstCountAt + (3 * 8 - 1) * b.secondsPerCount should be < sheGoesSmplxClip.durationSeconds
    for bar <- 1 to 3; n <- 1 to 8 do
      sheGoesSmplxClothedCapture.onBar(bar).clipTimeAt(n - 1.0) shouldBe
        1.053 + (8 * (bar - 1) + n - 1) * 0.2996 +- 1e-9
  }

  test("forTake resolves spot-turn and she-goes on SMPL-X (plain, clothed) and falls back elsewhere") {
    forTake(CaptureSource.Smplx, "spot-turn") shouldBe spotTurnSmplxCapture
    forTake(CaptureSource.SmplxClothed, "spot-turn") shouldBe spotTurnSmplxClothedCapture
    forTake(CaptureSource.Gvhmr, "spot-turn") shouldBe basicStepGvhmrCapture
    forTake(CaptureSource.Smplx, "she-goes") shouldBe sheGoesSmplxCapture
    forTake(CaptureSource.SmplxClothed, "she-goes") shouldBe sheGoesSmplxClothedCapture
    forTake(CaptureSource.Gvhmr, "she-goes") shouldBe basicStepGvhmrCapture
  }
