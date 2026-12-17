package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import CapturedFigures.*

class CrossbodyLeadCaptureSpec extends AnyFunSuite with Matchers:

  test("the Crossbody Lead clip: 379 frames at 29.97 fps, 12.6126 s, on the plain and the clothed SMPL-X GLB") {
    crossbodyLeadSmplxClip.durationSeconds shouldBe 12.6126 +- 1e-4
    crossbodyLeadSmplxClip.fps shouldBe videoFps
    crossbodyLeadSmplxClip.frameAt(crossbodyLeadSmplxClip.durationSeconds) shouldBe 378
    crossbodyLeadSmplxClip.asset shouldBe "mocap/salsa_crossbody_lead_gvhmr_smplx.glb"
    crossbodyLeadSmplxClothedClip.asset shouldBe "mocap/salsa_crossbody_lead_gvhmr_smplx_clothed.glb"
    crossbodyLeadSmplxClip.source shouldBe CaptureSource.Smplx
    crossbodyLeadSmplxClothedClip.source shouldBe CaptureSource.SmplxClothed
    crossbodyLeadSmplxClothedClip.durationSeconds shouldBe crossbodyLeadSmplxClip.durationSeconds
  }

  test("the measured beat: count 1 at 1.074 s, 0.3152 s per count (190.4 bpm), 4 whole bars in the clip") {
    val b = crossbodyLeadSmplxCapture.binding
    b.firstCountAt shouldBe 1.074
    b.secondsPerCount shouldBe 0.3152
    b.sourceBpm shouldBe 190.36 +- 0.05
    b.barsInClip shouldBe 4
    crossbodyLeadSmplxClothedCapture.binding.firstCountAt shouldBe b.firstCountAt
    crossbodyLeadSmplxClothedCapture.binding.secondsPerCount shouldBe b.secondsPerCount
    // the last bar's count 8 still lies inside the clip
    b.firstCountAt + (4 * 8 - 1) * b.secondsPerCount should be < crossbodyLeadSmplxClip.durationSeconds
  }

  test("the count clock walks the Crossbody Lead clip: count n of bar k at firstCountAt + (8 (k - 1) + n - 1) x spc") {
    val c = crossbodyLeadSmplxClothedCapture
    for bar <- 1 to 4; n <- 1 to 8 do
      val t = c.onBar(bar).clipTimeAt(n - 1.0)
      t shouldBe 1.074 + (8 * (bar - 1) + n - 1) * 0.3152 +- 1e-9
  }

  test("takes per source: the Crossbody Lead on SMPL-X (plain, clothed), the Basic Step everywhere else") {
    forTake(CaptureSource.Smplx, "crossbody-lead") shouldBe crossbodyLeadSmplxCapture
    forTake(CaptureSource.SmplxClothed, "crossbody-lead") shouldBe crossbodyLeadSmplxClothedCapture
    forTake(CaptureSource.Gvhmr, "crossbody-lead") shouldBe basicStepGvhmrCapture
    for s <- CaptureSource.values do forTake(s, "basic") shouldBe forSource(s)
    forSource(CaptureSource.SmplxClothed) shouldBe basicStepSmplxClothedCapture
    basicStepSmplxClothedCapture.clip.asset shouldBe "mocap/salsa_basic_gvhmr_smplx_clothed.glb"
    basicStepSmplxClothedCapture.binding.firstCountAt shouldBe gvhmrFirstCountAt
    crossbodyLeadSources shouldBe Set(CaptureSource.Smplx, CaptureSource.SmplxClothed)
    CrossbodyLeadName shouldBe "Crossbody Lead"
  }
