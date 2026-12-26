package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The SMPL-X / SMPL-H body-model captures: the same GVHMR motion and beat calibration on other GLBs. */
class BodyModelCaptureSpec extends AnyFunSuite with Matchers:
  import CapturedFigures.*

  test("the GVHMR calibration stays exactly as measured") {
    basicStepGvhmrCapture.binding.firstCountAt shouldBe 1.161
    basicStepGvhmrCapture.binding.secondsPerCount shouldBe 0.3111
    basicStepGvhmrCapture.binding.sourceBpm shouldBe 192.86 +- 0.01
  }

  test("SMPL-X and SMPL-H use their own GLBs with the GVHMR timing and frames") {
    basicStepSmplxCapture.clip.asset shouldBe "mocap/salsa_basic_gvhmr_smplx.glb"
    basicStepSmplhCapture.clip.asset shouldBe "mocap/salsa_basic_gvhmr_smplh.glb"
    basicStepSmplxCapture.clip.source shouldBe CaptureSource.Smplx
    basicStepSmplhCapture.clip.source shouldBe CaptureSource.Smplh
    for c <- List(basicStepSmplxCapture, basicStepSmplhCapture) do
      c.binding.copy(clip = basicStepGvhmrClip) shouldBe basicStepGvhmrCapture.binding
      c.clip.frames shouldBe 340
      c.clip.durationSeconds shouldBe 11.3113 +- 1e-4
      c.clip.leaderAnimation shouldBe "LeaderCapture"
      c.clip.followerAnimation shouldBe "FollowerCapture"
      c.figure shouldBe basicStepGvhmrCapture.figure
      c.binding.barsInClip shouldBe 4
  }

  test("every source has its capture, and the viewers offer all four, GVHMR first") {
    CaptureSource.values.foreach(s => forSource(s).clip.source shouldBe s)
    // the clothed SMPL-X capture is offered by the main viewer only (not by the spike's clip list)
    val mainViewerOnly = Set(CaptureSource.SmplxClothed, CaptureSource.FlowHmrClothed, CaptureSource.FlowHmrSmplh, CaptureSource.PromptHmrClothed)
    CaptureSource.values.filterNot(mainViewerOnly).foreach(s => bySource(s) shouldBe List(forSource(s)))
    mainViewerOnly.foreach(s => bySource(s) shouldBe Nil)
    viewerOrder.map(_.clip.source) shouldBe List(CaptureSource.Gvhmr, CaptureSource.StandIn, CaptureSource.Smplx, CaptureSource.Smplh)
    CapturedFigures.all.map(_.clip.asset).distinct.size shouldBe 4
  }

  test("the stand-in keeps its own first guess") {
    basicStepCapture.binding.firstCountAt shouldBe 1.2
    basicStepCapture.binding.secondsPerCount shouldBe 0.434
  }
