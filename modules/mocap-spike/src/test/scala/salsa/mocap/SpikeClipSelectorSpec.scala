package salsa.mocap

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import salsa.figures.CapturedFigures

/** The spike viewer's 4-way clip selector: gvhmr, standin, smplx, smplh. */
class SpikeClipSelectorSpec extends AnyFunSuite with Matchers:
  private def viewer(q: String) = SpikeSettings.fromQuery(q, CapturedFigures.viewerOrder, Some(CapturedFigures.viewerDefaultBpm))

  test("every clip id selects its capture and keeps the controls and the 138 bpm start") {
    viewer("?clip=smplx").captured.clip shouldBe CapturedFigures.basicStepSmplxClip
    viewer("?clip=smplh").captured.clip shouldBe CapturedFigures.basicStepSmplhClip
    viewer("?clip=gvhmr").captured.clip shouldBe CapturedFigures.basicStepGvhmrClip
    viewer("?clip=standin").captured.clip shouldBe CapturedFigures.basicStepClip
    val s = viewer("?clip=smplh&from=5&to=8&bar=2&once=1")
    s.captured shouldBe CapturedFigures.basicStepSmplhCapture.onBar(2).onCounts(5, 8).once
    s.bpm shouldBe 138.0
  }

  test("SMPL-X and SMPL-H share the GVHMR beat, so the video tempo button gives 192.8 bpm") {
    for id <- List("smplx", "smplh") do
      viewer(s"?clip=${id}").captured.binding.sourceBpm shouldBe CapturedFigures.basicStepGvhmrCapture.binding.sourceBpm
      viewer(s"?clip=${id}").barsInClip shouldBe 4
  }

  test("an unknown clip id falls back to the GVHMR capture") {
    viewer("?clip=mhr").captured shouldBe CapturedFigures.basicStepGvhmrCapture
  }
