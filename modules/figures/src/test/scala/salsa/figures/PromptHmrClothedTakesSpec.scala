package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class PromptHmrClothedTakesSpec extends AnyFunSuite with Matchers:
  import CapturedFigures.*

  private val takes: List[(String, CapturedFigure, CapturedFigure, String)] = List(
    ("basic", basicStepPromptHmrSmplxClothedCapture, basicStepFlowHmrSmplxClothedCapture,
      "mocap/salsa_basic_prompthmr_smplx_clothed.glb"),
    ("crossbody-lead", crossbodyLeadPromptHmrSmplxClothedCapture, crossbodyLeadFlowHmrSmplxClothedCapture,
      "mocap/salsa_crossbody_lead_prompthmr_smplx_clothed.glb"),
    ("spot-turn", spotTurnPromptHmrSmplxClothedCapture, spotTurnFlowHmrSmplxClothedCapture,
      "mocap/salsa_spot_turn_prompthmr_smplx_clothed.glb"),
    ("she-goes", sheGoesPromptHmrSmplxClothedCapture, sheGoesFlowHmrSmplxClothedCapture,
      "mocap/salsa_she_goes_prompthmr_smplx_clothed.glb"),
    ("behind-the-back-spot-turn", behindTheBackSpotTurnPromptHmrSmplxClothedCapture, behindTheBackSpotTurnFlowHmrSmplxClothedCapture,
      "mocap/salsa_behind_the_back_prompthmr_smplx_clothed.glb"),
    ("inside-turn", insideTurnPromptHmrSmplxClothedCapture, insideTurnFlowHmrSmplxClothedCapture,
      "mocap/salsa_inside_turn_prompthmr_smplx_clothed.glb")
  )

  test("CaptureSource.PromptHmrClothed has its own id and is found by it") {
    CaptureSource.PromptHmrClothed.id shouldBe "prompthmr-clothed"
    CaptureSource.byId("prompthmr-clothed") shouldBe Some(CaptureSource.PromptHmrClothed)
    CaptureSource.byId("flowhmr-clothed") shouldBe Some(CaptureSource.FlowHmrClothed)
  }

  test("forTake resolves all six Library of Dance takes on PromptHmrClothed to their PromptHMR clothed GLB") {
    for (takeId, expected, flow, asset) <- takes do
      val resolved = forTake(CaptureSource.PromptHmrClothed, takeId)
      resolved shouldBe expected
      resolved.clip.asset shouldBe asset
      resolved.clip.source shouldBe CaptureSource.PromptHmrClothed
      resolved.clip.leaderAnimation shouldBe "LeaderCapture"
      resolved.clip.followerAnimation shouldBe "FollowerCapture"
      // same video frames as the FlowHMR take: duration, fps and beat calibration are shared
      resolved.clip.durationSeconds shouldBe flow.clip.durationSeconds
      resolved.clip.fps shouldBe flow.clip.fps
      resolved.binding.firstCountAt shouldBe flow.binding.firstCountAt
      resolved.binding.secondsPerCount shouldBe flow.binding.secondsPerCount
      resolved.figure shouldBe flow.figure
  }

  test("forTake keeps FlowHMR mapped to the FlowHMR clothed GLBs for all six takes") {
    for (takeId, _, flow, _) <- takes do
      val resolved = forTake(CaptureSource.FlowHmrClothed, takeId)
      resolved shouldBe flow
      resolved.clip.asset should include("flowhmr")
      resolved.clip.source shouldBe CaptureSource.FlowHmrClothed
  }

  test("an unknown take on PromptHmrClothed falls back to the PromptHMR Basic Step") {
    forTake(CaptureSource.PromptHmrClothed, "no-such-take") shouldBe basicStepPromptHmrSmplxClothedCapture
    forSource(CaptureSource.PromptHmrClothed) shouldBe basicStepPromptHmrSmplxClothedCapture
  }
