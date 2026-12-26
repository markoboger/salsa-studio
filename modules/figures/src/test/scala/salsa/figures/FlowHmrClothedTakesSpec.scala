package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class FlowHmrClothedTakesSpec extends AnyFunSuite with Matchers:
  import CapturedFigures.*

  private val flowHmrTakes: List[(String, CapturedFigure, CapturedFigure, String, String, String)] = List(
    (
      "crossbody-lead",
      crossbodyLeadFlowHmrSmplxClothedCapture,
      crossbodyLeadSmplxClothedCapture,
      "mocap/salsa_crossbody_lead_flowhmr_smplx_clothed.glb",
      "mocap/salsa_crossbody_lead_gvhmr_smplx_clothed.glb",
      "mocap/salsa_crossbody_lead_gvhmr_smplx.glb"
    ),
    (
      "spot-turn",
      spotTurnFlowHmrSmplxClothedCapture,
      spotTurnSmplxClothedCapture,
      "mocap/salsa_spot_turn_flowhmr_smplx_clothed.glb",
      "mocap/salsa_spot_turn_gvhmr_smplx_clothed.glb",
      "mocap/salsa_spot_turn_gvhmr_smplx.glb"
    ),
    (
      "she-goes",
      sheGoesFlowHmrSmplxClothedCapture,
      sheGoesSmplxClothedCapture,
      "mocap/salsa_she_goes_flowhmr_smplx_clothed.glb",
      "mocap/salsa_she_goes_gvhmr_smplx_clothed.glb",
      "mocap/salsa_she_goes_gvhmr_smplx.glb"
    ),
    (
      "behind-the-back-spot-turn",
      behindTheBackSpotTurnFlowHmrSmplxClothedCapture,
      behindTheBackSpotTurnSmplxClothedCapture,
      "mocap/salsa_behind_the_back_flowhmr_smplx_clothed.glb",
      "mocap/salsa_behind_the_back_gvhmr_smplx_clothed.glb",
      "mocap/salsa_behind_the_back_gvhmr_smplx.glb"
    ),
    (
      "inside-turn",
      insideTurnFlowHmrSmplxClothedCapture,
      insideTurnSmplxClothedCapture,
      "mocap/salsa_inside_turn_flowhmr_smplx_clothed.glb",
      "mocap/salsa_inside_turn_gvhmr_smplx_clothed.glb",
      "mocap/salsa_inside_turn_gvhmr_smplx.glb"
    )
  )

  test("forTake resolves all five FlowHmrClothed takes to their FlowHMR clothed GLB with preserved calibration") {
    for (takeId, expectedFlowHmr, gvhmrClothed, flowHmrAsset, _, _) <- flowHmrTakes do
      val resolved = forTake(CaptureSource.FlowHmrClothed, takeId)
      resolved shouldBe expectedFlowHmr
      resolved.clip.asset shouldBe flowHmrAsset
      resolved.clip.source shouldBe CaptureSource.FlowHmrClothed
      resolved.clip.durationSeconds shouldBe gvhmrClothed.clip.durationSeconds
      resolved.clip.fps shouldBe gvhmrClothed.clip.fps
      resolved.binding.firstCountAt shouldBe gvhmrClothed.binding.firstCountAt
      resolved.binding.secondsPerCount shouldBe gvhmrClothed.binding.secondsPerCount
      resolved.figure shouldBe gvhmrClothed.figure
  }

  test("forTake keeps SmplxClothed and Smplx mapped to GVHMR assets for all five takes") {
    for (takeId, _, gvhmrClothed, _, gvhmrClothedAsset, gvhmrPlainAsset) <- flowHmrTakes do
      val clothed = forTake(CaptureSource.SmplxClothed, takeId)
      clothed shouldBe gvhmrClothed
      clothed.clip.asset shouldBe gvhmrClothedAsset
      clothed.clip.source shouldBe CaptureSource.SmplxClothed

      val plain = forTake(CaptureSource.Smplx, takeId)
      plain.clip.asset shouldBe gvhmrPlainAsset
      plain.clip.source shouldBe CaptureSource.Smplx
  }

  test("forTake resolves basic under FlowHmrClothed to the Basic Step FlowHMR clothed GLB") {
    val basic = forTake(CaptureSource.FlowHmrClothed, "basic")
    basic shouldBe basicStepFlowHmrSmplxClothedCapture
    basic.clip.asset shouldBe "mocap/salsa_basic_flowhmr_smplx_clothed.glb"
    basic.clip.source shouldBe CaptureSource.FlowHmrClothed
  }
