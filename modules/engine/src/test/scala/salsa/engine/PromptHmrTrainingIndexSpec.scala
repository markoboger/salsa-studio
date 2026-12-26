package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class PromptHmrTrainingIndexSpec extends AnyFunSuite:
  private val promptJson =
    """{
      |  "version": 1,
      |  "source": "prompthmr",
      |  "hands": "mean",
      |  "clips": {
      |    "yt:K9jNJCZ420E:01": {
      |      "asset": "mocap/training_prompthmr/K9jNJCZ420E/01_BasicStep_closed_prompthmr_smplx_clothed.glb",
      |      "durationSeconds": 6.7067,
      |      "fps": 29.97002997002997,
      |      "batch": "training_84",
      |      "source": "prompthmr"
      |    },
      |    "yt:ekuRErhF_l4:01": {
      |      "asset": "mocap/training_prompthmr/ekuRErhF_l4/01_Setenta_prompthmr_smplx_clothed.glb",
      |      "durationSeconds": 10.4771,
      |      "fps": 29.97002997002997,
      |      "batch": "training_84",
      |      "source": "prompthmr"
      |    },
      |    "yt:dance_dojo_on1:01": {
      |      "asset": "mocap/training_prompthmr/dance_dojo_on1/01_FjuphdzCM48_prompthmr_smplx_clothed.glb",
      |      "durationSeconds": 21.8,
      |      "fps": 29.97,
      |      "batch": "dance_dojo_on1",
      |      "source": "prompthmr"
      |    }
      |  }
      |}""".stripMargin

  private val gvhmr = Map(
    "yt:K9jNJCZ420E:01" -> TrainingMocapEntry("yt:K9jNJCZ420E:01",
      "mocap/training/K9jNJCZ420E/01_BasicStep_closed_gvhmr_smplx_clothed.glb", 8.0333, 30.0),
    "yt:K9jNJCZ420E:02" -> TrainingMocapEntry("yt:K9jNJCZ420E:02",
      "mocap/training/K9jNJCZ420E/02_BasicStep_open_gvhmr_smplx_clothed.glb", 8.2333, 30.0)
  )

  test("PromptHmrTrainingIndex has its own URL next to the GVHMR training index") {
    assert(PromptHmrTrainingIndex.IndexUrl == "mocap/training_prompthmr/index.json")
    assert(TrainingMocapIndex.IndexUrl == "mocap/training/index.json")
  }

  test("decode reads the PromptHMR training index including batch entries of all batches") {
    val decoded = PromptHmrTrainingIndex.decode(promptJson)
    assert(decoded.size == 3)
    assert(decoded("yt:K9jNJCZ420E:01").asset ==
      "mocap/training_prompthmr/K9jNJCZ420E/01_BasicStep_closed_prompthmr_smplx_clothed.glb")
    assert(math.abs(decoded("yt:ekuRErhF_l4:01").durationSeconds - 10.4771) < 1e-6)
    assert(decoded("yt:dance_dojo_on1:01").asset.startsWith("mocap/training_prompthmr/dance_dojo_on1/"))
    assert(PromptHmrTrainingIndex.decode("").isEmpty)
  }

  test("Body = PromptHMR selects the PromptHMR GLB, every other body keeps the GVHMR training GLB") {
    val prompt = PromptHmrTrainingIndex.decode(promptJson)
    val p = PromptHmrTrainingIndex.entryFor("yt:K9jNJCZ420E:01", BodyModel.PromptHmrClothedCapture, gvhmr, prompt)
    assert(p.exists(_.asset.contains("_prompthmr_")))
    for m <- Seq(BodyModel.FlowHmrClothedCapture, BodyModel.SmplxClothed, BodyModel.Mannequin) do
      val g = PromptHmrTrainingIndex.entryFor("yt:K9jNJCZ420E:01", m, gvhmr, prompt)
      assert(g.map(_.asset) == gvhmr.get("yt:K9jNJCZ420E:01").map(_.asset), m.toString)
  }

  test("a clip without a PromptHMR GLB is pending under PromptHMR instead of silently showing GVHMR") {
    val prompt = PromptHmrTrainingIndex.decode(promptJson)
    assert(PromptHmrTrainingIndex.entryFor("yt:K9jNJCZ420E:02", BodyModel.PromptHmrClothedCapture, gvhmr, prompt).isEmpty)
    assert(PromptHmrTrainingIndex.entryFor("yt:K9jNJCZ420E:02", BodyModel.FlowHmrClothedCapture, gvhmr, prompt).isDefined)
  }

  test("source label names the shown mocap source") {
    assert(PromptHmrTrainingIndex.sourceLabel(BodyModel.PromptHmrClothedCapture) == "PromptHMR (Clothed, Capture)")
    assert(PromptHmrTrainingIndex.sourceLabel(BodyModel.FlowHmrClothedCapture) == "GVHMR (Clothed, Capture)")
  }

  test("a training clip missing from GVHMR falls back to its PromptHMR GLB instead of staying hidden") {
    val prompt = PromptHmrTrainingIndex.decode(promptJson)
    val fallback = PromptHmrTrainingIndex.entryFor("yt:ekuRErhF_l4:01", BodyModel.FlowHmrClothedCapture, gvhmr, prompt)
    assert(fallback.exists(_.asset.contains("_prompthmr_")))
    assert(PromptHmrTrainingIndex.showsPromptHmr("yt:ekuRErhF_l4:01", BodyModel.FlowHmrClothedCapture, gvhmr))
    assert(PromptHmrTrainingIndex.sourceLabel(BodyModel.FlowHmrClothedCapture, "yt:ekuRErhF_l4:01", gvhmr) == "PromptHMR (Clothed, Capture)")
  }
