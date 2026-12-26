package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class CaptureStagePolicySpec extends AnyFunSuite:

  test("SmplxDslStage is hidden whenever a captured GLB figure is active (prevents lingering mannequins)") {
    assert(CaptureStagePolicy.showsSmplxDsl(BodyModel.SmplxClothed, hasCaptured = false))
    assert(!CaptureStagePolicy.showsSmplxDsl(BodyModel.SmplxClothed, hasCaptured = true))
    assert(!CaptureStagePolicy.showsSmplxDsl(BodyModel.FlowHmrClothedCapture, hasCaptured = false))
    assert(!CaptureStagePolicy.showsSmplxDsl(BodyModel.FlowHmrClothedCapture, hasCaptured = true))
    assert(!CaptureStagePolicy.showsSmplxDsl(BodyModel.PromptHmrClothedCapture, hasCaptured = true))
    assert(!CaptureStagePolicy.showsSmplxDsl(BodyModel.Mannequin, hasCaptured = false))
  }

  test("procedural Mannequins are hidden whenever a captured GLB figure is active") {
    assert(CaptureStagePolicy.showsProceduralMannequins(BodyModel.Mannequin, hasCaptured = false))
    assert(!CaptureStagePolicy.showsProceduralMannequins(BodyModel.Mannequin, hasCaptured = true))
    assert(!CaptureStagePolicy.showsProceduralMannequins(BodyModel.SmplxClothed, hasCaptured = false))
    assert(!CaptureStagePolicy.showsProceduralMannequins(BodyModel.FlowHmrClothedCapture, hasCaptured = true))
  }

  test("captured footprints are active on all clothed models including SmplxClothed showing extra clips") {
    assert(CaptureStagePolicy.showsCaptureFootprints(BodyModel.FlowHmrClothedCapture, hasCaptured = true))
    assert(CaptureStagePolicy.showsCaptureFootprints(BodyModel.PromptHmrClothedCapture, hasCaptured = true))
    assert(CaptureStagePolicy.showsCaptureFootprints(BodyModel.SmplxClothed, hasCaptured = true))
    assert(!CaptureStagePolicy.showsCaptureFootprints(BodyModel.SmplxClothed, hasCaptured = false))
    assert(!CaptureStagePolicy.showsCaptureFootprints(BodyModel.Mannequin, hasCaptured = true))
    assert(!CaptureStagePolicy.showsCaptureFootprints(BodyModel.FlowHmrClothedCapture, hasCaptured = false))
  }

  test("LRU cache evicts oldest non-active assets beyond maxEntries and never evicts the active asset") {
    var order = Vector.empty[String]
    for i <- 1 to 10 do order = CaptureStagePolicy.touchLru(order, s"clip-$i")
    val (kept, evicted) = CaptureStagePolicy.evictLru(order, keep = Some("clip-1"), maxEntries = 8)
    assert(kept.size == 8)
    assert(kept.contains("clip-1"))
    assert(evicted == Vector("clip-2", "clip-3"))

    // touching an existing asset moves it to the MRU end
    val touched = CaptureStagePolicy.touchLru(kept, "clip-4")
    assert(touched.last == "clip-4")
    assert(touched.distinct.size == touched.size)
  }
