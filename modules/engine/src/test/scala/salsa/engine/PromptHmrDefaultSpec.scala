package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

/** PromptHMR is the default Body (Marko, 2026-12-27); legacy session states must not bring FlowHMR back. */
class PromptHmrDefaultSpec extends AnyFunSuite:
  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]

  private val legacyFlowDefault = "v1;bpm=138;beat=0;timing=On1;figure=BasicStep;cam=0.4,1.9,3.6,0,0.9,0"
  private val legacyFlowExplicit = legacyFlowDefault + ";cm=flowhmr-clothed"

  test("PromptHMR (Clothed, Capture) is the default Body, also for a fresh start") {
    assert(BodyModel.Default == BodyModel.PromptHmrClothedCapture)
    assert(CaptureSettings.Default.model == BodyModel.PromptHmrClothedCapture)
    assert(PlaybackState.Default.capture.model == BodyModel.PromptHmrClothedCapture)
    assert(PlaybackState.StartupBody == BodyModel.PromptHmrClothedCapture)
    assert(PlaybackState.startup(None).capture.model == BodyModel.PromptHmrClothedCapture)
    assert(PlaybackState.startup(Some("broken")).capture.model == BodyModel.PromptHmrClothedCapture)
    assert(PlaybackState.startup(Some(legacyFlowDefault)).capture.model == BodyModel.PromptHmrClothedCapture)
  }

  test("the playback storage key is v4, and the older keys (v1, v2, v3) are dropped") {
    assert(PlaybackState.StorageKey == "salsa-studio:playback:v4")
    assert(PlaybackState.LegacyStorageKeys == List("salsa-studio:playback", "salsa-studio:playback:v2", "salsa-studio:playback:v3"))
    assert(!PlaybackState.LegacyStorageKeys.contains(PlaybackState.StorageKey))
    val main = readFile("modules/web/src/main/scala/salsa/web/Main.scala")
    assert(main.contains("sessionStorage.getItem(PlaybackState.StorageKey)"))
    assert(main.contains("sessionStorage.setItem(PlaybackState.StorageKey"))
    assert(main.contains("PlaybackState.LegacyStorageKeys.foreach"))
    assert(!main.contains("\"salsa-studio:playback"))
    assert(main.contains("PlaybackState.startup(storedState)"))
  }

  test("a stored state without cm= (the former FlowHMR default) decodes to PromptHMR") {
    assert(!PlaybackState.encode(PlaybackState.Default).contains("cm="))
    assert(PlaybackState.decode(legacyFlowDefault).map(_.capture.model) == Some(BodyModel.PromptHmrClothedCapture))
  }

  test("a reload never restores FlowHMR (or any other Body) from the stored session state") {
    for m <- BodyModel.values do
      val s = PlaybackState.Default.copy(capture = CaptureSettings(m))
      assert(PlaybackState.startup(Some(PlaybackState.encode(s))).capture.model == BodyModel.PromptHmrClothedCapture, m.toString)
    val flow = PlaybackState.Default.copy(capture = CaptureSettings(BodyModel.FlowHmrClothedCapture))
    assert(PlaybackState.encode(flow).contains("cm=flowhmr-clothed"))
    assert(PlaybackState.startup(Some(PlaybackState.encode(flow))).capture.model == BodyModel.PromptHmrClothedCapture)
    assert(PlaybackState.startup(Some(legacyFlowExplicit)).capture.model == BodyModel.PromptHmrClothedCapture)
  }

  test("a reload keeps the stored clip, beat and tempo while resetting the Body to PromptHMR") {
    val s = PlaybackState.Default.copy(bpm = 150.0, beat = 12.0,
      capture = CaptureSettings(BodyModel.FlowHmrClothedCapture).withTake(CaptureTake.CrossbodyLead))
    val back = PlaybackState.startup(Some(PlaybackState.encode(s)))
    assert(back.bpm == 150.0 && back.beat == 12.0)
    assert(back.capture.model == BodyModel.PromptHmrClothedCapture)
    assert(back.capture.take == CaptureTake.CrossbodyLead)
  }

  test("ArrowDown sequence from startup: every Library of Dance take stays on PromptHMR") {
    var c = PlaybackState.startup(None).capture
    assert(c.model == BodyModel.PromptHmrClothedCapture)
    for t <- CaptureTake.values do
      c = c.withTake(t).withFullClip
      val reloaded = PlaybackState.startup(Some(PlaybackState.encode(PlaybackState.Default.copy(capture = c))))
      assert(c.model == BodyModel.PromptHmrClothedCapture, t.toString)
      assert(reloaded.capture.model == BodyModel.PromptHmrClothedCapture, t.toString)
    var f = PlaybackState.startup(Some(PlaybackState.encode(PlaybackState.Default.copy(
      capture = CaptureSettings(BodyModel.FlowHmrClothedCapture).withTake(CaptureTake.SpotTurn))))).capture
    for t <- CaptureTake.values do
      f = f.withTake(t)
      assert(f.model == BodyModel.PromptHmrClothedCapture, t.toString)
  }

  test("the URL can still pick a Body on a fresh start") {
    val fresh = PlaybackState.startup(None).capture
    assert(CaptureSettings.withQueryOverride(fresh, "?cm=flowhmr-clothed").model == BodyModel.FlowHmrClothedCapture)
    assert(CaptureSettings.withQueryOverride(fresh, "?body=mannequin").model == BodyModel.Mannequin)
    assert(CaptureSettings.withQueryOverride(fresh, "?silent=1").model == BodyModel.PromptHmrClothedCapture)
  }

  test("loading a Library of Dance take keeps PromptHMR, and from a procedural Body switches to PromptHMR, not FlowHMR") {
    for m <- BodyModel.values; t <- CaptureTake.values do
      val next = CaptureSettings(m).withTake(t).model
      if m == BodyModel.FlowHmrClothedCapture then assert(next == BodyModel.FlowHmrClothedCapture, s"$m $t")
      else if m.isCapture then assert(next == BodyModel.PromptHmrClothedCapture, s"$m $t")
      else if t == CaptureTake.BasicStep then assert(next == m, s"$m $t")
      else assert(next == BodyModel.PromptHmrClothedCapture, s"$m $t")
    assert(CaptureSettings(BodyModel.SmplxClothed).withTake(CaptureTake.CrossbodyLead).model == BodyModel.PromptHmrClothedCapture)
    assert(CaptureSettings(BodyModel.Mannequin).withTake(CaptureTake.InsideTurn).model == BodyModel.PromptHmrClothedCapture)
  }
