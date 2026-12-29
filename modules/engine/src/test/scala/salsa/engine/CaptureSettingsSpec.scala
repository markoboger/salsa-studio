package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The main viewer's capture mode in the engine: BodyModel, CaptureSettings, the Transport and PlaybackState fields. */
class CaptureSettingsSpec extends AnyFunSuite with Matchers:
  private val clip = MotionClip("flowhmr", "mocap/salsa_basic_flowhmr_smplx_clothed.glb",
    durationSeconds = 339 / (30000.0 / 1001), fps = 30000.0 / 1001, source = CaptureSource.FlowHmrClothed)
  private val base = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.161, secondsPerCount = 0.3111)

  test("the default settings are PromptHMR (Clothed, Capture) with full clip looped") {
    val d = CaptureSettings.Default
    d.model shouldBe BodyModel.PromptHmrClothedCapture
    d.active shouldBe true
    d.isFullClip(4) shouldBe true
    (d.once, d.mirrored, d.phase, d.fromChoice, d.toChoice) shouldBe ((false, false, 0.0, None, None))
    d.effectiveRange(4) shouldBe ((1, 32))
    d.effectiveRange(2) shouldBe ((1, 16))
    d.effectiveBar(4) shouldBe 1
  }

  test("BodyModel exposes the 3 approved options plus PromptHMR in order and ids round trip") {
    BodyModel.values.map(_.id).toList shouldBe List("mannequin", "smplx-clothed", "flowhmr-clothed", "prompthmr-clothed")
    BodyModel.values.map(_.label).toList shouldBe List(
      "Mannequin",
      "SMPL-X Neutral (Clothed)",
      "FlowHMR (Clothed, Capture)",
      "PromptHMR (Clothed, Capture)"
    )
    BodyModel.Default shouldBe BodyModel.PromptHmrClothedCapture
    BodyModel.values.foreach(m => BodyModel.parse(m.id.toUpperCase) shouldBe Some(m))
    // removed/unknown models do not parse and fall back to Default
    for removed <- List("smplx-dsl", "gvhmr", "standin", "smplx", "smplx-clothed-capture", "smplh", "flowhmr-smplh", "mhr") do
      BodyModel.parse(removed) shouldBe None
      CaptureSettings.decodeParts(Map("cm" -> removed)).model shouldBe BodyModel.Default
      CaptureSettings.withQueryOverride(CaptureSettings(BodyModel.Mannequin), s"?cm=$removed").model shouldBe BodyModel.Default
    BodyModel.ofSource(CaptureSource.FlowHmrClothed) shouldBe BodyModel.FlowHmrClothedCapture
    BodyModel.ofSource(CaptureSource.Gvhmr) shouldBe BodyModel.Default
  }

  test("withQueryOverride parses cm and body query parameters and falls back cleanly on removed options") {
    val start = CaptureSettings.Default
    CaptureSettings.withQueryOverride(start, "") shouldBe start
    CaptureSettings.withQueryOverride(start, "?silent=1") shouldBe start
    CaptureSettings.withQueryOverride(start, "?cm=mannequin").model shouldBe BodyModel.Mannequin
    CaptureSettings.withQueryOverride(start, "?silent=1&body=smplx-clothed").model shouldBe BodyModel.SmplxClothed
    CaptureSettings.withQueryOverride(CaptureSettings(BodyModel.Mannequin), "?cm=flowhmr-clothed").model shouldBe BodyModel.FlowHmrClothedCapture
    CaptureSettings.withQueryOverride(CaptureSettings(BodyModel.Mannequin), "?cm=gvhmr").model shouldBe BodyModel.PromptHmrClothedCapture
    CaptureSettings.withQueryOverride(CaptureSettings(BodyModel.SmplxClothed), "?body=smplx-dsl").model shouldBe BodyModel.PromptHmrClothedCapture
  }

  test("SMPL-X Neutral (Clothed) is a procedural body: DSL transport, no capture, no mannequins") {
    val m = BodyModel.SmplxClothed
    m.id shouldBe "smplx-clothed"
    m.label shouldBe "SMPL-X Neutral (Clothed)"
    (m.isCapture, m.isProcedural, m.showsMannequins, m.isSmplxDsl) shouldBe ((false, true, false, true))
    BodyModel.Mannequin.showsMannequins shouldBe true
    BodyModel.FlowHmrClothedCapture.showsMannequins shouldBe false
    BodyModel.values.filterNot(_ == m).forall(!_.isSmplxDsl) shouldBe true
    BodyModel.parse("SMPLX-CLOTHED") shouldBe Some(m)
    CaptureSettings(m).active shouldBe false
    CaptureSettings(m).showsVideoWall shouldBe true
    CaptureSettings(BodyModel.Mannequin).showsVideoWall shouldBe false
    CaptureSettings(BodyModel.Mannequin).withVideoWall(true).showsVideoWall shouldBe true
    CaptureSettings(BodyModel.FlowHmrClothedCapture).showsVideoWall shouldBe true
    CaptureSettings(BodyModel.FlowHmrClothedCapture).withVideoWall(false).showsVideoWall shouldBe false
    val s = PlaybackState.Default.copy(capture = CaptureSettings(m))
    PlaybackState.decode(PlaybackState.encode(s)) shouldBe Some(s)
    Transport(beat = -1.0, capture = CaptureSettings(BodyModel.Mannequin)).withCapture(CaptureSettings(m)).beat shouldBe -1.0
  }

  test("entering a capture model from procedural models starts at 140 bpm; other switches keep the tempo") {
    CaptureSettings.bpmAfterModelChange(180, BodyModel.Mannequin, BodyModel.FlowHmrClothedCapture) shouldBe 140.0
    CaptureSettings.bpmAfterModelChange(180, BodyModel.SmplxClothed, BodyModel.FlowHmrClothedCapture) shouldBe 140.0
    CaptureSettings.bpmAfterModelChange(180, BodyModel.Mannequin, BodyModel.SmplxClothed) shouldBe 180.0
    CaptureSettings.bpmAfterModelChange(160, BodyModel.FlowHmrClothedCapture, BodyModel.Mannequin) shouldBe 160.0
    CaptureSettings.bpmAfterModelChange(160, BodyModel.FlowHmrClothedCapture, BodyModel.SmplxClothed) shouldBe 160.0
    CaptureSettings.bpmAfterModelChange(180, BodyModel.Mannequin, BodyModel.Mannequin) shouldBe 180.0
  }

  test("values are normalized: from >= 1 with from <= to, bar >= 1, phase wrapped into [0, 8), and clamped per clip") {
    CaptureSettings().withRange(0, 24) shouldBe CaptureSettings(fromChoice = Some(1), toChoice = Some(24))
    CaptureSettings().withRange(6, 3) shouldBe CaptureSettings(fromChoice = Some(6), toChoice = Some(6))
    CaptureSettings().withRange(0, 99).effectiveRange(4) shouldBe ((1, 32))
    CaptureSettings().withRange(0, 99).effectiveRange(2) shouldBe ((1, 16))
    CaptureSettings().withRange(1, 24).effectiveRange(2) shouldBe ((1, 16))
    CaptureSettings().onBar(0).effectiveRange(4) shouldBe ((1, 8))
    CaptureSettings().onBar(0).effectiveBar(4) shouldBe 1
    CaptureSettings().withPhase(9.5).phase shouldBe 1.5
    CaptureSettings().withPhase(-0.5).phase shouldBe 7.5
    CaptureSettings().withPhase(Double.NaN).phase shouldBe 0.0
  }

  test("range presets include full clip as default plus all 8-count blocks, and custom from-to spans the whole clip") {
    CaptureSettings.rangePresets(4).map(_._1) shouldBe List("1-32", "1-8", "9-16", "17-24", "25-32")
    CaptureSettings.rangePresets(3).map(_._1) shouldBe List("1-24", "1-8", "9-16", "17-24")
    CaptureSettings.rangePresets(2).map(_._1) shouldBe List("1-16", "1-8", "9-16")
    CaptureSettings.rangePresets(1).map(_._1) shouldBe List("1-8")
    CaptureSettings.parseRangePreset("1-4", 4) shouldBe None
    CaptureSettings.parseRangePreset("5-8", 4) shouldBe None
    CaptureSettings.parseRangePreset("1-32", 4) shouldBe Some((1, 32))
    CaptureSettings.parseRangePreset("1-8", 4) shouldBe Some((1, 8))
    CaptureSettings.parseRangePreset("9-16", 4) shouldBe Some((9, 16))
    CaptureSettings.parseRangePreset("17-24", 4) shouldBe Some((17, 24))
    CaptureSettings.parseRangePreset("25-32", 4) shouldBe Some((25, 32))
    CaptureSettings.parseRangePreset("25-32", 3) shouldBe None
    CaptureSettings.rangeLabel(CaptureSettings(), 4) shouldBe "1-32"
    CaptureSettings.rangeLabel(CaptureSettings(), 3) shouldBe "1-24"
    CaptureSettings.rangeLabel(CaptureSettings(), 2) shouldBe "1-16"
    CaptureSettings.rangeLabel(CaptureSettings(), 1) shouldBe "1-8"
    CaptureSettings().effectiveRange(4) shouldBe ((1, 32))
    CaptureSettings().effectiveRange(2) shouldBe ((1, 16))
    CaptureSettings().isFullClip(4) shouldBe true
    CaptureSettings().withEightCountRange(1).effectiveRange(4) shouldBe ((1, 8))
    CaptureSettings().withEightCountRange(2).effectiveRange(4) shouldBe ((9, 16))
    CaptureSettings().withEightCountRange(3).effectiveRange(4) shouldBe ((17, 24))
    CaptureSettings().withEightCountRange(4).effectiveRange(4) shouldBe ((25, 32))
    CaptureSettings.rangeLabel(CaptureSettings().withEightCountRange(1), 4) shouldBe "1-8"
    CaptureSettings.rangeLabel(CaptureSettings().withEightCountRange(2), 4) shouldBe "9-16"
    CaptureSettings.rangeLabel(CaptureSettings().withEightCountRange(3), 4) shouldBe "17-24"
    CaptureSettings.rangeLabel(CaptureSettings().withEightCountRange(4), 4) shouldBe "25-32"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(1, 32), 4) shouldBe "1-32"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(9, 16), 4) shouldBe "9-16"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(1, 16), 4) shouldBe "custom"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(5, 20), 4) shouldBe "custom"
    val b2 = CaptureSettings(BodyModel.FlowHmrClothedCapture).withRange(1, 24).withEightCountRange(2)
    b2.effectiveRange(4) shouldBe ((9, 16))
    b2.withFullClip.effectiveRange(4) shouldBe ((1, 32))
    b2.withFullClip.isFullClip(4) shouldBe true
  }

  test("applyTo plays the full clip by default and supports arbitrary multi-bar ranges, once, mirrored and phase") {
    val full = CaptureSettings(BodyModel.FlowHmrClothedCapture).applyTo(base)
    full.playedCounts shouldBe CountRange(1, 32)
    full.playedCounts.length shouldBe 32
    full.controls.loop shouldBe true
    full.controls.mirrored shouldBe false
    full.controls.phaseOffset shouldBe 0.0
    full.clipTimeAt(0.0) shouldBe base.binding.firstCountAt +- 1e-9
    full.clipTimeAt(8.0) shouldBe (base.binding.firstCountAt + 8 * base.binding.secondsPerCount) +- 1e-9
    full.clipTimeAt(24.0) shouldBe (base.binding.firstCountAt + 24 * base.binding.secondsPerCount) +- 1e-9
    full.clipTimeAt(32.0) shouldBe full.clipTimeAt(0.0) +- 1e-9

    val r124 = CaptureSettings(BodyModel.FlowHmrClothedCapture).withRange(1, 24).applyTo(base)
    r124.playedCounts shouldBe CountRange(1, 24)
    r124.playedCounts.length shouldBe 24
    r124.countAt(0.0) shouldBe 1
    r124.countAt(8.0) shouldBe 1
    r124.countAt(23.0) shouldBe 8
    r124.clipTimeAt(24.0) shouldBe r124.clipTimeAt(0.0) +- 1e-9

    val r520 = CaptureSettings(BodyModel.FlowHmrClothedCapture).withRange(5, 20).withOnce(true).withMirrored(true).withPhase(0.5).applyTo(base)
    r520.playedCounts shouldBe CountRange(5, 20)
    r520.playedCounts.length shouldBe 16
    r520.countAt(0.0) shouldBe 5
    r520.countAt(4.0) shouldBe 1
    r520.countAt(15.0) shouldBe 4
    r520.controls.loop shouldBe false
    r520.controls.mirrored shouldBe true
    r520.controls.phaseOffset shouldBe 0.5
    r520.isFinishedAt(14.9) shouldBe false
    r520.isFinishedAt(15.5) shouldBe true
    r520.clipTimeAt(0.0) shouldBe (base.binding.firstCountAt + 4.5 * base.binding.secondsPerCount) +- 1e-9

    val bar2 = CaptureSettings(BodyModel.FlowHmrClothedCapture).withEightCountRange(2).applyTo(base)
    bar2.playedCounts shouldBe CountRange(9, 16)
    bar2.playedCounts.length shouldBe 8
    bar2.countAt(0.0) shouldBe 1
    bar2.clipTimeAt(0.0) shouldBe (base.binding.firstCountAt + 8 * base.binding.secondsPerCount) +- 1e-9
    bar2.clipTimeAt(8.0) shouldBe bar2.clipTimeAt(0.0) +- 1e-9

    val sub = CaptureSettings(BodyModel.FlowHmrClothedCapture).withRange(5, 8).onBar(2).applyTo(base)
    sub.playedCounts shouldBe CountRange(13, 16)
    sub.countAt(0.0) shouldBe 5
    sub.clipTimeAt(0.0) shouldBe (base.binding.firstCountAt + 12 * base.binding.secondsPerCount) +- 1e-9
  }

  test("barAt reports the 1-based bar of the uncontrolled clip") {
    val first = base.binding.firstCountAt
    val spc   = base.binding.secondsPerCount
    CaptureSettings.barAt(base, first) shouldBe 1
    CaptureSettings.barAt(base, first + 7.9 * spc) shouldBe 1
    CaptureSettings.barAt(base, first + 8.0 * spc) shouldBe 2
    CaptureSettings.barAt(base, first + 16.0 * spc) shouldBe 3
    CaptureSettings.barAt(base, first + 24.0 * spc) shouldBe 4
  }

  test("encodeParts omits defaults and decodeParts round-trips and falls back on bad input") {
    CaptureSettings.encodeParts(CaptureSettings.Default) shouldBe Nil
    CaptureSettings.decodeParts(Map.empty) shouldBe CaptureSettings.Default
    val s = CaptureSettings(BodyModel.Mannequin, Some(5), Some(20), once = true, mirrored = true, phase = 1.5)
    val kv = CaptureSettings.encodeParts(s).map { p => val a = p.split("=", 2); a(0) -> a(1) }.toMap
    kv shouldBe Map("cm" -> "mannequin", "cf" -> "5", "ct" -> "20", "co" -> "1", "cx" -> "1", "cp" -> "1.5")
    CaptureSettings.decodeParts(kv) shouldBe s
    val s2 = CaptureSettings(BodyModel.FlowHmrClothedCapture).withEightCountRange(2)
    val kv2 = CaptureSettings.encodeParts(s2).map { p => val a = p.split("=", 2); a(0) -> a(1) }.toMap
    // FlowHMR is no longer the default, so it is written explicitly and survives a reload
    kv2 shouldBe Map("cm" -> "flowhmr-clothed", "cf" -> "9", "ct" -> "16")
    CaptureSettings.decodeParts(kv2) shouldBe s2
    // legacy cb key still decodes cleanly (removed cm falls back to Default)
    CaptureSettings.decodeParts(Map("cm" -> "flowhmr-clothed", "cf" -> "5", "ct" -> "8", "cb" -> "2")) shouldBe
      CaptureSettings(BodyModel.FlowHmrClothedCapture).withRange(13, 16)
    CaptureSettings.decodeParts(Map("cm" -> "gvhmr", "cb" -> "3")) shouldBe
      CaptureSettings(BodyModel.PromptHmrClothedCapture).withEightCountRange(3)
    CaptureSettings.decodeParts(Map("cm" -> "bogus", "cf" -> "x", "ct" -> "y", "cp" -> "NaN")) shouldBe CaptureSettings.Default
  }

class TransportCaptureSpec extends AnyFunSuite with Matchers:
  private val clip = MotionClip("flowhmr", "mocap/salsa_basic_flowhmr_smplx_clothed.glb", durationSeconds = 11.3, fps = 29.97,
    source = CaptureSource.FlowHmrClothed)
  private val base = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.161, secondsPerCount = 0.3111)

  test("a Transport defaults to PromptHMR (Clothed, Capture) and keeps goToCount behavior") {
    Transport() shouldBe Transport(false, 0.0, None, CaptureSettings.Default)
    Transport().capture.active shouldBe true
    Transport(playing = true, beat = 5.2).goToCount(3) shouldBe Transport(playing = false, beat = 2.0)
  }

  test("beat buttons, the scrubber and arrow keys keep the capture settings") {
    val s = CaptureSettings(BodyModel.FlowHmrClothedCapture).withRange(5, 8)
    val t = Transport(capture = s)
    t.goToCount(4).capture shouldBe s
    t.scrubTo(300).capture shouldBe s
    t.stepFrom(1.0, Transport.BeatStep.NextBeat).capture shouldBe s
    t.play.capture shouldBe s
    t.pauseAt(2.5).capture shouldBe s
  }

  test("entering capture from the mannequins starts at position 0 and cancels a pending closing step") {
    val fromMannequin = Transport(beat = -1.0, endAt = Some(8.0), capture = CaptureSettings(BodyModel.Mannequin))
    val t = fromMannequin.withCapture(CaptureSettings(BodyModel.FlowHmrClothedCapture))
    t.beat shouldBe 0.0
    t.endAt shouldBe None
    t.capture.model shouldBe BodyModel.FlowHmrClothedCapture
    Transport(beat = 3.25, capture = CaptureSettings(BodyModel.Mannequin)).withCapture(CaptureSettings(BodyModel.FlowHmrClothedCapture)).beat shouldBe 3.25
    val back = t.copy(beat = 2.0).withCapture(CaptureSettings(BodyModel.Mannequin))
    back.beat shouldBe 2.0
    back.capture.active shouldBe false
  }

  test("the captured count and the end of a range played once follow the transport beat") {
    val s = CaptureSettings(BodyModel.FlowHmrClothedCapture).withRange(5, 8).withOnce(true)
    val c = s.applyTo(base)
    val t = Transport(beat = 2.0, capture = s)
    t.captureCountAt(c) shouldBe 7
    t.captureFinished(c) shouldBe false
    t.copy(beat = 4.0).captureFinished(c) shouldBe true
    Transport(beat = 4.0, capture = CaptureSettings(BodyModel.Mannequin)).captureFinished(c) shouldBe false
  }

class PlaybackStateCaptureSpec extends AnyFunSuite with Matchers:
  test("a default state omits cm= and round-trips to PromptHMR (Clothed, Capture)") {
    PlaybackState.encode(PlaybackState.Default) should not include ("cm=")
    PlaybackState.decode(PlaybackState.encode(PlaybackState.Default)).map(_.capture) shouldBe Some(CaptureSettings.Default)
  }

  test("capture settings survive a reload for all 3 body models") {
    for m <- BodyModel.values do
      val s = PlaybackState.Default.copy(bpm = 138.0,
        capture = CaptureSettings(m).withRange(5, 20).withOnce(true).withPhase(0.25))
      PlaybackState.decode(PlaybackState.encode(s)) shouldBe Some(s)
  }

  test("an old stored state (no capture keys or removed model id) decodes to PromptHMR (Clothed, Capture)") {
    PlaybackState.decode("v1;bpm=170.0;beat=2.0;timing=On1;figure=Basic;cam=").map(_.capture) shouldBe Some(CaptureSettings.Default)
    PlaybackState.decode("v1;bpm=138.0;beat=2.0;timing=On1;figure=Basic;cam=;cm=gvhmr").map(_.capture.model) shouldBe Some(BodyModel.PromptHmrClothedCapture)
    PlaybackState.decode("v1;bpm=138.0;beat=2.0;timing=On1;figure=Basic;cam=;cm=smplx-clothed-capture").map(_.capture.model) shouldBe Some(BodyModel.PromptHmrClothedCapture)
  }

  test("FlowHMR (Clothed, Capture) plays the captured takes on the clothed bodies") {
    val m = BodyModel.FlowHmrClothedCapture
    (m.id, m.label) shouldBe (("flowhmr-clothed", "FlowHMR (Clothed, Capture)"))
    (m.isCapture, m.isSmplxDsl, m.videoWallByDefault) shouldBe ((true, false, true))
    m.source shouldBe Some(salsa.dsl.CaptureSource.FlowHmrClothed)
    BodyModel.ofSource(salsa.dsl.CaptureSource.FlowHmrClothed) shouldBe m
  }

  test("takes: capture-only takes exist on the clothed capture models FlowHMR and PromptHMR only") {
    CaptureTake.values.map(_.id).toList shouldBe List("basic", "crossbody-lead", "spot-turn", "she-goes", "behind-the-back-spot-turn", "inside-turn")
    CaptureTake.parse("Crossbody Lead") shouldBe Some(CaptureTake.CrossbodyLead)
    for m <- BodyModel.values do
      CaptureTake.BasicStep.availableOn(m) shouldBe true
      CaptureTake.CrossbodyLead.availableOn(m) shouldBe (m == BodyModel.FlowHmrClothedCapture || m == BodyModel.PromptHmrClothedCapture)
    for m <- BodyModel.values do
      CaptureTake.modelFor(CaptureTake.CrossbodyLead, m) shouldBe
        (if m == BodyModel.FlowHmrClothedCapture then BodyModel.FlowHmrClothedCapture else BodyModel.PromptHmrClothedCapture)
  }

  test("withTake switches to PromptHMR (Clothed, Capture) for capture-only takes; procedural models reset to BasicStep") {
    val fromClothed = CaptureSettings(BodyModel.SmplxClothed).withTake(CaptureTake.CrossbodyLead)
    (fromClothed.model, fromClothed.take) shouldBe ((BodyModel.PromptHmrClothedCapture, CaptureTake.CrossbodyLead))
    val fromMannequin = CaptureSettings(BodyModel.Mannequin).withTake(CaptureTake.CrossbodyLead)
    (fromMannequin.model, fromMannequin.take) shouldBe ((BodyModel.PromptHmrClothedCapture, CaptureTake.CrossbodyLead))
    fromClothed.withModel(BodyModel.SmplxClothed).take shouldBe CaptureTake.BasicStep
    fromClothed.withModel(BodyModel.Mannequin).take shouldBe CaptureTake.BasicStep
    fromClothed.withTake(CaptureTake.BasicStep) shouldBe CaptureSettings(BodyModel.PromptHmrClothedCapture)
    fromClothed.videoWall shouldBe true
  }

  test("the take is persisted only when it is not the Basic Step, and only for a model that has it") {
    val s = CaptureSettings(BodyModel.FlowHmrClothedCapture, take = CaptureTake.CrossbodyLead)
    CaptureSettings.encodeParts(s) should contain ("ck=crossbody-lead")
    CaptureSettings.encodeParts(CaptureSettings(BodyModel.FlowHmrClothedCapture)).exists(_.startsWith("ck")) shouldBe false
    CaptureSettings.decodeParts(Map("cm" -> "flowhmr-clothed", "ck" -> "crossbody-lead")) shouldBe s
    CaptureSettings.decodeParts(Map("cm" -> "mannequin", "ck" -> "crossbody-lead")).take shouldBe CaptureTake.BasicStep
    CaptureSettings.decodeParts(Map("cm" -> "flowhmr-clothed", "ck" -> "bogus")).take shouldBe CaptureTake.BasicStep
    val p = PlaybackState.Default.copy(capture = s)
    PlaybackState.decode(PlaybackState.encode(p)) shouldBe Some(p)
  }

  test("Spot Turn and She Goes, He Goes, She Goes parse, encode, decode and are capture-only") {
    CaptureTake.SpotTurn.isCaptureOnly shouldBe true
    CaptureTake.SheGoes.isCaptureOnly shouldBe true
    CaptureTake.BasicStep.isCaptureOnly shouldBe false
    CaptureTake.parse("Spot Turn") shouldBe Some(CaptureTake.SpotTurn)
    CaptureTake.parse("spot-turn") shouldBe Some(CaptureTake.SpotTurn)
    CaptureTake.parse("She Goes, He Goes, She Goes") shouldBe Some(CaptureTake.SheGoes)
    CaptureTake.parse("she-goes") shouldBe Some(CaptureTake.SheGoes)
    for t <- Seq(CaptureTake.SpotTurn, CaptureTake.SheGoes) do
      val s = CaptureSettings(BodyModel.FlowHmrClothedCapture, take = t)
      CaptureSettings.encodeParts(s) should contain ("ck=" + t.id)
      CaptureSettings.decodeParts(Map("cm" -> "flowhmr-clothed", "ck" -> t.id)) shouldBe s
      CaptureSettings.decodeParts(Map("cm" -> "mannequin", "ck" -> t.id)).take shouldBe CaptureTake.BasicStep
  }

  test("Behind-the-Back Hand Change, Spot Turn and Inside Turn parse, encode, decode and are capture-only") {
    CaptureTake.BehindTheBackSpotTurn.isCaptureOnly shouldBe true
    CaptureTake.InsideTurn.isCaptureOnly shouldBe true
    CaptureTake.parse("Behind-the-Back Hand Change, Spot Turn") shouldBe Some(CaptureTake.BehindTheBackSpotTurn)
    CaptureTake.parse("behind-the-back-spot-turn") shouldBe Some(CaptureTake.BehindTheBackSpotTurn)
    CaptureTake.parse("Inside Turn") shouldBe Some(CaptureTake.InsideTurn)
    CaptureTake.parse("inside-turn") shouldBe Some(CaptureTake.InsideTurn)
    for t <- Seq(CaptureTake.BehindTheBackSpotTurn, CaptureTake.InsideTurn) do
      val s = CaptureSettings(BodyModel.FlowHmrClothedCapture, take = t)
      CaptureSettings.encodeParts(s) should contain ("ck=" + t.id)
      CaptureSettings.decodeParts(Map("cm" -> "flowhmr-clothed", "ck" -> t.id)) shouldBe s
      CaptureSettings.decodeParts(Map("cm" -> "mannequin", "ck" -> t.id)).take shouldBe CaptureTake.BasicStep
  }

  test("CaptureTake.VideoFigureNames contains only video-linked figures and excludes non-video DSL figures") {
    CaptureTake.VideoFigureNames shouldBe Vector(
      "BasicStep",
      "Crossbody Lead",
      "Spot Turn",
      "She Goes, He Goes, She Goes",
      "Behind-the-Back Hand Change, Spot Turn",
      "Inside Turn"
    )
    CaptureTake.VideoFigureNames should not contain "Koordination"
    CaptureTake.VideoFigureNames should not contain "Cucaracha"
    CaptureTake.VideoFigureNames should not contain "Guapea"
  }

  test("CaptureTake author categorization prefixes figures with author and lists training authors") {
    CaptureTake.BasicStep.author shouldBe "Library of Dance"
    CaptureTake.BasicStep.displayLabel shouldBe "Library of Dance \u2014 BasicStep"
    CaptureTake.Authors shouldBe Vector("Library of Dance")
    CaptureTake.TrainingAuthors should contain allOf ("Library of Dance", "Yant y Polina (Poly Na)", "jose lunares 2")
    CaptureTake.byAuthor.map(_._1) shouldBe Vector("Library of Dance")
    CaptureTake.forAuthor(Some("Library of Dance")) shouldBe CaptureTake.values.toVector
    CaptureTake.forAuthor(None) shouldBe CaptureTake.values.toVector
    CaptureTake.forAuthor(Some("jose lunares 2")) shouldBe Vector.empty
  }

  test("PromptHMR (Clothed, Capture) is an additional capture model next to FlowHMR") {
    val m = BodyModel.PromptHmrClothedCapture
    (m.id, m.label) shouldBe (("prompthmr-clothed", "PromptHMR (Clothed, Capture)"))
    (m.isCapture, m.isProcedural, m.showsMannequins, m.isSmplxDsl, m.videoWallByDefault) shouldBe ((true, false, false, false, true))
    m.source shouldBe Some(salsa.dsl.CaptureSource.PromptHmrClothed)
    BodyModel.ofSource(salsa.dsl.CaptureSource.PromptHmrClothed) shouldBe m
    BodyModel.parse("PROMPTHMR-CLOTHED") shouldBe Some(m)
    BodyModel.Default shouldBe BodyModel.PromptHmrClothedCapture
    CaptureSettings.withQueryOverride(CaptureSettings.Default, "?cm=prompthmr-clothed").model shouldBe m
    CaptureSettings.withQueryOverride(CaptureSettings.Default, "?body=prompthmr-clothed").model shouldBe m
    val st = PlaybackState.Default.copy(capture = CaptureSettings(m))
    PlaybackState.decode(PlaybackState.encode(st)) shouldBe Some(st)
  }

  test("PromptHMR keeps the chosen Library of Dance take when switching bodies between the capture models") {
    for t <- CaptureTake.values do t.availableOn(BodyModel.PromptHmrClothedCapture) shouldBe true
    val flow = CaptureSettings(BodyModel.FlowHmrClothedCapture).withTake(CaptureTake.SpotTurn)
    val prompt = flow.withModel(BodyModel.PromptHmrClothedCapture)
    (prompt.model, prompt.take) shouldBe ((BodyModel.PromptHmrClothedCapture, CaptureTake.SpotTurn))
    val back = prompt.withModel(BodyModel.FlowHmrClothedCapture)
    (back.model, back.take) shouldBe ((BodyModel.FlowHmrClothedCapture, CaptureTake.SpotTurn))
    // choosing a capture-only figure while PromptHMR is selected stays on PromptHMR
    val other = prompt.withTake(CaptureTake.InsideTurn)
    (other.model, other.take) shouldBe ((BodyModel.PromptHmrClothedCapture, CaptureTake.InsideTurn))
    CaptureTake.modelFor(CaptureTake.InsideTurn, BodyModel.PromptHmrClothedCapture) shouldBe BodyModel.PromptHmrClothedCapture
    // procedural models still drop capture-only takes
    prompt.withModel(BodyModel.SmplxClothed).take shouldBe CaptureTake.BasicStep
    prompt.withModel(BodyModel.Mannequin).take shouldBe CaptureTake.BasicStep
    CaptureSettings.decodeParts(Map("cm" -> "prompthmr-clothed", "ck" -> "she-goes")).take shouldBe CaptureTake.SheGoes
  }
