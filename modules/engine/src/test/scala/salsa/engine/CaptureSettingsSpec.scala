package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The main viewer's capture mode in the engine: BodyModel, CaptureSettings, the Transport and PlaybackState fields. */
class CaptureSettingsSpec extends AnyFunSuite with Matchers:
  private val clip = MotionClip("gvhmr", "mocap/gvhmr.glb", durationSeconds = 339 / (30000.0 / 1001), fps = 30000.0 / 1001,
    source = CaptureSource.Gvhmr)
  private val base = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.161, secondsPerCount = 0.3111)

  test("the default settings are the procedural mannequins with full clip looped") {
    val d = CaptureSettings.Default
    d.model shouldBe BodyModel.Mannequin
    d.active shouldBe false
    d.isFullClip(4) shouldBe true
    (d.once, d.mirrored, d.phase, d.fromChoice, d.toChoice) shouldBe ((false, false, 0.0, None, None))
    d.effectiveRange(4) shouldBe ((1, 32))
    d.effectiveRange(2) shouldBe ((1, 16))
    d.effectiveBar(4) shouldBe 1
  }

  test("every capture source has exactly one body model and the ids round trip") {
    BodyModel.values.map(_.id).toList shouldBe List("mannequin", "smplx-dsl", "smplx-clothed", "gvhmr", "standin", "smplx", "smplx-clothed-capture", "smplh")
    CaptureSource.values.foreach(s => BodyModel.ofSource(s).source shouldBe Some(s))
    BodyModel.values.foreach(m => BodyModel.parse(m.id.toUpperCase) shouldBe Some(m))
    BodyModel.parse("mhr") shouldBe None
    BodyModel.values.filter(_.isCapture).map(_.source.get).toSet shouldBe CaptureSource.values.toSet
  }

  test("SMPL-X Neutral (DSL) is a procedural body: DSL transport, no capture, no mannequins; labels tell DSL from capture") {
    BodyModel.SmplxDsl.isCapture shouldBe false
    BodyModel.SmplxDsl.isProcedural shouldBe true
    BodyModel.SmplxDsl.showsMannequins shouldBe false
    BodyModel.Mannequin.showsMannequins shouldBe true
    BodyModel.values.filter(_.isCapture).forall(!_.showsMannequins) shouldBe true
    BodyModel.SmplxDsl.label shouldBe "SMPL-X Neutral (DSL)"
    BodyModel.Smplx.label shouldBe "SMPL-X Neutral (Capture)"
    CaptureSettings(BodyModel.SmplxDsl).active shouldBe false
    CaptureSettings.bpmAfterModelChange(180, BodyModel.Mannequin, BodyModel.SmplxDsl) shouldBe 180.0
    CaptureSettings.bpmAfterModelChange(180, BodyModel.SmplxDsl, BodyModel.Smplx) shouldBe 138.0
    val s = PlaybackState.Default.copy(capture = CaptureSettings(BodyModel.SmplxDsl))
    PlaybackState.decode(PlaybackState.encode(s)) shouldBe Some(s)
    Transport(beat = -1.0).withCapture(CaptureSettings(BodyModel.SmplxDsl)).beat shouldBe -1.0 // the DSL lead-in stays
  }

  test("SMPL-X Neutral (Clothed) drives the DSL figures like SMPL-X Neutral (DSL), without mannequins or capture clock") {
    val m = BodyModel.SmplxClothed
    m.id shouldBe "smplx-clothed"
    m.label shouldBe "SMPL-X Neutral (Clothed)"
    (m.isCapture, m.isProcedural, m.showsMannequins, m.isSmplxDsl) shouldBe ((false, true, false, true))
    BodyModel.SmplxDsl.isSmplxDsl shouldBe true
    BodyModel.values.filterNot(b => b == BodyModel.SmplxDsl || b == m).forall(!_.isSmplxDsl) shouldBe true
    BodyModel.parse("SMPLX-CLOTHED") shouldBe Some(m)
    CaptureSettings(m).showsVideoWall shouldBe true // clothed dancers start with the video wall behind them
    CaptureSettings(BodyModel.SmplxDsl).showsVideoWall shouldBe false
    CaptureSettings(BodyModel.SmplxDsl).withVideoWall(true).showsVideoWall shouldBe true
    CaptureSettings(BodyModel.Smplx).showsVideoWall shouldBe true
    CaptureSettings(BodyModel.Smplx).withVideoWall(false).showsVideoWall shouldBe false
    val s = PlaybackState.Default.copy(capture = CaptureSettings(m))
    PlaybackState.decode(PlaybackState.encode(s)) shouldBe Some(s)
  }

  test("entering a capture model from the mannequins starts at 138 bpm; other switches keep the tempo") {
    CaptureSettings.bpmAfterModelChange(180, BodyModel.Mannequin, BodyModel.Gvhmr) shouldBe 138.0
    CaptureSettings.bpmAfterModelChange(160, BodyModel.Gvhmr, BodyModel.Smplx) shouldBe 160.0
    CaptureSettings.bpmAfterModelChange(160, BodyModel.Smplh, BodyModel.Mannequin) shouldBe 160.0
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
    // default selection: full clip (1..totalCounts)
    CaptureSettings.rangeLabel(CaptureSettings(), 4) shouldBe "1-32"
    CaptureSettings.rangeLabel(CaptureSettings(), 3) shouldBe "1-24"
    CaptureSettings.rangeLabel(CaptureSettings(), 2) shouldBe "1-16"
    CaptureSettings.rangeLabel(CaptureSettings(), 1) shouldBe "1-8"
    CaptureSettings().effectiveRange(4) shouldBe ((1, 32))
    CaptureSettings().effectiveRange(2) shouldBe ((1, 16))
    CaptureSettings().isFullClip(4) shouldBe true
    // explicit 8-count blocks set absolute clip counts
    CaptureSettings().withEightCountRange(1).effectiveRange(4) shouldBe ((1, 8))
    CaptureSettings().withEightCountRange(2).effectiveRange(4) shouldBe ((9, 16))
    CaptureSettings().withEightCountRange(3).effectiveRange(4) shouldBe ((17, 24))
    CaptureSettings().withEightCountRange(4).effectiveRange(4) shouldBe ((25, 32))
    CaptureSettings.rangeLabel(CaptureSettings().withEightCountRange(1), 4) shouldBe "1-8"
    CaptureSettings.rangeLabel(CaptureSettings().withEightCountRange(2), 4) shouldBe "9-16"
    CaptureSettings.rangeLabel(CaptureSettings().withEightCountRange(3), 4) shouldBe "17-24"
    CaptureSettings.rangeLabel(CaptureSettings().withEightCountRange(4), 4) shouldBe "25-32"
    // typing a range matching a preset resolves to that preset label
    CaptureSettings.rangeLabel(CaptureSettings().withRange(1, 32), 4) shouldBe "1-32"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(9, 16), 4) shouldBe "9-16"
    // custom multi-bar and single-bar sub-ranges
    CaptureSettings.rangeLabel(CaptureSettings().withRange(1, 24), 4) shouldBe "custom"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(5, 20), 4) shouldBe "custom"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(9, 24), 4) shouldBe "custom"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(5, 8), 4) shouldBe "custom"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(1, 4), 4) shouldBe "custom"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(2, 6), 4) shouldBe "custom"
    // selecting an 8-count block from a custom range sets that block's absolute clip counts
    val b2 = CaptureSettings(BodyModel.Gvhmr).withRange(1, 24).withEightCountRange(2)
    b2.effectiveRange(4) shouldBe ((9, 16))
    b2.effectiveBar(4) shouldBe 2
    b2.applyTo(base).clipTimeAt(0.0) shouldBe base.onBar(2).clipTimeAt(0.0) +- 1e-9
  }

  test("applyTo plays full clip by default and supports arbitrary multi-bar and single-bar from-to ranges") {
    val full = CaptureSettings(BodyModel.Gvhmr).applyTo(base)
    full.playedCounts shouldBe salsa.dsl.CountRange(1, 32)
    full.countAt(0.0) shouldBe 1
    full.countAt(7.0) shouldBe 8
    full.countAt(8.0) shouldBe 1
    full.countAt(24.0) shouldBe 1
    full.countAt(31.0) shouldBe 8
    CaptureSettings.barAt(base, full.clipTimeAt(0.0)) shouldBe 1
    CaptureSettings.barAt(base, full.clipTimeAt(8.0)) shouldBe 2
    CaptureSettings.barAt(base, full.clipTimeAt(16.0)) shouldBe 3
    CaptureSettings.barAt(base, full.clipTimeAt(24.0)) shouldBe 4

    // custom multi-bar range 1-24
    val r124 = CaptureSettings(BodyModel.Gvhmr).withRange(1, 24).applyTo(base)
    r124.playedCounts shouldBe salsa.dsl.CountRange(1, 24)
    r124.clipTimeAt(0.0) shouldBe base.binding.firstCountAt +- 1e-9
    r124.clipTimeAt(23.0) shouldBe (base.binding.firstCountAt + 23 * base.binding.secondsPerCount) +- 1e-9
    r124.clipTimeAt(24.0) shouldBe base.binding.firstCountAt +- 1e-9
    CaptureSettings.barAt(base, r124.clipTimeAt(23.0)) shouldBe 3

    // custom multi-bar range 5-20
    val r520 = CaptureSettings(BodyModel.Gvhmr).withRange(5, 20).applyTo(base)
    r520.playedCounts shouldBe salsa.dsl.CountRange(5, 20)
    r520.countAt(0.0) shouldBe 5
    r520.countAt(4.0) shouldBe 1
    r520.countAt(15.0) shouldBe 4
    r520.countAt(16.0) shouldBe 5
    val pb = CapturePlayback.start(r520, time = 0.0, bpm = Some(138.0))
    val ticks = CaptureBeatSchedule.ticksBetween(pb, 0.0, 16.0)
    CaptureBeatSchedule.lockErrors(pb, ticks) shouldBe 0

    // single-bar sub-range shifted onto bar 2 with once, mirrored, phase
    val s = CaptureSettings(BodyModel.Gvhmr).withRange(5, 8).onBar(2).withOnce(true).withMirrored(true).withPhase(0.5)
    val c = s.applyTo(base)
    c.playedCounts shouldBe salsa.dsl.CountRange(13, 16)
    c.countAt(0.0) shouldBe 5
    c.countAt(3.0) shouldBe 8
    c.isFinishedAt(3.5) shouldBe true
    c.clipTimeAt(0.0) shouldBe (1.161 + (8 + 4.5) * 0.3111) +- 1e-9
  }

  test("applyTo defaults to full clip, ignores the base's own controls, keeps calibration and clamps bar") {
    val dirty = base.onCounts(2, 3).once.mirrored.phaseShifted(1.0)
    CaptureSettings(BodyModel.Gvhmr).applyTo(dirty) shouldBe base.onCounts(1, 32)
    CaptureSettings(BodyModel.Gvhmr).onBar(1).applyTo(dirty) shouldBe base.onCounts(1, 8)
    CaptureSettings(BodyModel.Gvhmr).onBar(9).applyTo(base) shouldBe base.onCounts(25, 32)
    CaptureSettings(BodyModel.Gvhmr).applyTo(base).binding.sourceBpm shouldBe 192.86 +- 0.01
    // Crossbody Lead (4-bar clip) also defaults to full clip 1-32
    val cbClip = MotionClip("cb", "mocap/cb.glb", durationSeconds = 11.4, fps = 29.97, source = CaptureSource.SmplxClothed)
    val cbBase = BasicStep.figure(Position.Closed).capturedFrom(cbClip, firstCountAt = 1.0, secondsPerCount = 0.31)
    CaptureSettings(BodyModel.SmplxClothedCapture, take = CaptureTake.CrossbodyLead).applyTo(cbBase).playedCounts shouldBe salsa.dsl.CountRange(1, 32)
  }

  test("barAt counts the bars of the uncontrolled capture") {
    CaptureSettings.barAt(base, 0.5) shouldBe 1
    CaptureSettings.barAt(base, 1.161 + 8 * 0.3111 + 0.01) shouldBe 2
    CaptureSettings.barAt(base, CaptureSettings(BodyModel.Gvhmr).onBar(3).applyTo(base).clipTimeAt(0.0)) shouldBe 3
  }

  test("encodeParts writes only non-default keys and decodeParts restores them") {
    CaptureSettings.encodeParts(CaptureSettings.Default) shouldBe Nil
    val s = CaptureSettings(BodyModel.Smplh).withRange(1, 24).withOnce(true).withMirrored(true).withPhase(0.5)
    val kv = CaptureSettings.encodeParts(s).map(_.split("=", 2)).map(a => a(0) -> a(1)).toMap
    CaptureSettings.decodeParts(kv) shouldBe s
    // multi-bar custom range round-trip
    val s2 = CaptureSettings(BodyModel.SmplxClothedCapture).withRange(5, 20)
    val kv2 = CaptureSettings.encodeParts(s2).map(_.split("=", 2)).map(a => a(0) -> a(1)).toMap
    CaptureSettings.decodeParts(kv2) shouldBe s2
    // legacy cb key still decodes cleanly
    CaptureSettings.decodeParts(Map("cm" -> "gvhmr", "cf" -> "5", "ct" -> "8", "cb" -> "2")) shouldBe CaptureSettings(BodyModel.Gvhmr).withRange(13, 16)
    CaptureSettings.decodeParts(Map("cm" -> "gvhmr", "cb" -> "3")) shouldBe CaptureSettings(BodyModel.Gvhmr).withEightCountRange(3)
    CaptureSettings.decodeParts(Map("cm" -> "bogus", "cf" -> "x", "ct" -> "y", "cp" -> "NaN")) shouldBe CaptureSettings.Default
  }

class TransportCaptureSpec extends AnyFunSuite with Matchers:
  private val clip = MotionClip("gvhmr", "mocap/gvhmr.glb", durationSeconds = 11.3, fps = 29.97, source = CaptureSource.Gvhmr)
  private val base = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.161, secondsPerCount = 0.3111)

  test("a Transport without capture settings behaves as before (mannequins)") {
    Transport() shouldBe Transport(false, 0.0, None, CaptureSettings.Default)
    Transport().capture.active shouldBe false
    Transport(playing = true, beat = 5.2).goToCount(3) shouldBe Transport(playing = false, beat = 2.0)
  }

  test("beat buttons, the scrubber and arrow keys keep the capture settings") {
    val s = CaptureSettings(BodyModel.Gvhmr).withRange(5, 8)
    val t = Transport(capture = s)
    t.goToCount(4).capture shouldBe s
    t.scrubTo(300).capture shouldBe s
    t.stepFrom(1.0, Transport.BeatStep.NextBeat).capture shouldBe s
    t.play.capture shouldBe s
    t.pauseAt(2.5).capture shouldBe s
  }

  test("entering capture from the mannequins starts at position 0 and cancels a pending closing step") {
    val t = Transport(beat = -1.0, endAt = Some(8.0)).withCapture(CaptureSettings(BodyModel.Smplx))
    t.beat shouldBe 0.0
    t.endAt shouldBe None
    t.capture.model shouldBe BodyModel.Smplx
    Transport(beat = 3.25).withCapture(CaptureSettings(BodyModel.Gvhmr)).beat shouldBe 3.25
    val back = t.copy(beat = 2.0).withCapture(CaptureSettings.Default)
    back.beat shouldBe 2.0
    back.capture.active shouldBe false
  }

  test("the captured count and the end of a range played once follow the transport beat") {
    val s = CaptureSettings(BodyModel.Gvhmr).withRange(5, 8).withOnce(true)
    val c = s.applyTo(base)
    val t = Transport(beat = 2.0, capture = s)
    t.captureCountAt(c) shouldBe 7
    t.captureFinished(c) shouldBe false
    t.copy(beat = 4.0).captureFinished(c) shouldBe true
    Transport(beat = 4.0).captureFinished(c) shouldBe false // mannequins: no capture ending
  }

class PlaybackStateCaptureSpec extends AnyFunSuite with Matchers:
  test("a state without capture encodes exactly as before") {
    PlaybackState.encode(PlaybackState.Default) should not include ("cm=")
    PlaybackState.decode(PlaybackState.encode(PlaybackState.Default)).map(_.capture) shouldBe Some(CaptureSettings.Default)
  }

  test("capture settings survive a reload") {
    val s = PlaybackState.Default.copy(bpm = 138.0,
      capture = CaptureSettings(BodyModel.Gvhmr).withRange(5, 20).withOnce(true).withPhase(0.25))
    PlaybackState.decode(PlaybackState.encode(s)) shouldBe Some(s)
  }

  test("an old stored state (no capture keys) decodes to the mannequins") {
    PlaybackState.decode("v1;bpm=170.0;beat=2.0;timing=On1;figure=Basic;cam=").map(_.capture) shouldBe Some(CaptureSettings.Default)
  }

  test("SMPL-X Neutral (Clothed, Capture) plays the GVHMR takes on the clothed bodies") {
    val m = BodyModel.SmplxClothedCapture
    (m.id, m.label) shouldBe (("smplx-clothed-capture", "SMPL-X Neutral (Clothed, Capture)"))
    (m.isCapture, m.isSmplxDsl, m.videoWallByDefault) shouldBe ((true, false, true))
    m.source shouldBe Some(salsa.dsl.CaptureSource.SmplxClothed)
    BodyModel.ofSource(salsa.dsl.CaptureSource.SmplxClothed) shouldBe m
  }

  test("takes: the Crossbody Lead exists on SMPL-X Neutral (Capture) and (Clothed, Capture) only") {
    CaptureTake.values.map(_.id).toList shouldBe List("basic", "crossbody-lead", "spot-turn", "she-goes", "behind-the-back-spot-turn", "inside-turn")
    CaptureTake.parse("Crossbody Lead") shouldBe Some(CaptureTake.CrossbodyLead)
    for m <- BodyModel.values do
      CaptureTake.BasicStep.availableOn(m) shouldBe true
      CaptureTake.CrossbodyLead.availableOn(m) shouldBe (m == BodyModel.Smplx || m == BodyModel.SmplxClothedCapture)
    CaptureTake.modelFor(CaptureTake.CrossbodyLead, BodyModel.Smplx) shouldBe BodyModel.Smplx
    for m <- BodyModel.values.filterNot(_ == BodyModel.Smplx) do
      CaptureTake.modelFor(CaptureTake.CrossbodyLead, m) shouldBe BodyModel.SmplxClothedCapture
  }

  test("withTake switches to a model that has the take; another model keeps it only when it has it too") {
    val fromClothed = CaptureSettings(BodyModel.SmplxClothed).withTake(CaptureTake.CrossbodyLead)
    (fromClothed.model, fromClothed.take) shouldBe ((BodyModel.SmplxClothedCapture, CaptureTake.CrossbodyLead))
    val onSmplx = CaptureSettings(BodyModel.Smplx).withTake(CaptureTake.CrossbodyLead)
    (onSmplx.model, onSmplx.take) shouldBe ((BodyModel.Smplx, CaptureTake.CrossbodyLead))
    onSmplx.withModel(BodyModel.SmplxClothedCapture).take shouldBe CaptureTake.CrossbodyLead
    onSmplx.withModel(BodyModel.Gvhmr).take shouldBe CaptureTake.BasicStep
    onSmplx.withModel(BodyModel.SmplxClothed).take shouldBe CaptureTake.BasicStep
    onSmplx.withTake(CaptureTake.BasicStep) shouldBe CaptureSettings(BodyModel.Smplx)
    fromClothed.videoWall shouldBe true
  }

  test("the take is persisted only when it is not the Basic Step, and only for a model that has it") {
    val s = CaptureSettings(BodyModel.SmplxClothedCapture, take = CaptureTake.CrossbodyLead)
    CaptureSettings.encodeParts(s) should contain ("ck=crossbody-lead")
    CaptureSettings.encodeParts(CaptureSettings(BodyModel.Smplx)).exists(_.startsWith("ck")) shouldBe false
    CaptureSettings.decodeParts(Map("cm" -> "smplx-clothed-capture", "ck" -> "crossbody-lead")) shouldBe s
    CaptureSettings.decodeParts(Map("cm" -> "gvhmr", "ck" -> "crossbody-lead")).take shouldBe CaptureTake.BasicStep
    CaptureSettings.decodeParts(Map("cm" -> "smplx", "ck" -> "bogus")).take shouldBe CaptureTake.BasicStep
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
      val s = CaptureSettings(BodyModel.SmplxClothedCapture, take = t)
      CaptureSettings.encodeParts(s) should contain ("ck=" + t.id)
      CaptureSettings.decodeParts(Map("cm" -> "smplx-clothed-capture", "ck" -> t.id)) shouldBe s
      CaptureSettings.decodeParts(Map("cm" -> "gvhmr", "ck" -> t.id)).take shouldBe CaptureTake.BasicStep
  }

  test("Behind-the-Back Hand Change, Spot Turn and Inside Turn parse, encode, decode and are capture-only") {
    CaptureTake.BehindTheBackSpotTurn.isCaptureOnly shouldBe true
    CaptureTake.InsideTurn.isCaptureOnly shouldBe true
    CaptureTake.parse("Behind-the-Back Hand Change, Spot Turn") shouldBe Some(CaptureTake.BehindTheBackSpotTurn)
    CaptureTake.parse("behind-the-back-spot-turn") shouldBe Some(CaptureTake.BehindTheBackSpotTurn)
    CaptureTake.parse("Inside Turn") shouldBe Some(CaptureTake.InsideTurn)
    CaptureTake.parse("inside-turn") shouldBe Some(CaptureTake.InsideTurn)
    for t <- Seq(CaptureTake.BehindTheBackSpotTurn, CaptureTake.InsideTurn) do
      val s = CaptureSettings(BodyModel.SmplxClothedCapture, take = t)
      CaptureSettings.encodeParts(s) should contain ("ck=" + t.id)
      CaptureSettings.decodeParts(Map("cm" -> "smplx-clothed-capture", "ck" -> t.id)) shouldBe s
      CaptureSettings.decodeParts(Map("cm" -> "gvhmr", "ck" -> t.id)).take shouldBe CaptureTake.BasicStep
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
