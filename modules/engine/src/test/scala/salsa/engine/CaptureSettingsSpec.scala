package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The main viewer's capture mode in the engine: BodyModel, CaptureSettings, the Transport and PlaybackState fields. */
class CaptureSettingsSpec extends AnyFunSuite with Matchers:
  private val clip = MotionClip("gvhmr", "mocap/gvhmr.glb", durationSeconds = 339 / (30000.0 / 1001), fps = 30000.0 / 1001,
    source = CaptureSource.Gvhmr)
  private val base = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.161, secondsPerCount = 0.3111)

  test("the default settings are the procedural mannequins with all counts looped") {
    val d = CaptureSettings.Default
    d.model shouldBe BodyModel.Mannequin
    d.active shouldBe false
    d.allCounts shouldBe true
    (d.once, d.mirrored, d.phase, d.bar) shouldBe ((false, false, 0.0, 1))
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

  test("values are normalized: counts 1..8 with from <= to, bar >= 1, phase wrapped into [0, 8)") {
    CaptureSettings().withRange(0, 12) shouldBe CaptureSettings(from = 1, to = 8)
    CaptureSettings().withRange(6, 3) shouldBe CaptureSettings(from = 6, to = 6)
    CaptureSettings().onBar(0).bar shouldBe 1
    CaptureSettings().withPhase(9.5).phase shouldBe 1.5
    CaptureSettings().withPhase(-0.5).phase shouldBe 7.5
    CaptureSettings().withPhase(Double.NaN).phase shouldBe 0.0
  }

  test("range presets and their labels") {
    CaptureSettings.rangeLabel(CaptureSettings()) shouldBe "1-8"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(5, 8)) shouldBe "5-8"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(1, 4)) shouldBe "1-4"
    CaptureSettings.rangeLabel(CaptureSettings().withRange(2, 6)) shouldBe "custom"
  }

  test("applyTo maps onCounts(5, 8), onBar(2), once, mirrored and phase onto the captured figure") {
    val s = CaptureSettings(BodyModel.Gvhmr).withRange(5, 8).onBar(2).withOnce(true).withMirrored(true).withPhase(0.5)
    val c = s.applyTo(base)
    c shouldBe base.onBar(2).onCounts(5, 8).once.mirrored.phaseShifted(0.5)
    c.countAt(0.0) shouldBe 5
    c.countAt(3.0) shouldBe 8
    c.isFinishedAt(3.5) shouldBe true
    c.clipTimeAt(0.0) shouldBe (1.161 + (8 + 4.5) * 0.3111) +- 1e-9
  }

  test("applyTo ignores the base's own controls, keeps its calibration and clamps the bar to the clip") {
    val dirty = base.onCounts(2, 3).once.mirrored.phaseShifted(1.0)
    CaptureSettings(BodyModel.Gvhmr).applyTo(dirty) shouldBe base
    CaptureSettings(BodyModel.Gvhmr).onBar(9).applyTo(base) shouldBe base.onBar(base.binding.barsInClip)
    CaptureSettings(BodyModel.Gvhmr).applyTo(base).binding.sourceBpm shouldBe 192.86 +- 0.01
  }

  test("barAt counts the bars of the uncontrolled capture") {
    CaptureSettings.barAt(base, 0.5) shouldBe 1
    CaptureSettings.barAt(base, 1.161 + 8 * 0.3111 + 0.01) shouldBe 2
    CaptureSettings.barAt(base, CaptureSettings(BodyModel.Gvhmr).onBar(3).applyTo(base).clipTimeAt(0.0)) shouldBe 3
  }

  test("encodeParts writes only non-default keys and decodeParts restores them") {
    CaptureSettings.encodeParts(CaptureSettings.Default) shouldBe Nil
    val s = CaptureSettings(BodyModel.Smplh, 5, 8, 2, once = true, mirrored = true, phase = 0.5)
    val kv = CaptureSettings.encodeParts(s).map(_.split("=", 2)).map(a => a(0) -> a(1)).toMap
    CaptureSettings.decodeParts(kv) shouldBe s
    CaptureSettings.decodeParts(Map("cm" -> "bogus", "cf" -> "x", "ct" -> "99", "cp" -> "NaN")) shouldBe CaptureSettings.Default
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
      capture = CaptureSettings(BodyModel.Gvhmr, 5, 8, 2, once = true, mirrored = false, phase = 0.25))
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
    CaptureTake.values.map(_.id).toList shouldBe List("basic", "crossbody-lead")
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
