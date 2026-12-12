package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The transport bar's pure logic: beat buttons, scrubber, Play and Pause. */
class TransportSpec extends AnyFunSuite with Matchers:
  private val basic: Figure =
    figure("basic", Position.Closed)(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
  private val timeline = Timeline.compileOrThrow(basic)
  private val player   = TimelinePlayer(timeline)

  test("each beat button maps to exactly its beat: count n is beat n-1") {
    for n <- 1 to 8 do Transport.beatOfCount(n) shouldBe (n - 1).toDouble
  }

  test("a beat button outside 1..8 is rejected") {
    an[IllegalArgumentException] should be thrownBy Transport.beatOfCount(0)
    an[IllegalArgumentException] should be thrownBy Transport.beatOfCount(9)
  }

  test("each beat button shows the pose of its count exactly: the feet are at the frame's targets and the count matches") {
    for n <- 1 to 8 do
      val beat = Transport().goToCount(n).beat
      val pose = player.poseAt(beat)
      pose.count shouldBe n
      pose.beat shouldBe beat
      for d <- Dancer.values do
        val fp = player.footPoseAt(beat, d)
        val fr = timeline.frame(n - 1).dancer(d)
        fp.left shouldBe Vec3.floor(fr.left)
        fp.right shouldBe Vec3.floor(fr.right)
      Transport.countAt(beat) shouldBe Some(n)
  }

  test("a beat button pause is a fixed pose: the same beat gives the same pose however often it is asked") {
    for n <- 1 to 8 do
      val t = Transport(playing = true).goToCount(n)
      t.playing shouldBe false
      player.poseAt(t.beat) shouldBe player.poseAt(t.advance(99.0).beat)
  }

  test("the scrubber covers slider 0 to 8 in 1/100 steps; slider s shows timeline beat s - 1") {
    Transport.StepsPerBeat shouldBe 100
    Transport.SliderMax shouldBe 800
    Transport.beatOfSlider(0) shouldBe -1.0
    Transport.beatOfSlider(1) shouldBe -0.99
    Transport.beatOfSlider(50) shouldBe -0.5
    Transport.beatOfSlider(100) shouldBe 0.0
    Transport.beatOfSlider(350) shouldBe 2.5
    Transport.beatOfSlider(800) shouldBe 7.0
  }

  test("the scrubber is exact on the counts: slider n is where count n has landed, the beat of button n") {
    for n <- 1 to 8 do Transport.beatOfSlider(n * 100.0) shouldBe Transport.beatOfCount(n)
  }

  test("scrubber round trip: slider value to beat and back is the identity for 0..800") {
    for v <- 0 to Transport.SliderMax do Transport.sliderOfBeat(Transport.beatOfSlider(v.toDouble)) shouldBe v
  }

  test("slider 0 is the closed stance before any movement, slider 0.5 is mid opening half step, slider 1 is count 1 landed") {
    val f    = BasicStep.figure(Position.Closed)
    val lead = PlayStart.player(f, Timing.On1, Position.Closed).toOption.get
    val at0  = lead.poseAt(Transport.beatOfSlider(0))
    Transport.beatOfSlider(0) shouldBe -lead.LeadInBeats
    val closed = StaticPose.of(Position.Closed)
    at0.leader shouldBe closed.leader
    at0.follower shouldBe closed.follower
    val mid = lead.poseAt(Transport.beatOfSlider(50))
    mid.leader should not be at0.leader
    mid.leader should not be lead.poseAt(Transport.beatOfSlider(100)).leader
    val plain = TimelinePlayer(Timeline.compileOrThrow(f, Timing.On1))
    for n <- 1 to 8 do
      val p = lead.poseAt(Transport.beatOfSlider(n * 100.0))
      p.leader shouldBe plain.poseAt((n - 1).toDouble).leader
      p.follower shouldBe plain.poseAt((n - 1).toDouble).follower
      p.count shouldBe n
  }

  test("the scrubber clamps at both ends and ignores NaN") {
    Transport.beatOfSlider(-5) shouldBe -1.0
    Transport.beatOfSlider(-1e9) shouldBe -1.0
    Transport.beatOfSlider(801) shouldBe 7.0
    Transport.beatOfSlider(1e9) shouldBe 7.0
    Transport.beatOfSlider(Double.NaN) shouldBe -1.0
    Transport.beatOfSlider(349.6) shouldBe 2.5
  }

  test("while playing, the scrubber follows the beat; the lead-in runs from slider 0 to 1; after count 8 it stays at 8 until the next count 1") {
    Transport.sliderOfBeat(-1.0) shouldBe 0
    Transport.sliderOfBeat(-0.5) shouldBe 50
    Transport.sliderOfBeat(0.0) shouldBe 100
    Transport.sliderOfBeat(3.5) shouldBe 450
    Transport.sliderOfBeat(7.0) shouldBe 800
    Transport.sliderOfBeat(7.5) shouldBe 800
    Transport.sliderOfBeat(7.999) shouldBe 800
    Transport.sliderOfBeat(8.0) shouldBe 100
    Transport.sliderOfBeat(8.25) shouldBe 125
    Transport.sliderOfBeat(17.0) shouldBe 200
    Transport.sliderOfBeat(-2.0) shouldBe 0
    Transport.sliderOfBeat(Double.NaN) shouldBe 0
  }

  test("the count under a beat: whole and fractional beats, wrapping, none in the lead-in") {
    Transport.countAt(0.0) shouldBe Some(1)
    Transport.countAt(0.99) shouldBe Some(1)
    Transport.countAt(7.5) shouldBe Some(8)
    Transport.countAt(8.0) shouldBe Some(1)
    Transport.countAt(-0.5) shouldBe None
  }

  test("Pause then Play: pause stops at the clock's beat, Play resumes from exactly that beat") {
    val playing = Transport(playing = true, beat = 0.0).advance(3.37)
    playing.beat shouldBe 3.37
    val paused = playing.toggle(3.37)
    paused.playing shouldBe false
    paused.beat shouldBe 3.37
    paused.advance(9.0).beat shouldBe 3.37 // paused: the clock does not move it
    val resumed = paused.toggle(3.37)
    resumed.playing shouldBe true
    resumed.beat shouldBe 3.37
  }

  test("a beat button while playing pauses at that beat; Play then resumes from it") {
    val t = Transport(playing = true, beat = 5.2).goToCount(3)
    t.playing shouldBe false
    t.beat shouldBe 2.0
    t.play shouldBe Transport(playing = true, beat = 2.0)
  }

  test("dragging the scrubber pauses at the dragged beat, repeatedly, and Play resumes from the last one") {
    val drag = List(120.0, 121.0, 122.0, 123.0).foldLeft(Transport(playing = true, beat = 6.0))((t, v) => t.scrubTo(v))
    drag.playing shouldBe false
    drag.beat shouldBe 0.23 +- 1e-9
    drag.play.beat shouldBe 0.23 +- 1e-9
    drag.play.playing shouldBe true
  }

  test("the beat clock position of a paused beat: Play resumes with the clock anchored at that beat") {
    val paused = Transport().scrubTo(237)
    val clock  = BeatClock.start(120, 10.0, paused.beat)
    clock.beatAt(10.0) shouldBe 1.37
    clock.beatAt(10.5) shouldBe 2.37 +- 1e-9 // 120 bpm: one beat per half second
  }

  test("seconds of a beat at a tempo") {
    Transport.secondsOfBeat(8, 120) shouldBe 4.0 +- 1e-9
    Transport.secondsOfBeat(0, 180) shouldBe 0.0
    Transport.secondsOfBeat(3, 180) shouldBe 1.0 +- 1e-9
  }

  test("continuous looping: playing never finishes by itself, however many 8-counts pass") {
    var t = Transport(playing = true)
    for beat <- 0 to 8 * 5000 do
      t = t.advance(beat.toDouble * 0.5)
      t.playing shouldBe true
      t.endAt shouldBe None
      t.finished(player.EndBeats) shouldBe false
    // the pose keeps looping: beat k and beat k+8n are the same pose
    for n <- List(1, 10, 1000); k <- 0 until 8 do
      player.poseAt(k.toDouble + 8 * n).leader shouldBe player.poseAt(k.toDouble).leader
  }

  test("an explicit Stop plays out the 8-count, then the closing step; only then is it finished") {
    val t0   = Transport(playing = true, beat = 3.4)
    val stop = t0.requestStop(player.endBeatAfter)
    val end  = player.endBeatAfter(3.4)
    stop.endAt shouldBe Some(end)
    end should be >= 3.4
    end - 3.4 should be < 8.0
    stop.playing shouldBe true
    stop.advance(end + 0.5).finished(player.EndBeats) shouldBe false
    stop.advance(end + player.EndBeats - 0.01).finished(player.EndBeats) shouldBe false
    stop.advance(end + player.EndBeats).finished(player.EndBeats) shouldBe true
  }

  test("a second Stop request keeps the pending ending") {
    val stop = Transport(playing = true, beat = 1.0).requestStop(player.endBeatAfter)
    stop.advance(5.0).requestStop(player.endBeatAfter) shouldBe stop.advance(5.0)
  }

  test("Pause keeps a pending Stop; a beat button or the scrubber cancels it; Play resumes looping") {
    val stop   = Transport(playing = true, beat = 2.0).requestStop(player.endBeatAfter)
    val paused = stop.pauseAt(2.5)
    paused.endAt shouldBe stop.endAt
    paused.play.playing shouldBe true
    stop.goToCount(4).endAt shouldBe None
    stop.scrubTo(123).endAt shouldBe None
    val resumed = stop.goToCount(4).play
    resumed.playing shouldBe true
    resumed.advance(400.0).playing shouldBe true
    resumed.advance(400.0).finished(player.EndBeats) shouldBe false
  }

  test("beat button pause and Play: the loop continues from the paused beat and does not stop after many loops") {
    var t = Transport(playing = true, beat = 6.0).goToCount(5)
    t.playing shouldBe false
    t = t.play
    for i <- 1 to 100 do t = t.advance(4.0 + i * 8.0)
    t.playing shouldBe true
    t.finished(player.EndBeats) shouldBe false
  }

  test("a Stop pressed while paused or with no pending ending finishes nothing by itself (the app finishes at once)") {
    Transport().finished(player.EndBeats) shouldBe false
    Transport.endingDone(None, 1e9, 1.0) shouldBe false
  }

  test("the scrubber range runs from 0 to 8: slider 0 is the closed stance (beat -1), slider 8 is count 8 (beat 7)") {
    Transport.beatOfSlider(0) shouldBe -1.0
    Transport.beatOfSlider(Transport.SliderMax.toDouble) shouldBe 7.0
    Transport.SliderMax shouldBe 8 * Transport.StepsPerBeat
    Transport.beatOfSlider(-1) shouldBe -1.0
    Transport.beatOfSlider(Transport.SliderMax + 1.0) shouldBe 7.0
  }

  test("the scrubber starts at 0 at the closed stance, and its readout shows 0.00 there") {
    Transport.sliderOfBeat(-1.0) shouldBe 0
    Transport.readout(Transport.positionOfSlider(0)) shouldBe "0.00"
    Transport.readout(0.0) shouldBe "0.00"
  }

  test("the readout runs 0 to 8, not 1 to 9") {
    Transport.readout(Transport.positionOfSlider(Transport.SliderMax.toDouble)) shouldBe "8.00"
    Transport.readout(8.0) shouldBe "8.00"
    Transport.readout(1.0) shouldBe "1.00"
    Transport.readout(3.42) shouldBe "3.42"
    Transport.readout(0.05) shouldBe "0.05"
    Transport.readout(7.5) shouldBe "7.50"
    Transport.readout(-1.0) shouldBe "0.00"
    Transport.readout(9.0) shouldBe "8.00"
  }

  test("button n pauses exactly on the beat where count n has landed (beat n-1), and stays there over any number of paused ticks") {
    for n <- 1 to 8 do
      val target = (n - 1).toDouble
      var t = Transport(playing = true, beat = 5.37).goToCount(n)
      t.beat shouldBe target
      t.playing shouldBe false
      for tick <- 1 to 500 do t = t.advance(5.37 + tick * 0.05) // animation ticks while paused: no drift
      t.beat shouldBe target
      t.playing shouldBe false
      Transport.sliderOfBeat(t.beat) shouldBe n * Transport.StepsPerBeat
      Transport.beatOfSlider(Transport.sliderOfBeat(t.beat).toDouble) shouldBe target
      Transport.readout(Transport.sliderOfBeat(t.beat).toDouble / Transport.StepsPerBeat) shouldBe s"${n}.00"
      Transport.countAt(t.beat) shouldBe Some(n)
      player.poseAt(t.beat).count shouldBe n
  }

  test("button n from a paused state lands on the same exact beat") {
    for n <- 1 to 8 do
      val t = Transport(playing = false, beat = 6.123).goToCount(n)
      t.beat shouldBe (n - 1).toDouble
      t.advance(20.0).beat shouldBe (n - 1).toDouble
  }

  test("the tempo presets are exactly 100, 140 and 180 BPM; the default tempo 180 is one of them") {
    Transport.BpmPresets shouldBe Vector(100.0, 140.0, 180.0)
    Tempo.Default shouldBe 180.0
    Transport.presetFor(Tempo.Default) shouldBe 180.0
    Transport.presetFor(120.0) shouldBe 100.0
    Transport.presetFor(165.0) shouldBe 180.0
  }

  test("selecting each tempo preset sets the tempo and scales the beat advance per second") {
    for p <- Transport.BpmPresets do
      val clock = BeatClock.start(p, 0.0, 0.0)
      clock.beatAt(60.0) shouldBe p +- 1e-9 // p beats per minute
      (clock.beatAt(1.0) - clock.beatAt(0.0)) shouldBe p / 60.0 +- 1e-9
  }

  test("changing the tempo while playing keeps the current beat position, no jump") {
    for from <- Transport.BpmPresets; to <- Transport.BpmPresets do
      val clock   = BeatClock.start(from, 0.0, 2.37)
      val at      = 1.3
      val before  = clock.beatAt(at)
      val changed = clock.withBpm(to, at)
      changed.beatAt(at) shouldBe before +- 1e-9
      changed.bpm shouldBe to
      changed.beatAt(at + 0.5) shouldBe before + 0.5 * to / 60.0 +- 1e-9
  }

  test("tempo slider and presets: the slider shows the tempo, and covers the presets 100 to 180") {
    Tempo.Min should be <= 100.0
    Tempo.Max should be >= 180.0
    for b <- List(80.0, 100.0, 123.0, 140.0, 180.0, 220.0) do Transport.sliderBpm(b) shouldBe b
    Transport.sliderBpm(10.0) shouldBe Tempo.Min
    Transport.sliderBpm(999.0) shouldBe Tempo.Max
  }

  test("selecting a preset moves the slider to it; a preset is highlighted only when the tempo matches exactly") {
    for p <- Transport.BpmPresets do
      Transport.sliderBpm(p) shouldBe p
      for q <- Transport.BpmPresets do Transport.presetHighlighted(q, p) shouldBe (q == p)
    for b <- List(99.0, 101.0, 120.0, 139.5, 141.0, 179.0, 181.0) do
      for q <- Transport.BpmPresets do Transport.presetHighlighted(q, b) shouldBe false
  }
