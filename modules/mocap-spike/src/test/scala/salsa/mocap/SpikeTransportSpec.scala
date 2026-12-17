package salsa.mocap

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.engine.{CaptureAudioCursor, CaptureBeatSchedule, Tempo}
import salsa.figures.CapturedFigures

class SpikeTransportSpec extends AnyFunSuite with Matchers:
  private val real = CapturedFigures.basicStepGvhmrCapture
  private def viewer(q: String) = SpikeSettings.fromQuery(q, CapturedFigures.viewerOrder, Some(CapturedFigures.viewerDefaultBpm))

  test("the viewer starts at the 138 bpm baseline; bpm= still overrides it; the video tempo is the measured one") {
    viewer("").bpm shouldBe 138.0
    viewer("?bpm=160").bpm shouldBe 160.0
    viewer("").captured.binding.sourceBpm shouldBe 192.86 +- 0.01
    SpikeSettings.fromQuery("?clip=gvhmr").bpm shouldBe real.binding.sourceBpm
  }

  test("pause freezes the position, play continues from it, and the tempo change keeps it continuous") {
    val t0 = SpikeTransport.start(real, 120.0, time = 0.0)
    t0.countAt(1.0) shouldBe 3
    val paused = t0.pause(1.25)
    paused.playing shouldBe false
    paused.positionAt(99.0) shouldBe 2.5
    paused.activePlayback shouldBe None
    val resumed = paused.play(10.0)
    resumed.positionAt(10.0) shouldBe 2.5
    resumed.positionAt(10.5) shouldBe 3.5
    val faster = resumed.withBpm(180.0, 10.5)
    faster.positionAt(10.5) shouldBe 3.5 +- 1e-9
    faster.positionAt(11.5) shouldBe 6.5 +- 1e-9
    faster.withBpm(999.0, 11.5).bpm shouldBe Tempo.Max
  }

  test("the animated clip time, count, frame and pass all come from the one playback") {
    val t = SpikeTransport.start(real.onCounts(5, 8), 138.0, time = 0.0)
    val spb = 60.0 / 138.0
    t.countAt(0.0) shouldBe 5
    t.countAt(3 * spb + 1e-6) shouldBe 8
    t.countAt(4 * spb + 1e-6) shouldBe 5
    t.passAt(4 * spb + 1e-6) shouldBe 2
    t.clipTimeAt(spb) shouldBe real.binding.clipTimeOfCount(6) +- 1e-9
    t.frameAt(spb) shouldBe real.clip.frameAt(real.binding.clipTimeOfCount(6))
  }

  test("once ends on the last pose; play after the end starts the range again") {
    val t = SpikeTransport.start(real.onCounts(1, 4).once, 120.0, time = 0.0)
    t.finishedAt(2.0) shouldBe true
    t.clipTimeAt(50.0) shouldBe real.binding.clipTimeOfCount(5) +- 1e-9
    val again = t.pause(50.0).play(60.0)
    again.countAt(60.0) shouldBe 1
    again.finishedAt(60.0) shouldBe false
  }

  test("a control change restarts at the first played count and keeps tempo and pause state") {
    val t = SpikeTransport.start(real, 150.0, time = 0.0).pause(2.0)
    val n = t.withCaptured(real.onBar(2).onCounts(5, 8), 3.0)
    n.playing shouldBe false
    n.bpm shouldBe 150.0
    n.countAt(3.0) shouldBe 5
    n.clipTimeAt(3.0) shouldBe real.binding.clipTimeOfCount(5) + 8 * real.binding.secondsPerCount +- 1e-9
  }

  test("seek pauses at a position, and the audio ticks of the transport's playback match its counts") {
    val t = SpikeTransport.start(real.onCounts(5, 8), 110.0, time = 0.0).seek(2.0, 5.0)
    t.countAt(100.0) shouldBe 7
    val playing = t.play(5.0)
    val (_, ticks) = CaptureAudioCursor().pump(playing.activePlayback, 5.0, lookAhead = 4 * 60.0 / 110.0)
    ticks.filter(_.onCount).map(_.figureCount) shouldBe Vector(7, 8, 5, 6)
    ticks.foreach(tk => playing.countAt(tk.time + 1e-6) shouldBe tk.figureCount)
    CaptureBeatSchedule.voice(ticks).map(_.count) shouldBe Vector(7, 8, 5, 6)
  }

  test("the bar of the clip is counted from the reference's count 1") {
    val s = viewer("?bar=3")
    s.barsInClip shouldBe 4
    s.barAt(s.captured.clipTimeAt(0.0)) shouldBe 3
    s.barAt(real.binding.clipTimeOfCount(1)) shouldBe 1
    s.barAt(0.0) shouldBe 1
    s.reference shouldBe real
  }

  test("updatedQuery sets and removes keys and keeps the others in order") {
    SpikeSettings.updatedQuery("?clip=gvhmr&bpm=138&mirror", "bpm" -> Some("160")) shouldBe "clip=gvhmr&bpm=160&mirror="
    SpikeSettings.updatedQuery("clip=gvhmr&count=5", "count" -> None, "from" -> Some("5"), "to" -> Some("8")) shouldBe
      "clip=gvhmr&from=5&to=8"
    SpikeSettings.updatedQuery("", "figure" -> Some("Basic Step")) shouldBe "figure=Basic%20Step"
    viewer(SpikeSettings.updatedQuery("?clip=gvhmr", "once" -> Some("1"), "phase" -> Some("0.5"))).captured shouldBe
      real.once.phaseShifted(0.5)
  }

  test("silent=1 is read for the audio output") {
    viewer("?silent=1").silent shouldBe true
    viewer("").silent shouldBe false
  }
