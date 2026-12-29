package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import salsa.dsl.{CaptureSource, Figure, MotionClip, Pause, Position, Holds, Segment}


/** Calibrated Takt of the YouTube / PromptHMR clips: Count 1 on the music beat of the leader's left-foot break, the
  * music tempo, whole-bar loops, and metronome ticks on the same grid as the floor step markers.
  */
class ClipTaktSpec extends AnyFunSuite:
  private val base = Figure("TestBasic", Vector(Segment(Position.Closed, Holds.Empty, Vector.fill(8)(Pause))))

  private def covering(duration: Double) =
    TrainingMocapIndex.toCapturedFigureCoveringClip(
      YoutubeTrainingClips.catalog.head,
      TrainingMocapEntry(YoutubeTrainingClips.catalog.head.id, "mocap/x.glb", duration, 25.0),
      base
    )

  test("decode reads the calibrated clips and skips the takes verification block") {
    val json =
      """{"version":1,"clips":{"yt:a:01":{"sourceBpm":145.0,"secondsPerCount":0.41379,"firstCountAt":0.7438,"bars":13},
        |"yt:b:02":{"sourceBpm":200.45,"firstCountAt":1.192,"bars":4}},
        |"takesVerification":{"take:BasicStep":{"sourceBpm":190.61,"firstCountAt":1.1263,"bars":3}}}""".stripMargin
    val m = ClipTakt.decode(json)
    assert(m.keySet == Set("yt:a:01", "yt:b:02"))
    assert(m("yt:a:01").sourceBpm == 145.0 && m("yt:a:01").firstCountAt == 0.7438 && m("yt:a:01").bars == 13)
    assert(ClipTakt.decode("").isEmpty)
  }

  test("without calibration the covering-clip figure is unchanged (firstCountAt 0, stretched tempo)") {
    val cf = covering(27.2355)
    assert(ClipTakt.applyTo(cf, None) == cf)
    assert(cf.binding.firstCountAt == 0.0)
  }

  test("calibration puts Count 1 at firstCountAt, uses the music tempo and loops whole bars") {
    val cf  = covering(27.2355)
    val cal = ClipTakt(150.07, 0.8936, 8)
    val out = ClipTakt.applyTo(cf, Some(cal))
    assert(math.abs(out.binding.firstCountAt - 0.8936) < 1e-9)
    assert(math.abs(out.binding.sourceBpm - 150.07) < 1e-6)
    assert(math.abs(out.clipTimeAt(0.0) - 0.8936) < 1e-9) // playback starts on Count 1, not at t = 0
    val n = out.playedCounts.length
    assert(n % 8 == 0 && n == 64, s"played counts $n")
    val loopEnd = out.binding.firstCountAt + n * out.binding.secondsPerCount
    assert(loopEnd <= 27.2355 + 1e-6)
    assert(27.2355 - loopEnd < 8 * out.binding.secondsPerCount + 1e-6)
    assert(math.abs(out.clipTimeAt(n.toDouble) - 0.8936) < 1e-9) // the seam returns to Count 1
    assert(out.countAt(0.0) == 1 && out.countAt(n.toDouble) == 1)
  }

  test("a calibration that does not fit one bar is ignored") {
    val cf = covering(3.0)
    assert(ClipTakt.applyTo(cf, Some(ClipTakt(150.0, 1.0))) == cf)
  }

  test("metronome clicks on counts 1, 2, 3, 5, 6, 7 fall on the floor step marker times of the calibrated grid") {
    val out = ClipTakt.applyTo(covering(44.96), Some(ClipTakt(145.0, 0.7438)))
    val pb  = CapturePlayback.start(out, time = 10.0)
    val n   = out.playedCounts.length
    val ticks = CaptureBeatSchedule.ticksBetween(pb, 0.0, n.toDouble * 2)
    val clicks = CaptureBeatSchedule.clicks(ticks)
    assert(clicks.nonEmpty)
    assert(CaptureBeatSchedule.lockErrors(pb, ticks) == 0)
    assert(math.abs(clicks.head.time - 10.0) < 1e-9) // first click at playback start = Count 1
    val spc = out.binding.secondsPerCount
    val heard = scala.collection.mutable.Set.empty[Int]
    for c <- clicks do
      val k = math.round((c.time - 10.0) / spc).toInt
      val markerClipTime = out.clipTimeAt(k.toDouble) // floor markers are sampled on this grid
      val clickClipTime  = pb.clipTimeAt(c.time)
      assert(math.abs(markerClipTime - clickClipTime) < 1e-6, s"marker $markerClipTime click $clickClipTime")
      heard += out.countAt(k.toDouble)
    assert(heard.toSet == Set(1, 2, 3, 4, 5, 6, 7, 8))
  }
