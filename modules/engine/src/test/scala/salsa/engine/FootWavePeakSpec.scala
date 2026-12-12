package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Each wave peaks exactly on its count's beat: count n is timeline beat n-1 = slider n (Transport), on the same
  * BeatClock time axis as playback, at several tempos, also through the player's foot landing and the transport mapping.
  */
class FootWavePeakSpec extends AnyFunSuite with Matchers:
  private val timeline = Timeline.compileOrThrow(BasicStep.figure(Position.Closed), Timing.On1)
  private val tolBeats = 0.01 // the requirement: within 1/100 beat

  /** Strength of this event's wave at a beat in the cycle starting at beat 8 (0 when it is not running). */
  private def strength(e: WaveEvent, beat: Double): Double =
    FootWave.active(timeline, beat).find(w => w.event == e && w.landedAt == 8.0 + e.landingBeat).map(_.intensity).getOrElse(0.0)

  private def maxFor(e: WaveEvent) = Ripple.MaxOpacity * (if e.source == WaveSource.WeightChange then Ripple.WeightChangeShare else 1.0)

  for bpm <- Seq(100.0, 120.0, 140.0, 180.0) do
    test(s"at $bpm BPM every wave's peak time is its count's beat time (tolerance 1/100 beat), sampled every millisecond") {
      val clock  = BeatClock.start(bpm, 3.0, 0.0)
      val events = FootWave.events(timeline)
      events should have size 12
      for e <- events do
        val countBeat = (e.count - 1).toDouble // count n lands on beat n-1
        e.landingBeat.toDouble shouldBe countBeat
        val peakTime = clock.timeOf(8.0 + FootWave.peakBeat(e.landingBeat))
        peakTime shouldBe clock.timeOf(8.0 + countBeat) +- 1e-12
        val step   = 0.001
        val from   = clock.timeOf(8.0 + countBeat - 0.3)
        val to     = clock.timeOf(8.0 + countBeat + 0.3)
        val times  = Iterator.iterate(from)(_ + step).takeWhile(_ <= to).toVector
        val values = times.map(t => strength(e, clock.beatAt(t)))
        val best   = values.zip(times).maxBy(_._1)
        best._1 should be >= 0.98 * maxFor(e) // the sample next to the count (1 ms grid) is at full strength
        math.abs(clock.beatAt(best._2) - (8.0 + countBeat)) should be <= tolBeats
        strength(e, 8.0 + countBeat) shouldBe maxFor(e) +- 1e-9 // exactly on the count: full strength
        values.zip(times).filter(_._2 < peakTime - 0.5 * step).map(_._1).foreach(_ shouldBe 0.0) // nothing before the count
        strength(e, 8.0 + countBeat + 0.2) should be < strength(e, 8.0 + countBeat + 0.1) // weaker after it
    }

  test("the transport mapping lines up: slider n (and beat button n) is beat n-1, where count n's wave starts") {
    for n <- Seq(1, 2, 3, 5, 6, 7) do
      val beat = Transport.beatOfSlider(n * Transport.StepsPerBeat)
      beat shouldBe (n - 1).toDouble
      Transport().goToCount(n).beat shouldBe beat
      Transport.countAt(beat) shouldBe Some(n)
      val mine = FootWave.active(timeline, beat, from = 0.0).filter(_.event.count == n)
      mine should have size 2 // leader and follower
      all(mine.map(_.progress)) shouldBe 0.0
      all(mine.map(_.intensity)) should be >= Ripple.MaxOpacity * Ripple.WeightChangeShare - 1e-9
    Transport.readout(3.0) shouldBe "3.00"
    Transport.beatOfSlider(300) shouldBe 2.0
    for n <- Seq(4, 8) do
      FootWave.active(timeline, Transport.beatOfSlider(n * 100), from = 0.0).filter(_.landedAt == (n - 1).toDouble) shouldBe empty
  }

  test("the wave and the foot land on the same beat: the stepping foot reaches its new spot on the wave's landing beat, not before") {
    val player = PlayStart.player(BasicStep.figure(Position.Closed), Timing.On1, Position.Closed).fold(e => fail(e.toString), identity)
    for (count, foot) <- Seq((1, Foot.Left), (3, Foot.Left), (5, Foot.Right), (7, Foot.Right)) do
      val landing = (count - 1).toDouble
      def z(beat: Double) =
        val p = player.poseAt(beat).leader
        (if foot == Foot.Left then p.leftLeg else p.rightLeg).ankle.z
      val ev = FootWave.events(timeline).find(e => e.dancer == Dancer.Leader && e.count == count).get
      ev.foot shouldBe foot
      ev.landingBeat.toDouble shouldBe landing
      math.abs(z(landing + 0.5) - z(landing)) should be < 0.005 // arrived: it no longer moves
      math.abs(z(landing - 0.3) - z(landing)) should be > 0.005 // still moving before
      FootWave.active(timeline, landing, from = 0.0).exists(w => w.event == ev && w.progress == 0.0) shouldBe true
      FootWave.active(timeline, landing - 0.05, from = 0.0).exists(_.event == ev) shouldBe false
  }

  test("the glow under the foot peaks on the landing too and is gone by 60% of the ripple") {
    Ripple.glow(0.0) shouldBe Ripple.GlowMax
    Ripple.glow(Ripple.GlowEnd) shouldBe 0.0 +- 1e-12
    val g = (0 to 10).map(i => Ripple.glow(i / 20.0))
    g.zip(g.tail).foreach((a, b) => a should be > b)
  }
