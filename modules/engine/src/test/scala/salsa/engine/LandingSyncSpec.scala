package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Every step lands ON its beat: the stepping foot reaches its spot and the weight transfer completes exactly when the
  * beat of that count sounds (the metronome click and the band are scheduled on the same BeatClock), for every figure.
  * Frame k of the timeline is the pose exactly on beat k, count k+1 (On1); the step into frame k travels during beat k-1 to k.
  */
class LandingSyncSpec extends AnyFunSuite with Matchers:
  private val Tolerance = 0.01 // beats

  private val figures: List[(String, Figure)] = List(
    "BasicStep"    -> BasicStep.figure(Position.Closed),
    "Koordination" -> Koordination.figure(Position.Closed),
    "Cucaracha"    -> Cucaracha.figure(Position.Closed),
    "Guapea"       -> Guapea.figure(Position.Closed)
  )

  private def players(f: Figure): List[(String, TimelinePlayer)] =
    val plain = TimelinePlayer(Timeline.compileOrThrow(f, Timing.On1))
    val lead  = PlayStart.player(f, Timing.On1, Position.Closed).toOption.get
    List("plain" -> plain, "from the closed stance" -> lead)

  /** The first beat (in 1/1000 beat steps within the beat before k) at which the foot is within 0.1 mm of where it
    * lands at beat k: the foot has arrived.
    */
  private def arrivalBeat(p: TimelinePlayer, d: Dancer, foot: Foot, k: Int): Double =
    def pos(b: Double) = { val fp = p.footPoseAt(b, d); if foot == Foot.Left then fp.left else fp.right }
    val target = pos(k.toDouble)
    (0 to 1000).map(i => (k - 1) + i / 1000.0).find(b => (pos(b) - target).length < 1e-4).get

  test("every step lands on its beat: the stepping foot has arrived at the end of its beat, within 0.01 beat, in every figure") {
    for (name, f) <- figures; (how, p) <- players(f); d <- Dancer.values; k <- 0 until p.timeline.beats do
      val fr = p.timeline.frame(k).dancer(d)
      fr.step.foreach { st =>
        val prev  = p.timeline.frame(k - 1).dancer(d)
        val moved = (fr.worldFoot(st.foot) - prev.worldFoot(st.foot)).length > 1e-9
        if moved then
          val arrived = arrivalBeat(p, d, st.foot, k)
          withClue(name + " " + how + " " + d + " count " + (k + 1) + " foot " + st.foot + ": ") {
            arrived should be >= (k - Tolerance - 1e-6)
            arrived should be <= k.toDouble
          }
      }
  }

  test("the weight transfer completes exactly on the beat of its count, in every figure") {
    for (name, f) <- figures; (how, p) <- players(f); d <- Dancer.values; k <- 0 until p.timeline.beats do
      val fp   = p.footPoseAt(k.toDouble, d)
      val want = if p.timeline.frame(k).dancer(d).weight == Foot.Right then 1.0 else 0.0
      withClue(name + " " + how + " " + d + " count " + (k + 1) + ": ") { fp.weightOnRight shouldBe want }
      // and a hundredth of a beat earlier it is practically there already (smooth, not late)
      if p.timeline.frame(k - 1).dancer(d).weight != p.timeline.frame(k).dancer(d).weight then
        math.abs(p.footPoseAt(k - Tolerance, d).weightOnRight - want) should be < 0.001
  }

  test("the click and the band for count n are scheduled at the landing time of count n, at 100, 140 and 180 BPM") {
    for bpm <- List(100.0, 140.0, 180.0); anchorBeat <- List(-1.0, 0.0, 3.0); anchorTime <- List(0.0, 12.34) do
      val clock  = BeatClock.start(bpm, anchorTime, anchorBeat)
      val clicks = ClickTrack.clicksBetween(clock, anchorTime, anchorTime + 20 * 60.0 / bpm).filter(_.beat >= 0)
      clicks should not be empty
      for c <- clicks do
        val landingBeat = c.beat.toDouble // frame k lands on beat k = count k+1: the beat of that count
        c.count shouldBe ((c.beat % 8).toInt + 1)
        c.time shouldBe clock.timeOf(landingBeat) +- 1e-9 // the click sounds when the foot lands
        clock.beatAt(c.time) shouldBe landingBeat +- 1e-9
  }

  test("button n shows the landed position of count n, in every figure: the feet are at frame n-1's targets and the weight is transferred") {
    for (name, f) <- figures; (how, p) <- players(f); d <- Dancer.values; n <- 1 to 8 do
      val beat = Transport.beatOfSlider(n * Transport.StepsPerBeat.toDouble)
      beat shouldBe (n - 1).toDouble
      val fr = p.timeline.frame(n - 1).dancer(d)
      val fp = p.footPoseAt(beat, d)
      withClue(name + " " + how + " " + d + " button " + n + ": ") {
        fp.left shouldBe Vec3.floor(fr.left)
        fp.right shouldBe Vec3.floor(fr.right)
        fp.weightOnRight shouldBe (if fr.weight == Foot.Right then 1.0 else 0.0)
        p.poseAt(beat).count shouldBe n
      }
  }

  test("On2: the whole pattern is shifted by one count (the break on 2): the step of slot k lands on beat k+1, still exactly on a beat") {
    val f   = BasicStep.figure(Position.Closed)
    val p   = TimelinePlayer(Timeline.compileOrThrow(f, Timing.On2))
    val on1 = Timeline.compileOrThrow(f, Timing.On1)
    for k <- 0 until on1.beats do
      p.timeline.frame(k + 1).leader.step shouldBe on1.frame(k).leader.step
      p.timeline.frame(k + 1).leader.left shouldBe on1.frame(k).leader.left
  }

  test("what is on screen is what is heard: the shown beat is the clock's beat minus the output latency, so the foot lands as the click leaves the speaker") {
    for bpm <- List(100.0, 140.0, 180.0); latency <- List(0.0, 0.016, 0.05, 0.2) do
      val clock = BeatClock.start(bpm, 5.0, -1.0)
      for k <- 0 to 16 do
        val clickAt = clock.timeOf(k.toDouble)
        // at the time the click for beat k is heard (scheduled time + latency) the picture shows exactly beat k
        Transport.visualBeat(clock, clickAt + latency, latency) shouldBe k.toDouble +- 1e-9
      Transport.visualBeat(clock, 7.7, 0.0) shouldBe clock.beatAt(7.7) +- 1e-12 // no latency reported: the clock itself
  }

  test("the latency compensation is clamped and safe: negative and NaN count as 0, huge values are capped") {
    val clock = BeatClock.start(120.0, 0.0, 0.0)
    Transport.visualBeat(clock, 3.0, -1.0) shouldBe clock.beatAt(3.0)
    Transport.visualBeat(clock, 3.0, Double.NaN) shouldBe clock.beatAt(3.0)
    Transport.visualBeat(clock, 3.0, 99.0) shouldBe clock.beatAt(3.0 - Transport.MaxOutputLatency)
  }
