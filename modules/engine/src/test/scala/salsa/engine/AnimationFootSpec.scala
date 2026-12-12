package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Frame-by-frame check of the BasicStep through the path the renderer uses: PlayStart.player(...).poseAt(beat),
  * whose DancerPose the mannequins are driven from directly (Main render loop -> Mannequin.update).
  * Sampled at every count boundary and every mid-beat, for all four feet, in Open and Cuddle.
  */
class AnimationFootSpec extends AnyFunSuite with Matchers:
  private val cell = Timeline.CellSize
  private val tol  = 0.01 // the body solver may pull a standing foot a few mm on long strides

  /** Leader offsets from home (cells, own facing) after counts 1..8; index 0 = the start pose (the closed stance:
    * the dance starts from the static pose, so the first step is a half step); after count 8 the rest stance.
    */
  private val leaderLeft  = Vector(0.0, 0.5, 0.5, -0.5, -0.5, -0.5, -0.5, -0.5, -0.5)
  private val leaderRight = Vector(0.0, 0.0, 0.0, 0.0, 0.0, -1.0, -1.0, 0.0, 0.0)

  private def player(p: Position, timing: Timing = Timing.On1) =
    PlayStart.player(BasicStep.figure(Position.Closed), timing, p).fold(e => fail(e.toString), identity)

  private def ankle(d: DancerPose, f: Foot): Vec3 =
    Vec3.toWorld(d.placement, (if f == Foot.Left then d.leftLeg else d.rightLeg).ankle)

  /** Expected world ankle of a foot at count boundary c (0 = start), as offset from the start ankle. */
  private def expectedOffset(p: Position, c: Int, d: Dancer, f: Foot): Double =
    val sign = if d == Dancer.Leader then 1.0 else if p.followerRule == FollowerRule.Mirror then -1.0 else 1.0
    // the follower uses the opposite foot: her R follows the leader's L, her L the leader's R
    val cells =
      if d == Dancer.Leader then (if f == Foot.Left then leaderLeft(c) else leaderRight(c))
      else (if f == Foot.Right then leaderLeft(c) else leaderRight(c))
    // world x grows along the leader's facing (+x); a dancer facing +x moves +x when stepping forward
    val facing = if d == Dancer.Leader then 1.0 else if p.followerRule == FollowerRule.Mirror then -1.0 else 1.0
    sign * facing * cells * cell

  /** Horizontal distance: the body solver can lift a foot a little when it cannot reach (Cuddle count 6). */
  private def horiz(v: Vec3): Double = math.hypot(v.x, v.z)

  private def feet(pl: TimelinePlayer, b: Double): Map[(Dancer, Foot), Vec3] =
    val s = pl.poseAt(b)
    (for d <- Dancer.values; f <- Foot.values yield (d, f) -> ankle(if d == Dancer.Leader then s.leader else s.follower, f)).toMap

  private def checkPosition(p: Position): Unit =
    val pl    = player(p)
    val start = feet(pl, -1.0)
    withClue(p.toString) {
      for c <- 0 to 8 do
        val beat = if c == 0 then -1.0 else (c - 1).toDouble
        val now  = feet(pl, beat)
        for d <- Dancer.values; f <- Foot.values do
          val delta = now((d, f)) - start((d, f))
          withClue(" count " + c + " " + d + " " + f + ": ") {
            delta.x shouldBe expectedOffset(p, c, d, f) +- tol
            delta.z shouldBe 0.0 +- tol
          }
      // mid-beats: between the two neighbouring count boundaries (smoothstep), so within their range
      for c <- 0 until 8 do
        val beat = if c == 0 then -0.5 else (c - 1) + 0.5
        val now  = feet(pl, beat)
        for d <- Dancer.values; f <- Foot.values do
          val delta = (now((d, f)) - start((d, f))).x
          val a = expectedOffset(p, c, d, f); val b = expectedOffset(p, c + 1, d, f)
          withClue(" mid after count " + c + " " + d + " " + f + ": ") {
            delta should be >= math.min(a, b) - tol
            delta should be <= math.max(a, b) + tol
          }
    }

  test("Open: rendered ankles at every count boundary and mid-beat match the BasicStep targets")(checkPosition(Position.Open))
  test("Cuddle: rendered ankles at every count boundary and mid-beat match the BasicStep targets")(checkPosition(Position.Cuddle))
  test("Closed: rendered ankles at every count boundary and mid-beat match the BasicStep targets")(checkPosition(Position.Closed))

  test("the lead-in starts exactly at the static pose (beat -1) and only then moves toward count 1") {
    for p <- List(Position.Open, Position.Cuddle) do
      val pl = player(p)
      val st = StaticPose.of(p)
      pl.poseAt(-1.0).leader shouldBe st.leader
      pl.poseAt(-1.0).follower shouldBe st.follower
      val a = feet(pl, -1.0); val mid = feet(pl, -0.5); val one = feet(pl, 0.0)
      // halfway through the lead-in the stepping foot is between its start and its count-1 target
      val moved = (mid((Dancer.Leader, Foot.Left)) - a((Dancer.Leader, Foot.Left))).x
      val full  = (one((Dancer.Leader, Foot.Left)) - a((Dancer.Leader, Foot.Left))).x
      moved should be > 0.0
      moved should be < full
  }

  test("rock counts: between count 1 and count 2 no foot moves, the weight changes") {
    for p <- List(Position.Open, Position.Cuddle) do
      val pl = player(p)
      val a = feet(pl, 0.0)
      for b <- List(0.25, 0.5, 0.75, 1.0); k <- a.keys do
        withClue(p.toString + " beat " + b + " " + k) { horiz(feet(pl, b)(k) - a(k)) shouldBe 0.0 +- tol }
      pl.poseAt(0.0).leader.weightOnRight shouldBe 0.0
      pl.poseAt(1.0).leader.weightOnRight shouldBe 1.0
      // count 6: no foot moves between count 5 and count 6
      val c5 = feet(pl, 4.0)
      for b <- List(4.5, 5.0); k <- c5.keys do horiz(feet(pl, b)(k) - c5(k)) shouldBe 0.0 +- 0.015
      pl.poseAt(5.0).leader.weightOnRight shouldBe 0.0
  }

  test("On1 is the default timing; On2 shifts the whole step by one count") {
    Timing.On1.offset shouldBe 0
    PlaybackState.Default.timing shouldBe Timing.On1
    val on2 = player(Position.Open, Timing.On2)
    val start = feet(on2, -1.0)
    // On2: the whole step shifts one count: frame 0 shows the end of the previous 8-count, the rest stance (L half a
    // cell back), so the first step from the closed stance is a half step BACK; the step to +0.5 lands on count 2
    (feet(on2, 0.0)((Dancer.Leader, Foot.Left)) - start((Dancer.Leader, Foot.Left))).x shouldBe -0.5 * cell +- tol
    (feet(on2, 1.0)((Dancer.Leader, Foot.Left)) - start((Dancer.Leader, Foot.Left))).x shouldBe 0.5 * cell +- tol
    (feet(on2, 2.0)((Dancer.Leader, Foot.Left)) - start((Dancer.Leader, Foot.Left))).x shouldBe 0.5 * cell +- tol // rock
  }
