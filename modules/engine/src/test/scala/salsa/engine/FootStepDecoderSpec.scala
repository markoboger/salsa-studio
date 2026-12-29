package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class FootStepDecoderSpec extends AnyFunSuite with Matchers:
  private def sole(x: Double, z: Double): SoleMark = SoleMark(Vec2(x, z), 0.0, 0.0)

  /** Sole lookup from per-foot positions per beat; beats beyond the given list repeat the last position. */
  private def solesOf(left: Vector[(Double, Double)], right: Vector[(Double, Double)]): (Foot, Int) => SoleMark =
    (f, k) =>
      val v = if f == Foot.Left then left else right
      val (x, z) = v(math.max(0, math.min(k, v.size - 1)))
      sole(x, z)

  private def ruleSeq(d: Dancer, last: Int): Map[Int, Foot] =
    (0 to last).filter(k => FootstepRule.numberOfCount(MotionFootprints.countOf(k)).isDefined)
      .map(k => k -> FootstepRule.expectedFoot(d, FootstepRule.numberOfCount(MotionFootprints.countOf(k)).get)).toMap

  /** The foot of every beat mark of a dancer, stance marks included (the landed count is flagged as stance). */
  private def decodedFeet(prints: Vector[Footprint], d: Dancer): Map[Int, Foot] =
    prints.filter(p => p.dancer == d).flatMap(p => p.beats.map(_ -> p.foot)).toMap

  test("still feet: every step count gets the foot of the default footstep rule, leader and follower"):
    val still = solesOf(Vector((0.0, 0.0)), Vector((0.2, 0.0)))
    for d <- Dancer.values do FootStepDecoder.decode(d, 15, still) shouldBe ruleSeq(d, 15)

  test("pause counts 4 and 8 carry no decoded step"):
    val still = solesOf(Vector((0.0, 0.0)), Vector((0.2, 0.0)))
    val dec = FootStepDecoder.decode(Dancer.Leader, 15, still)
    dec.keySet shouldBe Set(0, 1, 2, 4, 5, 6, 8, 9, 10, 12, 13, 14)
    FootStepDecoder.footAt(Dancer.Leader, 3, 7, still) shouldBe None

  test("noisy single-count flips that contradict the rule and the alternation are decoded back to the rule"):
    // leader basic step, but on count 2 of bar 2 (beat 9) the LEFT sole jumps 30 cm and the right sole stays
    val left  = Vector.fill(8)((0.0, 0.0)) ++ Vector((0.0, 0.0), (0.30, 0.0), (0.30, 0.0), (0.30, 0.0), (0.30, 0.0), (0.30, 0.0), (0.30, 0.0), (0.30, 0.0))
    val right = Vector.fill(16)((0.2, 0.0))
    val s = solesOf(left, right)
    val dec = FootStepDecoder.decode(Dancer.Leader, 15, s)
    dec(9) shouldBe Foot.Right
    dec shouldBe ruleSeq(Dancer.Leader, 15)

  test("alternation continues across the pause counts"):
    val still = solesOf(Vector((0.0, 0.0)), Vector((0.2, 0.0)))
    val dec = FootStepDecoder.decode(Dancer.Follower, 15, still)
    // count 3 (beat 2) -> count 5 (beat 4) across pause 4, and count 7 (beat 6) -> count 1 of the next bar (beat 8)
    dec(2) should not be dec(4)
    dec(6) should not be dec(8)

  test("a genuine exception survives when the kinematic evidence is overwhelming"):
    // the leader steps LEFT again on count 7 (beat 6) with a 60 cm move while the right foot stays put
    val left  = Vector((0.0, 0.0), (0.0, 0.0), (0.0, 0.0), (0.0, 0.0), (0.0, 0.0), (0.0, 0.0), (0.0, 0.60), (0.0, 0.60))
    val right = Vector.fill(8)((0.2, 0.0))
    val dec = FootStepDecoder.decode(Dancer.Leader, 7, solesOf(left, right))
    dec(6) shouldBe Foot.Left

  test("a moderate contrary movement is not enough to break the rule"):
    // left foot moves 12 cm on count 7 (beat 6): below the evidence needed to overturn rule + alternation
    val left  = Vector((0.0, 0.0), (0.0, 0.0), (0.0, 0.0), (0.0, 0.0), (0.0, 0.0), (0.0, 0.0), (0.0, 0.12), (0.0, 0.12))
    val right = Vector.fill(8)((0.2, 0.0))
    FootStepDecoder.decode(Dancer.Leader, 7, solesOf(left, right))(6) shouldBe Foot.Right

  test("captured footprints in Auto mode use the decoded foot"):
    // both feet travel 20 cm per count (tie) -> rule; plus a left-foot jump on beat 9 that the old per-count guess took
    def s(d: Dancer, f: Foot, k: Int): SoleMark =
      val x = (if d == Dancer.Leader then -0.3 else 0.3) + (if f == Foot.Left then 0.08 else -0.08)
      val jump = d == Dancer.Leader && f == Foot.Left && k >= 9
      SoleMark(Vec2(x + (if jump then 0.30 else 0.0), 0.2 * k), 0.0, 0.0)
    val bar2 = MotionFootprints.captured("Crossbody Lead", 9.0, s)
    decodedFeet(bar2, Dancer.Leader).get(9) shouldBe Some(Foot.Right)
    val l = decodedFeet(bar2, Dancer.Leader)
    for (k, f) <- ruleSeq(Dancer.Leader, 15) if k >= 8 do l.get(k).foreach(_ shouldBe f)

  test("captured footprints: explicit board/ML feet are not changed by the decoder"):
    def s(d: Dancer, f: Foot, k: Int): SoleMark = SoleMark(Vec2(if f == Foot.Left then 0.1 else -0.1, 0.0), 0.0, 0.0)
    val forced: (Dancer, Int) => CapturedCountStep =
      (d, k) => if MotionFootprints.countOf(k) == 2 then CapturedCountStep.Stepping(Foot.Left) else MotionFootprints.defaultCountStep(d, k)
    val prints = MotionFootprints.captured("Crossbody Lead", 1.0, s, countStep = forced)
    prints.filter(p => p.dancer == Dancer.Leader && p.beats.contains(1)).map(_.foot).distinct shouldBe Vector(Foot.Left)
