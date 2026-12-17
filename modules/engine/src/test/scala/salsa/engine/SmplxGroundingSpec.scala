package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class SmplxGroundingSpec extends AnyFunSuite with Matchers:
  private val s = SmplxNeutral.Leader
  private def lowestFoot(p: SmplxPose): Double =
    val j = SmplxRetarget.joints(s, p)
    SmplxGrounding.FootJoints.map(n => j(s.index(n)).y - (s.bind(s.index(n)).y - s.soleY)).min

  test("the rest pose already stands on the floor"):
    SmplxGrounding.lift(s, SmplxRetarget.rest(s)) shouldBe 0.0 +- 1e-9

  test("a sunken pose is lifted back onto the floor"):
    val r = SmplxRetarget.rest(s)
    val sunk = r.copy(root = r.root - Vec3(0, 0.05, 0))
    SmplxGrounding.lift(s, sunk) shouldBe 0.05 +- 1e-9
    SmplxGrounding.grounded(s, sunk).root.y shouldBe r.root.y +- 1e-9

  test("a raised pose is never lowered"):
    val r = SmplxRetarget.rest(s)
    val up = r.copy(root = r.root + Vec3(0, 0.03, 0))
    SmplxGrounding.lift(s, up) shouldBe 0.0
    SmplxGrounding.grounded(s, up) shouldBe up

  test("the video-driven BasicStep stays grounded over all counts with small corrections"):
    val steps = VideoBasicStep.default
    for k <- 0 until 64 do
      val pos = k * 8.0 / 64
      val (l, f) = steps.frames(pos)
      for (sk, p) <- Seq(SmplxNeutral.Leader -> l.pose, SmplxNeutral.Follower -> f.pose) do
        val g = SmplxGrounding.grounded(sk, p)
        val j = SmplxRetarget.joints(sk, g)
        val low = SmplxGrounding.FootJoints.map(n => j(sk.index(n)).y - (sk.bind(sk.index(n)).y - sk.soleY)).min
        low should be >= -1e-9
        SmplxGrounding.lift(sk, p) should be < 0.05
        g.isFinite shouldBe true
    lowestFoot(SmplxRetarget.rest(s)) shouldBe 0.0 +- 1e-9
