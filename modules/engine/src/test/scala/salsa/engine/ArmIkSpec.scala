package salsa.engine

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import salsa.dsl.{Dancer, Hand}

class ArmIkSpec extends AnyFunSuite with Matchers with ScalaCheckPropertyChecks:
  private val leftArm  = ArmChain(Vec3(0.2, 1.4, 0), Vec3(0.25, 1.13, 0.03), Vec3(0.22, 0.87, 0.12))
  private val rightArm = ArmChain(Vec3(-0.2, 1.4, 0), Vec3(-0.25, 1.13, 0.03), Vec3(-0.22, 0.87, 0.12))
  private val coord = Gen.choose(-1.0, 1.0)
  private val vec   = for x <- coord; y <- coord; z <- coord yield Vec3(x, y, z)

  private def lengthsKept(c: ArmChain, s: ArmIkSolution): Unit =
    (s.elbow - c.shoulder).length shouldBe c.upperLength +- 1e-6
    (s.hand - s.elbow).length shouldBe c.lowerLength +- 1e-6

  test("eight handles: leader/follower x left/right x elbow/hand, ids round-trip") {
    ArmHandle.All.size shouldBe 8
    ArmHandle.All.map(_.id).distinct.size shouldBe 8
    ArmHandle.All.foreach(h => ArmHandle.parse(h.id) shouldBe Some(h))
    ArmHandle.parse("nobody") shouldBe None
    ArmHandle.All.count(_.dancer == Dancer.Leader) shouldBe 4
    ArmHandle.All.count(_.side == Hand.Right) shouldBe 4
  }

  test("a small reachable hand move is hit exactly") {
    for arm <- Seq(leftArm, rightArm) do
      val s = ArmIk.solve(arm, ArmTarget(hand = Some(Vec3(0.0, 0.03, 0.02))))
      s.hand.distance(arm.hand + Vec3(0.0, 0.03, 0.02)) should be < 1e-6
      lengthsKept(arm, s)
  }

  test("no correction leaves the animated arm unchanged") {
    val s = ArmIk.solve(leftArm, ArmTarget())
    s.elbow shouldBe leftArm.elbow
    s.hand shouldBe leftArm.hand
  }

  for (name, arm) <- Seq("left" -> leftArm, "right" -> rightArm) do
    test(s"dragging the $name hand reaches a reachable target exactly and keeps bone lengths") {
      forAll(vec) { o =>
        val off = o * 0.15
        val s = ArmIk.solve(arm, ArmTarget(hand = Some(off)))
        val d = (arm.hand + off - arm.shoulder).length
        if d <= arm.upperLength + arm.lowerLength - ArmIk.Epsilon && d >= math.abs(arm.upperLength - arm.lowerLength) + ArmIk.Epsilon then
          s.hand.distance(arm.hand + off) should be < 1e-6
        lengthsKept(arm, s)
      }
    }

    test(s"dragging the $name hand out of reach clamps to the arm reach without NaN") {
      val far = Vec3(3, 3, 3)
      val s = ArmIk.solve(arm, ArmTarget(hand = Some(far)))
      lengthsKept(arm, s)
      val reach = arm.upperLength + arm.lowerLength
      (s.hand - arm.shoulder).length should be <= reach
      (s.hand - arm.shoulder).length should be > reach - 1e-3
      val dir = (arm.hand + far - arm.shoulder).normalized
      (s.hand - arm.shoulder).normalized.dot(dir) should be > 0.999
    }

    test(s"dragging the $name hand into the shoulder clamps to the fold limit without NaN") {
      val into = arm.shoulder - arm.hand + Vec3(1e-6, 0, 0)
      val s = ArmIk.solve(arm, ArmTarget(hand = Some(into)))
      lengthsKept(arm, s)
      (s.hand - arm.shoulder).length should be >= math.abs(arm.upperLength - arm.lowerLength) - 1e-9
    }

    test(s"dragging the $name elbow keeps the hand anchored and puts the elbow on the elbow circle") {
      forAll(vec) { o =>
        val s = ArmIk.solve(arm, ArmTarget(elbow = Some(o * 0.2)))
        s.hand.distance(arm.hand) should be < 1e-6
        lengthsKept(arm, s)
      }
    }

    test(s"the $name elbow dragged around the shoulder-hand axis follows the drag direction") {
      val axis = (arm.hand - arm.shoulder).normalized
      val e0 = arm.elbow - arm.shoulder
      val perp = (e0 - axis * e0.dot(axis)).normalized
      val side = axis.cross(perp).normalized
      val moved = arm.elbow + side * 0.1
      val onCircle = ArmIk.elbowOnCircle(arm, arm.hand, moved)
      val s = ArmIk.solve(arm, ArmTarget(elbow = Some(onCircle - arm.elbow)))
      s.elbow.distance(onCircle) should be < 1e-6
      s.hand.distance(arm.hand) should be < 1e-6
      (s.elbow - arm.elbow).dot(side) should be > 0.0
    }

  test("degenerate drags (NaN, zero) never produce NaN") {
    val s1 = ArmIk.solve(leftArm, ArmTarget(hand = Some(Vec3(Double.NaN, 0, 0))))
    s1.elbow.x.isNaN shouldBe false
    val s2 = ArmIk.solve(leftArm, ArmTarget(hand = Some(leftArm.shoulder - leftArm.hand)))
    s2.hand.x.isNaN shouldBe false
    s2.elbow.y.isNaN shouldBe false
    val e = ArmIk.elbowOnCircle(leftArm, leftArm.hand, leftArm.shoulder)
    e.x.isNaN shouldBe false
  }

  test("shoulder/elbow bone rotation: shortest arc maps the old bone direction to the new one, continuously") {
    def rotate(q: (Double, Double, Double, Double), v: Vec3): Vec3 =
      val (x, y, z, w) = q
      val u = Vec3(x, y, z)
      u * (2 * u.dot(v)) + v * (w * w - u.dot(u)) + u.cross(v) * (2 * w)
    val unit = vec.suchThat(_.length > 0.1).map(_.normalized)
    forAll(unit, unit) { (a, b) =>
      val q = ArmIk.rotationBetween(a, b)
      rotate(q, a).distance(b) should be < 1e-6
    }
    var prev = ArmIk.rotationBetween(Vec3(0, -1, 0), Vec3(0, -1, 0))
    for i <- 1 to 60 do
      val ang = i * 0.05
      val q = ArmIk.rotationBetween(Vec3(0, -1, 0), Vec3(math.sin(ang), -math.cos(ang), 0))
      val dot = math.abs(q._1 * prev._1 + q._2 * prev._2 + q._3 * prev._3 + q._4 * prev._4)
      dot should be > 0.99
      prev = q
    ArmIk.rotationBetween(Vec3(0, -1, 0), Vec3(0, 1, 0))._4 shouldBe 0.0 +- 1e-9
  }
