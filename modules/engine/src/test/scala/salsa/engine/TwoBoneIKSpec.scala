package salsa.engine

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import salsa.dsl.Hand

class TwoBoneIKSpec extends AnyFunSuite with Matchers with ScalaCheckPropertyChecks:
  private val U  = 0.28
  private val Lo = 0.35 // reach 0.63, fold limit 0.07

  private val coord = Gen.choose(-2.0, 2.0)
  private val vec   = for x <- coord; y <- coord; z <- coord yield Vec3(x, y, z)
  private val nonZero = vec.suchThat(_.length > 0.1)
  private val unit    = nonZero.map(_.normalized)

  test("reachable targets are hit exactly and both segment lengths are preserved") {
    forAll(vec, unit, Gen.choose(0.08, 0.62), nonZero) { (root, dir, r, pole) =>
      val target = root + dir * r
      val res    = TwoBoneIK.solve(root, target, U, Lo, pole)
      res.status shouldBe IKStatus.Reached
      res.reachable shouldBe true
      res.end.distance(target) should be < 1e-9
      (res.mid - root).length shouldBe U +- 1e-9
      (res.end - res.mid).length shouldBe Lo +- 1e-9
    }
  }

  test("a target exactly at full extension is reached") {
    val res = TwoBoneIK.solve(Vec3.Zero, Vec3(0.63, 0, 0), U, Lo, Vec3(0, -1, 0))
    res.status shouldBe IKStatus.Reached
    res.mid.x shouldBe U +- 1e-6
    res.mid.y shouldBe 0.0 +- 1e-6
  }

  test("targets out of reach are clamped to full extension towards the target and reported") {
    forAll(vec, unit, Gen.choose(0.64, 3.0), nonZero) { (root, dir, r, pole) =>
      val res = TwoBoneIK.solve(root, root + dir * r, U, Lo, pole)
      res.status shouldBe IKStatus.TooFar
      res.reachable shouldBe false
      (res.end - root).length shouldBe (U + Lo) +- 1e-9
      (res.end - root).normalized.distance(dir) should be < 1e-9
      (res.mid - root).length shouldBe U +- 1e-9
      (res.end - res.mid).length shouldBe Lo +- 1e-9
      // fully extended: the elbow lies on the line to the hand
      res.mid.distance(root + dir * U) should be < 1e-6
    }
  }

  test("targets too close to fold onto are clamped and reported") {
    forAll(vec, unit, Gen.choose(0.0, 0.05), nonZero) { (root, dir, r, pole) =>
      val res = TwoBoneIK.solve(root, root + dir * r, U, Lo, pole)
      res.status shouldBe IKStatus.TooClose
      (res.mid - root).length shouldBe U +- 1e-9
      (res.end - res.mid).length shouldBe Lo +- 1e-9
    }
  }

  test("the elbow bends towards the pole") {
    forAll(vec, unit, Gen.choose(0.2, 0.55), nonZero) { (root, dir, r, pole) =>
      val res  = TwoBoneIK.solve(root, root + dir * r, U, Lo, pole)
      val side = pole - dir * pole.dot(dir)
      whenever(side.length > 0.05) {
        val onLine = root + dir * (res.mid - root).dot(dir)
        (res.mid - onLine).dot(side) should be > 0.0
      }
    }
  }

  test("example: reaching forward and down, a pole pointing down puts the elbow below the line to the hand") {
    val shoulder = Vec3(0, 1.5, 0)
    val res      = TwoBoneIK.solve(shoulder, Vec3(0.3, 1.3, 0.2), U, Lo, Vec3(0, -1, 0))
    val line     = Vec3(0.3, -0.2, 0.2).normalized
    val onLine   = shoulder + line * (res.mid - shoulder).dot(line)
    res.mid.y should be < onLine.y
    val up = TwoBoneIK.solve(shoulder, Vec3(0.3, 1.3, 0.2), U, Lo, Vec3(0, 1, 0))
    up.mid.y should be > onLine.y
  }

  test("a pole parallel to the reach direction still gives a finite pose") {
    val res = TwoBoneIK.solve(Vec3(0, 1.5, 0), Vec3(0, 1.1, 0), U, Lo, Vec3(0, -1, 0))
    List(res.mid.x, res.mid.y, res.mid.z, res.end.x, res.end.y, res.end.z).foreach(v => v.isNaN shouldBe false)
    (res.mid - Vec3(0, 1.5, 0)).length shouldBe U +- 1e-9
    // a target on the root itself is handled too
    val same = TwoBoneIK.solve(Vec3.Zero, Vec3.Zero, U, Lo, Vec3(0, -1, 0))
    same.status shouldBe IKStatus.TooClose
    same.mid.x.isNaN shouldBe false
  }

  test("arm solver uses the mannequin's proportions and puts the wrist on the forearm line") {
    import ArmProportions.*
    val sh = Vec3(0.2, 1.5, 0)
    val a  = ArmSolver.solve(sh, Vec3(0.35, 1.2, 0.35), Hand.Left)
    a.status shouldBe IKStatus.Reached
    a.hand.distance(Vec3(0.35, 1.2, 0.35)) should be < 1e-9
    a.elbow.distance(sh) shouldBe UpperArm +- 1e-9
    a.wrist.distance(a.elbow) shouldBe Forearm +- 1e-9
    a.hand.distance(a.wrist) shouldBe HandLength +- 1e-9
    // wrist lies between elbow and hand
    a.wrist.distance(a.elbow) + a.wrist.distance(a.hand) shouldBe a.elbow.distance(a.hand) +- 1e-9
    a.elbowFlexion should be > 0.1
  }

  test("a fully extended arm has no elbow flexion and an unreachable target is reported on the pose") {
    val far = ArmSolver.solve(Vec3(0, 1.5, 0), Vec3(2, 1.5, 0), Hand.Right)
    far.status shouldBe IKStatus.TooFar
    far.reachable shouldBe false
    far.elbowFlexion shouldBe 0.0 +- 1e-6
    far.hand.x shouldBe ArmProportions.Reach +- 1e-9
  }

  test("arm proportions add up") {
    ArmProportions.Reach shouldBe 0.63 +- 1e-12
    ArmProportions.ElbowToHand shouldBe 0.35 +- 1e-12
  }
