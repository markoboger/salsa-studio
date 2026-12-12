package salsa.engine

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import salsa.dsl.*

class PlayerSpec extends AnyFunSuite with Matchers with ScalaCheckPropertyChecks:
  val basic: Figure =
    figure("basic", Position.Closed)(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
  val timeline: Timeline = Timeline.compileOrThrow(basic)
  val player             = TimelinePlayer(timeline)

  test("smoothstep and lerp hit their end points") {
    Interpolation.smoothstep(0) shouldBe 0.0
    Interpolation.smoothstep(1) shouldBe 1.0
    Interpolation.smoothstep(0.5) shouldBe 0.5
    Interpolation.lerp(2, 4, 0.25) shouldBe 2.5
    Interpolation.lerpAngle(3.0, -3.0, 0.5) shouldBe math.Pi +- 0.3
  }

  test("on a whole beat the feet are exactly at the frame's targets") {
    for k <- 0 until 8 do
      val fp = player.footPoseAt(k, Dancer.Leader)
      val fr = timeline.frame(k).leader
      fp.left shouldBe Vec3.floor(fr.left)
      fp.right shouldBe Vec3.floor(fr.right)
  }

  test("half way to count 1 the left foot is half way forward and lifted") {
    val fp = player.footPoseAt(-0.5, Dancer.Leader)
    fp.left.z shouldBe (Timeline.StepLength / 2) +- 1e-9
    fp.left.y shouldBe player.FootLift +- 1e-9
    fp.right.y shouldBe 0.0
  }

  test("weight shifts from the right to the left foot on the way to count 1") {
    player.footPoseAt(-1, Dancer.Leader).weightOnRight shouldBe 1.0
    player.footPoseAt(-0.5, Dancer.Leader).weightOnRight shouldBe 0.5
    player.footPoseAt(0, Dancer.Leader).weightOnRight shouldBe 0.0
  }

  test("interpolated feet stay between their two targets") {
    forAll(Gen.choose(0.0, 64.0)) { b =>
      val fp = player.footPoseAt(b, Dancer.Follower)
      fp.left.z shouldBe <=(Timeline.StepLength + 1e-9)
      fp.left.z shouldBe >=(-Timeline.StepLength - 1e-9)
      fp.left.y shouldBe >=(0.0)
    }
  }

  test("the count display follows the beat") {
    player.poseAt(0.2).count shouldBe 1
    player.poseAt(4.9).count shouldBe 5
    player.poseAt(15.0).count shouldBe 8
  }

  test("the leg solver keeps bone lengths and bends the knee forward") {
    forAll(Gen.choose(-0.3, 0.3), Gen.choose(-0.2, 0.2)) { (dz, dx) =>
      val hip = Vec3(0.09, 0.9, 0)
      val leg = LegSolver.solve(hip, Vec3(0.09 + dx, 0.07, dz), 0.44, 0.44, Vec3(0, 0, 1))
      leg.knee.distance(leg.hip) shouldBe 0.44 +- 1e-6
      leg.knee.distance(leg.ankle) shouldBe 0.44 +- 1e-6
      leg.knee.z shouldBe >(math.min(0.0, dz) - 1e-9)
    }
  }

  test("an unreachable foot target stretches the leg straight") {
    val leg = LegSolver.solve(Vec3(0, 1, 0), Vec3(0, -1, 0), 0.4, 0.4, Vec3(0, 0, 1))
    leg.ankle.y shouldBe (1 - 0.8) +- 1e-5
  }

  test("the body solver puts the pelvis over the supporting foot") {
    val pose = SimpleBodySolver().solve(player.footPoseAt(0, Dancer.Leader))
    pose.pelvis.z shouldBe >(0.1)
    pose.weightOnRight shouldBe 0.0
  }
