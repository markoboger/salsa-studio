package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import salsa.dsl.HandPlane.*; import salsa.engine.HandPlaneHeights.*

class HandPlaneSpec extends AnyFunSuite with Matchers:
  import TestPoses.*

  private def world(p: DancerPose, v: Vec3): Vec3 = Vec3.toWorld(p.placement, v)

  test("there are exactly seven hand-plane levels, declared in descending height") {
    HandPlane.values.toList shouldBe List(
      TopShelf, Halo, NeckShoulder, ShoulderBlade, Chest, SolarPlexus, Hip)
  }

  test("heights strictly decrease in declaration order: TopShelf > Halo > NeckShoulder > ShoulderBlade > Chest > SolarPlexus > Hip") {
    byHeightDesc shouldBe HandPlane.values.toList
    val hs = HandPlane.values.toList.map(_.height)
    hs.zip(hs.tail).foreach((a, b) => a should be > b)
    byHeight shouldBe List(Hip, SolarPlexus, Chest, ShoulderBlade, NeckShoulder, Halo, TopShelf)
  }

  test("ShoulderBlade is exactly the height of the Closed leader's hands on the follower's shoulder blades") {
    val s = StaticPose.of(Position.Closed)
    val l = s.leader
    for arm <- List(l.leftArm, l.rightArm) do
      ShoulderBlade.height shouldBe world(l, arm.get.hand).y +- 1e-9
    ShoulderBlade.height shouldBe 1.435 +- 1e-9
  }

  test("Chest is the back / chest anchor and lies below ShoulderBlade") {
    val p = pose(Vec2(0, 0), East)
    Chest.height shouldBe world(p, BodyAnchors.local(p, BodyPart.Back)).y +- 1e-9
    Chest.height should be < ShoulderBlade.height
    ShoulderBlade.height should be < NeckShoulder.height
  }

  test("Halo is above the top of the head") {
    Halo.height should be > HeadTopWorldHeight
    HeadTopWorldHeight shouldBe 1.76 +- 1e-9
  }

  test("TopShelf is reachable: at shoulder height plus the full arm length") {
    TopShelf.height should be <= ShoulderWorldHeight + ArmProportions.Reach + 1e-9
    TopShelf.height shouldBe (1.50 + 0.28 + 0.27 + 0.08) +- 1e-9
  }

  test("Hip matches the waist / hip body anchor") {
    val p = pose(Vec2(0, 0), East)
    Hip.height shouldBe world(p, BodyAnchors.local(p, BodyPart.Waist(Hand.Left))).y +- 1e-9
  }

  test("SolarPlexus lies between Hip and Chest") {
    SolarPlexus.height shouldBe (Hip.height + Chest.height) / 2 +- 1e-9
  }

  test("NeckShoulder is the shoulder joint height") {
    val p = pose(Vec2(0, 0), East)
    NeckShoulder.height shouldBe world(p, BodyAnchors.shoulderLocal(p, Hand.Left)).y +- 1e-9
  }

class ArmPostureSpec extends AnyFunSuite with Matchers:
  import ArmPosture.*

  test("the arm postures are the five starting cases") {
    ArmPosture.values.toList shouldBe List(Under, Over, Frame, Extended, Down)
  }

  test("an arm position combines a posture and a hand plane") {
    val a = ArmPosition(Frame, HandPlane.Chest)
    a.posture shouldBe Frame
    a.plane shouldBe HandPlane.Chest
    a.height shouldBe HandPlane.Chest.height
    a shouldBe ArmPosition(Frame, HandPlane.Chest)
    a should not be ArmPosition(Extended, HandPlane.Chest)
    a.copy(plane = HandPlane.Hip) shouldBe ArmPosition(Frame, HandPlane.Hip)
  }

  test("every posture combines with every plane") {
    val all = for p <- ArmPosture.values; h <- HandPlane.values yield ArmPosition(p, h)
    all.distinct.length shouldBe 5 * 7
  }
