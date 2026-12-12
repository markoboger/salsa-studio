package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class HalfOpenPoseSpec extends AnyFunSuite with Matchers:
  val h = StaticPose.of(Position.HalfOpen)
  val c = StaticPose.of(Position.Closed)
  val hl = h.leader; val hf = h.follower
  def world(p: DancerPose, v: Vec3) = Vec3.toWorld(p.placement, v)
  val Cell = FloorGrid.FootLength
  val Eps  = 1e-9

  private def shoes(p: DancerPose) = List(p.leftLeg, p.rightLeg).map(CoupleShift.shoe(p, _))
  /** Angle of a segment a -> b above the horizontal, in degrees (negative = down). */
  private def angle(a: Vec3, b: Vec3): Double =
    val d = b - a
    math.toDegrees(math.atan2(d.y, math.hypot(d.x, d.z)))

  test("Closed is unchanged: anchors 0.15 m from the centre, centre distance 0.30 m") {
    c.leader.placement.anchor.x shouldBe -0.15 +- Eps
    c.follower.placement.anchor.x shouldBe 0.15 +- Eps
  }

  test("HalfOpen keeps Closed's feet, torso shift and couple shift, but stands further apart") {
    List(Dancer.Leader, Dancer.Follower).foreach { d =>
      Position.HalfOpen.footOffset(d) shouldBe Position.Closed.footOffset(d)
      Position.HalfOpen.torsoShift(d) shouldBe Position.Closed.torsoShift(d)
      Position.HalfOpen.placement(d).yaw shouldBe Position.Closed.placement(d).yaw
    }
    CoupleShift.offset(Position.HalfOpen) shouldBe CoupleShift.offset(Position.Closed)
    hl.placement.anchor.z shouldBe c.leader.placement.anchor.z +- Eps
    hf.placement.anchor.z shouldBe c.follower.placement.anchor.z +- Eps
    hl.pelvis shouldBe c.leader.pelvis
    hf.pelvis shouldBe c.follower.pelvis
    List((hl.leftLeg, c.leader.leftLeg), (hl.rightLeg, c.leader.rightLeg), (hf.leftLeg, c.follower.leftLeg), (hf.rightLeg, c.follower.rightLeg))
      .foreach((a, b) => a shouldBe b)
    (hf.placement.anchor.x - hl.placement.anchor.x) shouldBe 0.36 +- Eps
  }

  test("the yellow line (z = 0) still has two feet on each side in HalfOpen") {
    val zs = List(hl, hf).flatMap(p => List(p.leftLeg, p.rightLeg).map(g => world(p, g.ankle).z))
    zs.count(_ < 0) shouldBe 2
    zs.count(_ > 0) shouldBe 2
    -zs.filter(_ < 0).max shouldBe zs.filter(_ > 0).min +- Eps
  }

  test("each dancer's shoes sit inside their own 24 cm grid cells: no shoe crosses a grid line, no cell is shared") {
    FloorGrid.default.divisions % 2 shouldBe 0
    FloorGrid.default.cellSize shouldBe Cell +- Eps
    def cells(p: DancerPose): Set[(Int, Int)] = shoes(p).map { s =>
      val ix = math.floor((s.minX + Eps) / Cell).toInt
      val iz = math.floor((s.minZ + Eps) / Cell).toInt
      s.maxX should be <= (ix + 1) * Cell + Eps
      s.maxZ should be <= (iz + 1) * Cell + Eps
      s.minX should be >= ix * Cell - Eps
      s.minZ should be >= iz * Cell - Eps
      (ix, iz)
    }.toSet
    val lc = cells(hl)
    val fc = cells(hf)
    lc.intersect(fc) shouldBe empty
    lc.map(_._1) shouldBe Set(-1)
    fc.map(_._1) shouldBe Set(0)
    shoes(hl).foreach { s => s.minX shouldBe -Cell +- Eps; s.maxX shouldBe 0.0 +- Eps }
    shoes(hf).foreach { s => s.minX shouldBe 0.0 +- Eps; s.maxX shouldBe Cell +- Eps }
    Position.HalfOpen.HalfOpenHalfSpacing shouldBe CoupleShift.ToeZ +- Eps
  }

  test("HalfOpen holds: LeftRight hand hold, plus the two Closed contacts on the other side") {
    Position.HalfOpen.handholds shouldBe Set(HandHold.LeftRight)
    Position.HalfOpen.requiredHolds shouldBe Set(HandHold.LeftRight)
    Position.HalfOpen.contacts shouldBe Set[Contact](L.right on F.leftShoulderBlade, F.left on L.rightShoulder)
    Position.HalfOpen.contacts.subsetOf(Position.Closed.contacts) shouldBe true
    Position.HalfOpen.armStack shouldBe Position.Closed.armStack
  }

  test("no arm is TooFar in HalfOpen") {
    List(hl.leftArm, hl.rightArm, hf.leftArm, hf.rightArm).foreach { a =>
      a should not be None
      a.get.status shouldBe IKStatus.Reached
    }
  }

  test("the leader's right hand stays on the follower's shoulder blade, at 143.5 cm") {
    val hand  = world(hl, hl.rightArm.get.hand)
    val blade = BodyAnchors.world(hf, BodyPart.ShoulderBlade(Hand.Left), high = true, TorsoShape.Follower)
    hand.y shouldBe HandPlaneHeights.heightOf(HandPlane.ShoulderBlade) +- Eps
    hand.y shouldBe 1.435 +- Eps
    hand.distance(blade - Vec3(0, HoldSolver.LeaderHandLowering, 0)) should be < Eps
  }

  test("the follower's left hand stays on the leader's right shoulder, at 156 cm") {
    val hand = world(hf, hf.leftArm.get.hand)
    val sh   = BodyAnchors.world(hl, BodyPart.Shoulder(Hand.Right), high = true)
    hand.distance(sh + Vec3(0, BodyAnchors.FollowerHandAboveShoulder, 0)) should be < Eps
    hand.y shouldBe 1.56 +- Eps
  }

  test("the joined hands (leader left, follower right) touch at shoulder height 156 cm, gap 0") {
    val lh = world(hl, hl.leftArm.get.hand)
    val fh = world(hf, hf.rightArm.get.hand)
    val shoulderHand = world(hf, hf.leftArm.get.hand)
    lh.distance(fh) should be < 1e-6
    lh.y shouldBe shoulderHand.y +- Eps
    lh.y shouldBe 1.56 +- Eps
    HoldSolver.RelaxedHoldHeight shouldBe shoulderHand.y +- Eps
    lh.x shouldBe 0.0 +- 1e-6
    lh.z shouldBe -0.25 +- 1e-6
    world(hl, RenderedArm.handEnd(hl.leftArm.get)).distance(world(hf, RenderedArm.handEnd(hf.rightArm.get))) should be < 0.02
    info("joined hands " + lh)
  }

  private def le = world(hl, hl.leftArm.get.elbow)
  private def fe = world(hf, hf.rightArm.get.elbow)

  test("joined side: both elbows stay as low as before (about 133.3 / 129.3 cm), below the joined hands, outward") {
    le.y should be <= 1.333 + 1e-6
    fe.y should be <= 1.315
    val hand = world(hl, hl.leftArm.get.hand)
    le.y should be < hand.y
    fe.y should be < hand.y
    le.z should be < hand.z - 0.05
    fe.z should be < hand.z - 0.05
    info("joined-side elbows " + le + " " + fe)
  }

  test("joined side: the elbows do not overlap and keep bone lengths") {
    le.distance(fe) - ArmProportions.ArmThickness should be > 0.0
    List((hl, hl.leftArm.get), (hf, hf.rightArm.get)).foreach { (p, a) =>
      world(p, a.elbow).distance(world(p, a.hand)) shouldBe ArmProportions.ElbowToHand +- 1e-6
      world(p, a.shoulder).distance(world(p, a.elbow)) shouldBe ArmProportions.UpperArm +- 1e-6
    }
    info("elbow centre distance " + le.distance(fe) + ", surface gap " + (le.distance(fe) - ArmProportions.ArmThickness))
  }

  test("joined side: the upper arms slope down and out, the forearms rise to the joined hands") {
    List((hl, hl.leftArm.get), (hf, hf.rightArm.get)).foreach { (p, a) =>
      val ua = angle(world(p, a.shoulder), world(p, a.elbow))
      val fa = angle(world(p, a.elbow), world(p, a.hand))
      ua should be < -15.0
      fa should be > 0.0
      info("upper arm " + ua + ", forearm " + fa)
    }
  }
