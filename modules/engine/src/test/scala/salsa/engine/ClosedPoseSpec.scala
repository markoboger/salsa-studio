package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class ClosedPoseSpec extends AnyFunSuite with Matchers:
  private val slots = Seq(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
  private val scene = StaticPose.of(Position.Closed)
  private val l     = scene.leader
  private val f     = scene.follower

  private def world(p: DancerPose, v: Vec3): Vec3 = Vec3.toWorld(p.placement, v)
  private def arms(p: DancerPose) = List(p.leftArm, p.rightArm)

  /** Angle of the upper arm (shoulder to elbow) to the horizontal, in degrees. */
  private def upperArmAngle(p: DancerPose, a: ArmPose): Double =
    val d = world(p, a.elbow) - world(p, a.shoulder)
    math.toDegrees(math.atan2(math.abs(d.y), math.hypot(d.x, d.z)))

  private val embrace = Set[Contact](
    L.left on F.rightShoulderBlade, L.right on F.leftShoulderBlade,
    F.left on L.rightShoulder, F.right on L.leftShoulder)

  test("spacing: the centres are 0.30 m apart along the slot, so the upper bodies almost touch") {
    val lp = Position.Closed.placement(Dancer.Leader).anchor
    val fp = Position.Closed.placement(Dancer.Follower).anchor
    fp.x - lp.x shouldBe 0.30 +- 1e-9
    (fp.x - lp.x) should (be >= 0.25 and be <= 0.35)
    fp.z shouldBe lp.z // placement anchors aligned; the torsos are shifted separately
  }

  test("legs: the follower's feet are offset 0.10 m to the leader's right, her right foot between his feet") {
    Position.Closed.ClosedLegOffset shouldBe 0.10
    Position.Closed.footOffset(Dancer.Follower) shouldBe Vec2(0.10, 0)
    Position.Closed.footOffset(Dancer.Leader) shouldBe Vec2.Zero
    // dancer-local x is the follower's left, which is the leader's right
    f.leftLeg.ankle.x shouldBe (Position.Closed.ClosedLegOffset + Timeline.HalfStance) +- 1e-9
    f.rightLeg.ankle.x shouldBe (Position.Closed.ClosedLegOffset - Timeline.HalfStance) +- 1e-9
    math.abs(Position.Closed.ClosedLegOffset) should be < Timeline.HalfStance
  }

  test("the offset is in the timeline too, on every beat") {
    val t = Timeline.compileOrThrow(figure("basic", Position.Closed)(slots*))
    t.frames.foreach { fr =>
      fr.follower.left.x shouldBe (Timeline.HalfStance + 0.10) +- 1e-9
      fr.leader.left.x shouldBe Timeline.HalfStance +- 1e-9
    }
  }

  test("other positions have no foot offset") {
    // Cuddle shifts the feet towards the yellow line (CuddlePoseSpec); Sweetheart has exactly Cuddle's feet (SweetheartPoseSpec)
    Position.values.filterNot(p => p == Position.Closed || p == Position.HalfOpen || p == Position.Cuddle || p == Position.Sweetheart).foreach { p =>
      p.footOffset(Dancer.Leader) shouldBe Vec2.Zero
      p.footOffset(Dancer.Follower) shouldBe Vec2.Zero
    }
  }

  test("Closed defaults: symmetric shoulder contacts, no hand-to-hand hold, leader's arms under") {
    Position.Closed.handholds shouldBe Set.empty
    Position.Closed.contacts shouldBe embrace
    Position.Closed.armStack shouldBe Some(ArmStack.LeaderArmsUnder)
    Position.Closed.highArms shouldBe true
    Position.values.filterNot(p => p == Position.Closed || p == Position.HalfOpen).foreach { p =>
      p.armStack shouldBe None
      p.highArms shouldBe false
    }
  }

  test("layering: both leader arms are under, both follower arms are over") {
    arms(l).flatten.foreach(_.layer shouldBe Some(Layer.Under))
    arms(f).flatten.foreach(_.layer shouldBe Some(Layer.Over))
    arms(l).flatten.size shouldBe 2
    arms(f).flatten.size shouldBe 2
  }

  test("other positions' arms have no embrace layer") {
    val s = StaticPose.of(Position.Open)
    List(s.leader, s.follower).flatMap(arms).flatten.foreach(_.layer shouldBe None)
  }

  test("all four arms reach their targets in the static Closed pose: no TooFar") {
    List(l, f).flatMap(arms).flatten.foreach { a =>
      a.status shouldBe IKStatus.Reached
      a.reachable shouldBe true
    }
  }

  test("all four arms reach on every beat of the basic in Closed") {
    val player = TimelinePlayer(Timeline.compileOrThrow(figure("basic", Position.Closed)(slots*)))
    (0 until 16).map(_ * 0.5).foreach { beat =>
      val s = player.poseAt(beat)
      withClue(s"beat ${beat}: ") {
        List(s.leader, s.follower).flatMap(arms).flatten.map(_.status) shouldBe List.fill(4)(IKStatus.Reached)
      }
    }
  }

  test("all four upper arms are nearly horizontal (within 15 degrees)") {
    List(l, f).foreach { p =>
      arms(p).flatten.foreach { a =>
        withClue(s"angle ${upperArmAngle(p, a)}: ") { upperArmAngle(p, a) should be <= 15.0 }
      }
    }
  }

  test("the leader's hands rest on the follower's shoulder blades, on both sides, slightly below shoulder height") {
    List((l.leftArm.get, Hand.Right), (l.rightArm.get, Hand.Left)).foreach { case (arm, side) =>
      val blade = BodyAnchors.world(f, BodyPart.ShoulderBlade(side), high = true, TorsoShape.Follower)
      world(l, arm.hand).distance(blade - Vec3(0, HoldSolver.LeaderHandLowering, 0)) should be < 1e-9
      blade.y - world(l, arm.hand).y shouldBe ArmProportions.ArmThickness / 2 +- 1e-9
      val shoulder = BodyAnchors.shoulderWorld(f, side)
      blade.y should be < shoulder.y
      shoulder.y - blade.y should be < 0.06
      // on her upper back: behind her centre, further from the leader than her shoulder
      blade.x should be > f.placement.anchor.x
    }
  }

  test("the follower's hands rest just above the leader's shoulders") {
    List((f.leftArm.get, Hand.Right), (f.rightArm.get, Hand.Left)).foreach { case (arm, hisSide) =>
      val shoulder = BodyAnchors.shoulderWorld(l, hisSide)
      (world(f, arm.hand).y - shoulder.y) shouldBe (0.03 + BodyAnchors.FollowerHandAboveShoulder) +- 1e-9
    }
  }

  /** The torso shift breaks the left/right mirror within one dancer: the arms of one dancer are no longer mirror
    * images of each other. What remains is checked: the two leader hands are at the same height and the same
    * distance behind the follower, and likewise the follower's hands, i.e. the targets stay symmetric in height
    * and depth. Tolerance 1e-6.
    */
  test("the Closed arm targets stay symmetric in height and depth (left/right mirror is broken by the torso shift)") {
    def hw(p: DancerPose, a: ArmPose) = world(p, a.hand)
    val lh = List(l.leftArm.get, l.rightArm.get).map(hw(l, _))
    val fh = List(f.leftArm.get, f.rightArm.get).map(hw(f, _))
    lh(0).y shouldBe lh(1).y +- 1e-6
    lh(0).x shouldBe lh(1).x +- 1e-6
    fh(0).y shouldBe fh(1).y +- 1e-6
    fh(0).x shouldBe fh(1).x +- 1e-6
  }

  test("the symmetry also holds while the basic is danced, apart from the natural weight shift") {
    val player = TimelinePlayer(Timeline.compileOrThrow(figure("basic", Position.Closed)(slots*)))
    (0 until 16).map(_ * 0.5).foreach { beat =>
      val s = player.poseAt(beat)
      val a = world(s.leader, s.leader.leftArm.get.hand)
      val b = world(s.leader, s.leader.rightArm.get.hand)
      withClue(s"beat ${beat}: ") {
        a.y shouldBe b.y +- 1e-6
        a.x shouldBe b.x +- 1e-6
      }
    }
  }

  private def shoes(p: DancerPose) = List(p.leftLeg, p.rightLeg).map(CoupleShift.shoe(p, _))

  test("the shoes of the two dancers do not intersect, with a small gap") {
    val gaps = for
      a <- shoes(l)
      b <- shoes(f)
    yield
      val gapX = math.max(a.minX - b.maxX, b.minX - a.maxX)
      val gapZ = math.max(a.minZ - b.maxZ, b.minZ - a.maxZ)
      math.max(gapX, gapZ)
    gaps.foreach(g => withClue(s"gap ${g}: ") { g should be > 0.005 })
    gaps.min shouldBe 0.01 +- 1e-9
  }

  test("the follower's right foot lies between the leader's feet laterally, but not centred") {
    val ls = shoes(l).sortBy(_.minZ)
    val fs = shoes(f).sortBy(_.minZ)
    val (hisLeft, hisRight) = (ls.head, ls.last)
    val herRight = fs.head
    val centre = (herRight.minZ + herRight.maxZ) / 2
    centre should be > hisLeft.maxZ
    centre should be < hisRight.minZ
    herRight.minZ - hisLeft.maxZ shouldBe 0.01 +- 1e-9
    val gapMiddle = (hisLeft.maxZ + hisRight.minZ) / 2
    centre should be < gapMiddle - 0.005
  }

  test("the torso offsets are equal and opposite, each dancer to their own left") {
    Position.Closed.ClosedTorsoShift shouldBe 0.05
    l.pelvis.x shouldBe 0.05 +- 1e-9
    f.pelvis.x shouldBe 0.05 +- 1e-9
    world(l, l.pelvis).z shouldBe -0.05 + CoupleShift.closedZ +- 1e-9
    world(f, f.pelvis).z shouldBe 0.05 + CoupleShift.closedZ +- 1e-9
    (world(l, l.pelvis).z - CoupleShift.closedZ) shouldBe -(world(f, f.pelvis).z - CoupleShift.closedZ) +- 1e-9
  }

  test("the yellow slot line (world z = 0) has exactly two feet on each side, balanced between the two middle feet") {
    def ankle(p: DancerPose, leg: LegPose) = Vec3.toWorld(p.placement, leg.ankle).z
    val leaderLeft    = ankle(l, l.leftLeg)
    val followerRight = ankle(f, f.rightLeg)
    val all = List(ankle(l, l.leftLeg), ankle(l, l.rightLeg), ankle(f, f.leftLeg), ankle(f, f.rightLeg))
    all.count(_ < 0) shouldBe 2
    all.count(_ > 0) shouldBe 2
    // the two feet nearest the line are equidistant from it
    val below = all.filter(_ < 0).max
    val above = all.filter(_ > 0).min
    -below shouldBe above +- 1e-9
    // both dancers moved by the same offset
    l.placement.anchor.z shouldBe CoupleShift.closedZ +- 1e-9
    f.placement.anchor.z shouldBe CoupleShift.closedZ +- 1e-9
    CoupleShift.closedZ shouldBe -0.05 +- 1e-9
    info(s"leader left ankle z ${leaderLeft}, follower right ankle z ${followerRight}")
  }

  test("upper arms are turned inward by 3 degrees from the outward pose, elbows stay near the earlier distances") {
    ArmSolver.ClosedInwardSwingDeg shouldBe 3.0
    List(l, f).foreach { p =>
      arms(p).flatten.foreach { a =>
        val lateral = math.abs(a.elbow.x - p.pelvis.x)
        withClue(s"elbow lateral distance ${lateral}: ") { lateral should (be > 0.25 and be < 0.50) }
      }
    }
  }

  test("upper-arm segments of leader and follower do not come closer than 3 cm") {
    def segDist(p1: Vec3, q1: Vec3, p2: Vec3, q2: Vec3): Double =
      val n = 40
      (for
        i <- 0 to n
        j <- 0 to n
      yield p1.lerp(q1, i.toDouble / n).distance(p2.lerp(q2, j.toDouble / n))).min
    val la = arms(l).flatten.map(a => (world(l, a.shoulder), world(l, a.elbow)))
    val fa = arms(f).flatten.map(a => (world(f, a.shoulder), world(f, a.elbow)))
    for
      (a, ia) <- la.zipWithIndex
      (b, ib) <- fa.zipWithIndex
    do
      val d = segDist(a._1, a._2, b._1, b._2)
      withClue(s"leader arm ${ia} vs follower arm ${ib}: ${d}: ") { d should be > 0.03 }
  }

  test("the leader's hands are still on the outer part of her shoulder blades") {
    BodyAnchors.contactOffset(BodyPart.ShoulderBlade(Hand.Left)).x shouldBe 0.13 +- 1e-9
    List((l.leftArm.get, Hand.Right), (l.rightArm.get, Hand.Left)).foreach { case (arm, side) =>
      world(l, arm.hand).distance(BodyAnchors.world(f, BodyPart.ShoulderBlade(side), high = true, TorsoShape.Follower) - Vec3(0, ArmProportions.ArmThickness / 2, 0)) should be < 0.01
    }
  }
