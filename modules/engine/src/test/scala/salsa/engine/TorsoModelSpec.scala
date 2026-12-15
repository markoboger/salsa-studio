package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.Hand

class TorsoModelSpec extends AnyFunSuite with Matchers:
  import TorsoModel.*

  /** The old single capsule's half width factor at height y (TorsoShape: axis 0.18 .. 0.48, caps 0.15 high). */
  private def oldWidthFactor(y: Double): Double =
    val e = if y > TorsoShape.AxisTop then (y - TorsoShape.AxisTop) / TorsoShape.CapRadius else 0.0
    math.sqrt(math.max(0.0, 1 - e * e))

  private def near(a: Vec3, b: Vec3, eps: Double = 1e-9) = (a - b).length shouldBe 0.0 +- eps

  test("the belly is a sphere about head size that sinks slightly into the hip area") {
    BellyRadius shouldBe HeadRadius +- 0.02
    val bottom = BellyCenterY - BellyRadius
    bottom should be < HipTop          // overlaps the hip box
    bottom should be > 0.0             // only slightly: its bottom stays above the pelvis
    (HipTop - bottom) should be <= 0.6 * BellyRadius
    BellyCenterY should be > HipTop    // the centre is above the hips
  }

  test("the upper torso sits on the belly sphere and is shorter than the old torso") {
    UpperBottom should be > BellyCenterY                // above the belly centre ...
    UpperBottom should be < BellyCenterY + BellyRadius  // ... inside the sphere: no gap
    (UpperTop - UpperBottom) should be < 0.7 * (OldTorsoTop - OldTorsoBottom)
    UpperLength should be > 0.0
    UpperCenterY shouldBe ((UpperBottom + UpperTop) / 2) +- 1e-12
  }

  test("the neck lies between the upper torso and the head, and shows between them") {
    NeckBottom should be < UpperTop
    NeckTop should be > HeadY - HeadRadius
    NeckTop should be < HeadY
    (HeadY - HeadRadius) - UpperTop should be > 0.0   // the neck shows between them
    NeckCenterY should (be > UpperTop - 0.05 and be < HeadY)
    NeckRadius should be < HeadRadius / 2
  }

  test("the visible torso top and the shoulder line sit 4-5 cm lower; the arm anchors are unchanged") {
    TorsoDrop shouldBe 0.045
    FormerUpperTop - UpperTop shouldBe TorsoDrop +- 1e-12
    UpperTop should be < ShoulderHeight                  // the torso top is now below the arm chain's shoulder joints
    (FormerUpperTop - ShoulderLineY) should (be >= 0.04 and be <= 0.06) // the shoulder caps' top: 5.5 cm lower than before
    ShoulderLineY should be > UpperTop - 0.02
    // the arm chain and every contact anchor are exactly as before (the holds do not move)
    ShoulderHeight shouldBe ArmProportions.ShoulderHeight
    ArmProportions.ShoulderHeight shouldBe 0.55
    ArmProportions.ShoulderHalfWidth shouldBe 0.20
    BodyAnchors.shoulderOffset(Hand.Left) shouldBe Vec3(0.20, 0.55, 0)
    BodyAnchors.shoulderOffset(Hand.Right) shouldBe Vec3(-0.20, 0.55, 0)
    BodyAnchors.contactOffset(salsa.dsl.BodyPart.Shoulder(Hand.Left)) shouldBe Vec3(0.18, 0.58, 0)
    BodyAnchors.contactOffset(salsa.dsl.BodyPart.ShoulderBlade(Hand.Left)).y shouldBe 0.53
    BodyAnchors.contactOffset(salsa.dsl.BodyPart.Back).y shouldBe 0.45
    BodyAnchors.contactOffset(salsa.dsl.BodyPart.BehindHead) shouldBe Vec3(0, 0.72, -0.11)
  }

  test("the arms stay attached: the deltoid holds the arm root, the shoulder caps bridge to the lower torso top") {
    for sign <- Seq(1.0, -1.0); s <- Seq(TorsoShape.Leader, TorsoShape.Follower) do
      val joint = Vec3(sign * ArmProportions.ShoulderHalfWidth, ArmProportions.ShoulderHeight, 0)
      deltoidSignedDistance(sign, joint) should be < -0.015                  // the joint lies well inside the deltoid
      // the deltoid overlaps the shoulder cap, the cap overlaps the upper torso: one connected surface
      shoulderCap(s, sign).signedDistance(deltoidCenter(sign)) should be < DeltoidRadius
      upperSignedDistance(s, shoulderCap(s, sign).center) should be < 0.0
      visibleSignedDistance(s, joint) should be < 0.0
    // a hand on the shoulder (follower on the leader's shoulder) rests about on the deltoid / cap, at most 1.5 cm above it
    visibleSignedDistance(TorsoShape.Leader, BodyAnchors.contactOffset(salsa.dsl.BodyPart.Shoulder(Hand.Right), TorsoShape.Leader)) should be < 0.015
    // the back contact still lies on the visible back
    for s <- Seq(TorsoShape.Leader, TorsoShape.Follower) do
      math.abs(visibleSignedDistance(s, BodyAnchors.contactOffset(salsa.dsl.BodyPart.Back, s))) should be < 0.002
  }

  test("the collision shape envelopes the visible belly and upper torso (the belly is part of it)") {
    for s <- Seq(TorsoShape.Leader, TorsoShape.Follower) do
      val pose = DancerPose(salsa.dsl.Placement(salsa.dsl.Vec2(0, 0), 0.0), Vec3(0, 1, 0),
        LegPose(Vec3.Zero, Vec3.Zero, Vec3.Zero), LegPose(Vec3.Zero, Vec3.Zero, Vec3.Zero), 0.5)
      def coll(l: Vec3) = s.signedDistance(pose, Vec3.toWorld(pose.placement, pose.pelvis + l))
      val belly = for th <- 0 until 36; ph <- 0 to 18 yield
        val t = th * math.Pi / 18; val f = ph * math.Pi / 18
        Vec3(BellyRadius * math.sin(f) * math.cos(t), BellyCenterY + BellyRadius * math.cos(f), BellyRadius * math.sin(f) * math.sin(t))
      belly.map(coll).foldLeft(-1.0)(math.max) should be <= 1e-9
      val upper = for th <- 0 until 36; k <- 0 to 20 yield
        val y = UpperBottom + (UpperTop - UpperBottom) * k / 20.0; val f = upperWidthFactor(y); val t = th * math.Pi / 18
        Vec3(s.halfWidth * f * math.cos(t), y, s.halfDepth * f * math.sin(t))
      upper.map(coll).foldLeft(-1.0)(math.max) should be <= 0.0005 // within 0.5 mm (the first-order distance estimate)
      coll(Vec3(0, BellyCenterY, BellyRadius)) shouldBe 0.0 +- 1e-9 // the front of the belly is the surface now
  }

  test("the neck is longer and clearly visible between the lower torso top and the head") {
    val visible = (HeadY - HeadRadius) - UpperTop
    visible should be >= 0.05
    visible shouldBe ((HeadY - HeadRadius) - FormerUpperTop + TorsoDrop) +- 1e-12
    NeckLength should be >= (TorsoDrop + 0.06)
  }

  test("the upper torso's shape: rounded ends, scale") {
    upperWidthFactor(UpperCenterY) shouldBe 1.0
    upperWidthFactor(UpperTop) shouldBe 0.0 +- 1e-6
    (UpperLength + 2 * TorsoShape.CapRadius) * UpperScaleY shouldBe (UpperTop - UpperBottom) +- 1e-12
    HeadY shouldBe 0.70 // the head stays where it was
  }

  test("tilt 0 keeps the upper body aligned (upright above the belly centre)") {
    tilted(Vec3(0.1, 0.4, 0.02), 0.0) shouldBe Vec3(0.1, 0.4, 0.02)
    upperCenter().x shouldBe 0.0; upperCenter().z shouldBe 0.0
    neckCenter().z shouldBe 0.0; head().z shouldBe 0.0
    near(head(), Vec3(0, HeadY, 0))
    near(shoulder(1), BodyAnchors.shoulderOffset(Hand.Left))
    near(shoulder(-1), BodyAnchors.shoulderOffset(Hand.Right))
  }

  test("a tilt rotates the upper body around the belly sphere's centre") {
    val t = 0.3
    Seq((upperCenter(), upperCenter(t)), (head(), head(t)), (shoulder(1), shoulder(1, t)), (neckCenter(), neckCenter(t))).foreach { (a, b) =>
      (b - Pivot).length shouldBe (a - Pivot).length +- 1e-12 // same distance from the belly centre
      b.x shouldBe a.x +- 1e-12                                // about the x axis
    }
    head(t).z should be > 0.0          // forward tilt: the head moves forward ...
    head(t).y should be < HeadY        // ... and down
    head(-t).z should be < 0.0         // back tilt: backwards
    near(tilted(Pivot, 0.7), Pivot)    // the pivot itself stays
    math.atan2(head(t).z, head(t).y - BellyCenterY) shouldBe t +- 1e-12
    near(tilted(tilted(Vec3(0.05, 0.5, 0.01), t), -t), Vec3(0.05, 0.5, 0.01))
  }
