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
    UpperTop should be > ShoulderHeight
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

  test("the shoulder joints stay where they were (all hand holds unchanged) and are covered by the upper torso's broad top") {
    ShoulderHeight shouldBe ArmProportions.ShoulderHeight
    ShoulderHeight shouldBe 0.55
    UpperTop should be > ShoulderHeight
    UpperTop should be < OldTorsoTop - 0.04 // the shoulder line is lower than the old torso's top ...
    for s <- Seq(TorsoShape.Leader, TorsoShape.Follower) do // ... and still broad where the arms hang (the upper arm capsule touches it)
      s.halfWidth * upperWidthFactor(ShoulderHeight) should be >= s.halfWidth * oldWidthFactor(ShoulderHeight)
    upperWidthFactor(UpperCenterY) shouldBe 1.0
    upperWidthFactor(UpperTop) shouldBe 0.0 +- 1e-9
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
