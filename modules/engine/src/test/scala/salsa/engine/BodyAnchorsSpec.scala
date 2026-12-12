package salsa.engine

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import salsa.dsl.*

object TestPoses:
  val East: Double = math.Pi / 2
  val West: Double = -math.Pi / 2

  /** A dancer standing with feet together, weight centred: pelvis over the placement anchor. */
  def pose(anchor: Vec2, yaw: Double): DancerPose =
    SimpleBodySolver().solve(FootPose(Placement(anchor, yaw), Vec3(0.11, 0, 0), Vec3(-0.11, 0, 0), 0.5))

class BodyAnchorsSpec extends AnyFunSuite with Matchers with ScalaCheckPropertyChecks:
  import TestPoses.*

  test("the pelvis of a centred dancer is straight above the anchor") {
    val p = pose(Vec2(1, 2), East)
    p.pelvis.x shouldBe 0.0 +- 1e-9
    p.pelvis.z shouldBe 0.0 +- 1e-9
    p.pelvis.y shouldBe 0.95 +- 1e-9
  }

  test("facing east (yaw pi/2): the back is to the west, the left side to the north (-z)") {
    val p    = pose(Vec2(1, 0), East)
    val back = BodyAnchors.world(p, BodyPart.Back)
    back.x shouldBe (1 - TorsoShape.Leader.halfDepth) +- 1e-9 // the back surface of the oval torso (was 0.15, the round torso)
    back.z shouldBe 0.0 +- 1e-9
    back.y shouldBe (0.95 + 0.45) +- 1e-9
    val ls = BodyAnchors.shoulderWorld(p, Hand.Left)
    ls.x shouldBe 1.0 +- 1e-9
    ls.z shouldBe -0.2 +- 1e-9
    ls.y shouldBe (0.95 + 0.55) +- 1e-9
    BodyAnchors.shoulderWorld(p, Hand.Right).z shouldBe 0.2 +- 1e-9
  }

  test("facing west (yaw -pi/2): the back is to the east, the left side to the south (+z)") {
    val p    = pose(Vec2(0.4, 0), West)
    val back = BodyAnchors.world(p, BodyPart.Back)
    back.x shouldBe (0.4 + TorsoShape.Leader.halfDepth) +- 1e-9
    BodyAnchors.world(p, BodyPart.Waist(Hand.Left)).z shouldBe 0.15 +- 1e-9
    BodyAnchors.world(p, BodyPart.Shoulder(Hand.Right)).z shouldBe -0.18 +- 1e-9
  }

  test("behind the head is behind and above the shoulders") {
    val p  = pose(Vec2(0, 0), 0.0) // yaw 0 faces +z
    val bh = BodyAnchors.world(p, BodyPart.BehindHead)
    bh.z should be < 0.0
    bh.x shouldBe 0.0 +- 1e-9
    bh.y should be > BodyAnchors.shoulderWorld(p, Hand.Left).y
  }

  test("left and right contact points mirror each other across the body centre line") {
    List[Side => BodyPart](BodyPart.Shoulder(_), BodyPart.Waist(_)).foreach { mk =>
      val l = BodyAnchors.contactOffset(mk(Hand.Left))
      val r = BodyAnchors.contactOffset(mk(Hand.Right))
      l.x shouldBe -r.x +- 1e-12
      l.y shouldBe r.y
      l.z shouldBe r.z
    }
  }


  test("every contact point is on the body: within arm span of the shoulders and above the knees") {
    val p = pose(Vec2.Zero, 0)
    List(BodyPart.Back, BodyPart.Shoulder(Hand.Left), BodyPart.Waist(Hand.Right), BodyPart.BehindHead).foreach { part =>
      val w = BodyAnchors.world(p, part)
      w.y should (be > 0.9 and be < 1.8)
      math.hypot(w.x, w.z) should be < 0.25
    }
  }

  test("toLocal inverts toWorld for any placement") {
    val c = Gen.choose(-3.0, 3.0)
    forAll(c, c, c, c, c, c) { (ax, az, yaw, x, y, z) =>
      val pl = Placement(Vec2(ax, az), yaw)
      val v  = Vec3(x, y, z)
      Vec3.toLocal(pl, Vec3.toWorld(pl, v)).distance(v) should be < 1e-9
    }
  }

  test("rotating the placement rotates anchors around the dancer's anchor") {
    val a = BodyAnchors.world(pose(Vec2(1, 1), 0.0), BodyPart.Back)
    val b = BodyAnchors.world(pose(Vec2(1, 1), math.Pi), BodyPart.Back)
    (a.x - 1) shouldBe -(b.x - 1) +- 1e-9
    (a.z - 1) shouldBe -(b.z - 1) +- 1e-9
    a.y shouldBe b.y +- 1e-12
  }
