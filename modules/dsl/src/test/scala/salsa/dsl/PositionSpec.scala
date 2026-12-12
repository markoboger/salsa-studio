package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class PositionSpec extends AnyFunSuite with Matchers:
  import Position.*

  private val slots = Seq(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)

  test("positions are listed in the declared order") {
    Position.values.toList shouldBe List(
      Closed, HalfOpen, Open, Cuddle, Sweetheart, ShadowFollower, ShadowLeader,
      SieteFollower, FalseSieteFollower, SieteLeader, FalseSieteLeader)
  }

  test("every position places leader and follower on different spots") {
    Position.values.foreach { p =>
      p.placement(Dancer.Leader).anchor should not be p.placement(Dancer.Follower).anchor
    }
  }

  test("positions where both dancers face the same way are Parallel, all others Mirror") {
    val sameWay = Set(Cuddle, Sweetheart, ShadowFollower, ShadowLeader)
    Position.values.foreach { p =>
      p.followerRule shouldBe (if sameWay(p) then FollowerRule.Parallel else FollowerRule.Mirror)
      val facingSame = p.placement(Dancer.Leader).yaw == p.placement(Dancer.Follower).yaw
      facingSame shouldBe sameWay(p)
    }
  }

  test("handholds of every position") {
    Closed.handholds shouldBe Set.empty[HandHold]
    HalfOpen.handholds shouldBe Set(HandHold.LeftRight)
    Open.handholds shouldBe Set(HandHold.BothHands)
    Cuddle.handholds shouldBe Set(HandHold.BothHands)
    // Sweetheart: both hand pairs touch laterally (his right with her right, his left with her left)
    Sweetheart.handholds shouldBe Set(HandHold.LeftLeft, HandHold.RightRight)
    // Shadow Follower: same-side pairs (his right with her right, his left with her left); Shadow Leader the same with the roles swapped
    ShadowFollower.handholds shouldBe Set(HandHold.LeftLeft, HandHold.RightRight)
    ShadowLeader.handholds shouldBe Set(HandHold.LeftLeft, HandHold.RightRight)
    SieteFollower.handholds shouldBe Set(HandHold.BothHands)
    HalfOpen.handholds shouldBe Set(HandHold(Hand.Left, Hand.Right))
  }

  test("Closed: left hand holds her right, right hand on her back, her left hand on his right shoulder") {
    // symmetric closed embrace: contacts only, his hands on her shoulder blades, her hands on his shoulders
    val embrace = Set[Contact](
      L.left on F.rightShoulderBlade, L.right on F.leftShoulderBlade,
      F.left on L.rightShoulder, F.right on L.leftShoulder)
    Closed.handholds shouldBe Set.empty
    Closed.contacts shouldBe embrace
    Closed.requiredHolds shouldBe Set.empty
    Closed.defaults shouldBe Holds(Set.empty, embrace, None, Some(ArmStack.LeaderArmsUnder))
  }

  test("only the other positions have no contacts and only the same-way two-hand positions cross") {
    Position.values.filterNot(p => p == Closed || p == HalfOpen).foreach(_.contacts shouldBe Set.empty)
    Position.values.foreach { p =>
      p.crossingOrder.isDefined shouldBe (p == Cuddle)
      p.requiredHolds.foreach(r => p.handholds.exists(_.covers(r)) shouldBe true)
    }
  }

  test("every position's default holds are valid, with a crossing order wherever arms cross") {
    Position.values.foreach { p =>
      Validation.validate(figure("check " + p, p)(slots*)) shouldBe empty
    }
  }

  test("Open stands further apart than HalfOpen and Closed") {
    val gap = (p: Position) => p.placement(Dancer.Follower).anchor.x - p.placement(Dancer.Leader).anchor.x
    gap(Open) should be > gap(Closed)
    gap(Open) should be > gap(HalfOpen)
  }

  test("Cuddle: side by side across the yellow line (z = 0), the follower on the leader's right, both facing east") {
    val l = Cuddle.placement(Dancer.Leader)
    val f = Cuddle.placement(Dancer.Follower)
    l.yaw shouldBe f.yaw
    l.yaw shouldBe math.Pi / 2
    // the follower stands half a foot ahead of the leader (+x, the facing direction)
    (f.anchor.x - l.anchor.x) shouldBe Position.CuddleFollowerAhead +- 1e-12
    // facing east, the leader's right is +z
    l.anchor.z shouldBe -Position.CuddleHalfSpacing
    f.anchor.z shouldBe Position.CuddleHalfSpacing
    (f.anchor.z - l.anchor.z) shouldBe Position.CuddleTorsoDistance +- 1e-12
  }

  test("Sweetheart: the follower stands beside the leader on his right, both facing the same way, exactly as in Cuddle") {
    val l = Sweetheart.placement(Dancer.Leader)
    val f = Sweetheart.placement(Dancer.Follower)
    l.yaw shouldBe f.yaw
    // facing east, the leader's right is +z
    f.anchor.z should be > l.anchor.z
    // the bodies and feet are Cuddle's
    l shouldBe Cuddle.placement(Dancer.Leader)
    f shouldBe Cuddle.placement(Dancer.Follower)
    Dancer.values.foreach(d => Sweetheart.footOffset(d) shouldBe Cuddle.footOffset(d))
  }

  test("ShadowFollower has the follower in front, ShadowLeader the leader; both face east") {
    val (lf, ff) = (ShadowFollower.placement(Dancer.Leader), ShadowFollower.placement(Dancer.Follower))
    val (ll, fl) = (ShadowLeader.placement(Dancer.Leader), ShadowLeader.placement(Dancer.Follower))
    ff.anchor.x should be > lf.anchor.x
    ll.anchor.x should be > fl.anchor.x
    List(lf, ff, ll, fl).foreach(_.yaw shouldBe math.Pi / 2)
    // one directly behind the other
    ff.anchor.z shouldBe lf.anchor.z
    ll.anchor.z shouldBe fl.anchor.z
  }

  test("SieteFollower is Open shifted: both dancers 0.2225 m to their own left, the leader 0.30 m forward; the old offset-facing Siete positions are gone") {
    SieteFollower.placement(Dancer.Leader).anchor shouldBe Vec2(0.12, -0.2225)
    SieteFollower.placement(Dancer.Follower).anchor shouldBe Vec2(0.42, 0.2225)
    Position.values.map(_.toString).toList should contain ("SieteLeader") // role-swapped variant (2026-12-12 18:18)
    // FalseSieteFollower (2026-12-12 18:10) is the new mirror-image position, not the removed offset-facing concept
    Position.values.map(_.toString).filter(_.startsWith("FalseSiete")).toList shouldBe List("FalseSieteFollower", "FalseSieteLeader")
  }
