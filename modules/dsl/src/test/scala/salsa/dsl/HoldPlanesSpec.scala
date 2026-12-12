package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class HoldPlanesSpec extends AnyFunSuite with Matchers:
  test("holds have no hand planes by default (auto)") {
    Holds().planes shouldBe HandPlanes.Auto
    Holds.Empty.planes.isAuto shouldBe true
    // Open meets all four hands at the Hip plane by default, SieteFollower has its left hand at shoulder height and its
    // right hand at hip level; every other position has none
    Position.values.filterNot(p => p == Position.Open || p == Position.SieteFollower || p == Position.FalseSieteFollower || p == Position.SieteLeader || p == Position.FalseSieteLeader).foreach { p =>
      p.defaults.planes shouldBe HandPlanes.Auto
      p.defaults.plane(Hand.Left) shouldBe None
      p.defaults.plane(Hand.Right) shouldBe None
    }
    Position.Open.defaults.planes shouldBe HandPlanes(Some(HandPlane.Hip), Some(HandPlane.Hip))
    Position.SieteFollower.defaults.planes shouldBe HandPlanes(Some(HandPlane.NeckShoulder), Some(HandPlane.Hip))
    Position.FalseSieteFollower.defaults.planes shouldBe HandPlanes(Some(HandPlane.Hip), Some(HandPlane.NeckShoulder))
    Position.SieteLeader.defaults.planes shouldBe Position.SieteFollower.defaults.planes
    Position.FalseSieteLeader.defaults.planes shouldBe Position.FalseSieteFollower.defaults.planes
  }

  test("a hold can carry a plane for the left and for the right hand independently") {
    val h = Position.Closed.defaults
      .withPlane(Hand.Left, Some(HandPlane.Chest))
      .withPlane(Hand.Right, Some(HandPlane.Halo))
    h.plane(Hand.Left) shouldBe Some(HandPlane.Chest)
    h.plane(Hand.Right) shouldBe Some(HandPlane.Halo)
    h.planes shouldBe HandPlanes(Some(HandPlane.Chest), Some(HandPlane.Halo))
    h.withPlane(Hand.Left, None).planes shouldBe HandPlanes(None, Some(HandPlane.Halo))
  }

  test("setting planes leaves the other hold data unchanged") {
    Position.values.foreach { p =>
      val d = p.defaults
      val h = d.copy(planes = HandPlanes(Some(HandPlane.Hip), Some(HandPlane.TopShelf)))
      h.copy(planes = d.planes) shouldBe d
      h.handholds shouldBe d.handholds
      h.contacts shouldBe d.contacts
      h.hands shouldBe d.hands
    }
  }

  test("HandPlanes indexes and updates by hand") {
    val hp = HandPlanes.Auto.updated(Hand.Right, Some(HandPlane.SolarPlexus))
    hp(Hand.Right) shouldBe Some(HandPlane.SolarPlexus)
    hp(Hand.Left) shouldBe None
    hp.isAuto shouldBe false
  }

  test("there are seven hand-plane names, declared from top to bottom") {
    HandPlane.values.map(_.toString).toList shouldBe
      List("TopShelf", "Halo", "NeckShoulder", "ShoulderBlade", "Chest", "SolarPlexus", "Hip")
  }
