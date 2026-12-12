package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class DancerVisibilitySpec extends AnyFunSuite with Matchers:
  import DancerVisibility.*

  test("the toggle offers Both, Leader and Follower, in that order; Both is the default") {
    DancerVisibility.values.toList shouldBe List(Both, LeaderOnly, FollowerOnly)
    DancerVisibility.Default shouldBe Both
  }

  test("each choice shows exactly the mannequins it names") {
    Both.shows(Dancer.Leader) shouldBe true
    Both.shows(Dancer.Follower) shouldBe true
    LeaderOnly.shows(Dancer.Leader) shouldBe true
    LeaderOnly.shows(Dancer.Follower) shouldBe false
    FollowerOnly.shows(Dancer.Leader) shouldBe false
    FollowerOnly.shows(Dancer.Follower) shouldBe true
  }

  test("labels and parsing") {
    DancerVisibility.values.map(_.label).toList shouldBe List("Both", "Leader", "Follower")
    LeaderOnly.label shouldBe "Leader"
    DancerVisibility.values.foreach(v => parse(v.toString) shouldBe Some(v))
    parse("Nobody") shouldBe None
  }

  test("visibility and hand planes survive the sessionStorage round trip") {
    val s = PlaybackState.Default.copy(
      visibility = FollowerOnly, planes = HandPlanes(Some(HandPlane.Chest), Some(HandPlane.Hip)))
    PlaybackState.decode(PlaybackState.encode(s)) shouldBe Some(s)
    val l = PlaybackState.Default.copy(planes = HandPlanes(Some(HandPlane.Halo), None))
    PlaybackState.decode(PlaybackState.encode(l)) shouldBe Some(l)
  }

  test("defaults are not written, old states decode to Both and auto, unknown names are ignored") {
    val e = PlaybackState.encode(PlaybackState.Default)
    e should not include "vis="
    e should not include "pl="
    val old = PlaybackState.decode("v1;bpm=180;beat=1;timing=On1;pos=Closed").get
    old.visibility shouldBe Both
    old.planes shouldBe HandPlanes.Auto
    val bad = PlaybackState.decode("v1;bpm=180;beat=1;timing=On1;vis=Nobody;pl=Nowhere;pr=Chest").get
    bad.visibility shouldBe Both
    bad.planes shouldBe HandPlanes(None, Some(HandPlane.Chest))
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1;pl=ShoulderBlade").get.planes.left shouldBe Some(HandPlane.ShoulderBlade)
  }

  test("hand-plane labels show the height in centimetres") {
    HandPlaneHeights.label(HandPlane.Chest) shouldBe "Chest (140.0 cm)"
    HandPlaneHeights.label(HandPlane.ShoulderBlade) shouldBe "ShoulderBlade (143.5 cm)"
    HandPlaneHeights.label(HandPlane.Hip) shouldBe "Hip (105.0 cm)"
  }

  test("an auto plane selection leaves the solved arms of every position unchanged") {
    Position.values.foreach { p =>
      StaticPose.of(p, HandPlanes.Auto) shouldBe StaticPose.of(p)
    }
  }
