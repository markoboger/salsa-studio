package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{Dancer, Hand}

class ArmEditStoreSpec extends AnyFunSuite with Matchers:
  private val ll = ArmKey(Dancer.Leader, Hand.Left)
  private val fr = ArmKey(Dancer.Follower, Hand.Right)

  test("corrections are stored per figure, arm and beat") {
    val e = ArmEdits.Empty
      .set("BasicStep", ll, 2.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
      .set("BasicStep", fr, 2.0, ArmTarget(elbow = Some(Vec3(0, 0.1, 0))))
      .set("Crossbody Lead", ll, 2.0, ArmTarget(hand = Some(Vec3(0, 0, 0.2))))
    e.at("BasicStep", ll, 2.0).hand shouldBe Some(Vec3(0.1, 0, 0))
    e.at("BasicStep", ll, 2.0).elbow shouldBe None
    e.at("BasicStep", fr, 2.0).elbow shouldBe Some(Vec3(0, 0.1, 0))
    e.at("BasicStep", Dancer.Leader, Hand.Right, 2.0) shouldBe ArmTarget()
    e.at("Crossbody Lead", ll, 2.0).hand shouldBe Some(Vec3(0, 0, 0.2))
    e.at("Other", ll, 2.0) shouldBe ArmTarget()
    e.size shouldBe 3
  }

  test("setting the same beat again replaces the keyframe") {
    val e = ArmEdits.Empty.set("F", ll, 1.0, ArmTarget(hand = Some(Vec3(1, 0, 0)))).set("F", ll, 1.0, ArmTarget(hand = Some(Vec3(2, 0, 0))))
    e.armAt("F", ll).size shouldBe 1
    e.at("F", ll, 1.0).hand shouldBe Some(Vec3(2, 0, 0))
  }

  test("a single keyframe holds through the whole figure") {
    val e = ArmEdits.Empty.set("F", ll, 3.0, ArmTarget(hand = Some(Vec3(0.1, 0.2, 0.3))))
    e.at("F", ll, 0.0).hand shouldBe Some(Vec3(0.1, 0.2, 0.3))
    e.at("F", ll, 7.5).hand shouldBe Some(Vec3(0.1, 0.2, 0.3))
  }

  test("between keyframes offsets are interpolated linearly, outside the nearest holds") {
    val e = ArmEdits.Empty
      .set("F", ll, 1.0, ArmTarget(hand = Some(Vec3(0, 0, 0)), elbow = Some(Vec3(0, 0.4, 0))))
      .set("F", ll, 3.0, ArmTarget(hand = Some(Vec3(0.4, 0, 0))))
    val mid = e.at("F", ll, 2.0)
    mid.hand.get.x shouldBe 0.2 +- 1e-9
    mid.elbow.get.y shouldBe 0.2 +- 1e-9
    e.at("F", ll, 0.0).elbow.get.y shouldBe 0.4 +- 1e-9
    e.at("F", ll, 9.0).hand.get.x shouldBe 0.4 +- 1e-9
  }

  test("reset count drops keyframes near that beat, reset figure drops the figure") {
    val e = ArmEdits.Empty
      .set("F", ll, 1.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
      .set("F", fr, 1.2, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
      .set("F", ll, 4.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
      .set("G", ll, 1.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
    e.hasBeat("F", 1.0) shouldBe true
    e.keyframeNear("F", fr, 1.0) shouldBe Some(1.2)
    val r = e.resetBeat("F", 1.0)
    // the keyframe at beat 4 of ll would hold back to beat 1: Reset Count stores "no correction" at beat 1 instead
    r.hasBeat("F", 1.0) shouldBe true
    r.armAt("F", ll).map(_._1) shouldBe Vector(1.0, 4.0)
    r.at("F", ll, 1.0).isEmpty shouldBe true
    r.armAt("F", fr) shouldBe empty
    r.size shouldBe 3 // ll: no-correction at 1 + keyframe at 4; G: keyframe at 1
    val f = r.resetFigure("F")
    f.forFigure("F") shouldBe empty
    f.size shouldBe 1
  }

  test("serialization round-trips all figures, arms and keyframes") {
    val e = ArmEdits.Empty
      .set("Yant y Polina 01", ll, 2.0, ArmTarget(hand = Some(Vec3(0.123456, -0.2, 0.3)), elbow = Some(Vec3(0, 0.1, 0))))
      .set("Yant y Polina 01", fr, 5.5, ArmTarget(elbow = Some(Vec3(-0.05, 0, 0.02))))
      .set("BasicStep", ArmKey(Dancer.Follower, Hand.Left), 0.0, ArmTarget(hand = Some(Vec3(0, 0, 0.1))))
    val json = ArmEditCodec.encode(e)
    ArmEditCodec.decode(json) shouldBe Right(e)
    ArmEditCodec.decode(ArmEditCodec.encode(ArmEdits.Empty)) shouldBe Right(ArmEdits.Empty)
    ArmEditCodec.decode("not json").isLeft shouldBe true
  }

  test("the Edit Arms switch follows the alignment gizmo pattern: off by default and on every Edit-mode change") {
    ArmEditToggle().on shouldBe false
    val on = ArmEditToggle().toggled
    on.on shouldBe true
    on.spheresActive(editMode = true) shouldBe true
    on.spheresActive(editMode = false) shouldBe false
    on.onEditModeChange.on shouldBe false
    ArmEditToggle().spheresActive(editMode = true) shouldBe false
  }

  test("Reset Count on another count removes a single held keyframe (She Goes: edited on count 1, reset on count 5)") {
    val e = ArmEdits.Empty
      .set("She Goes, He Goes, She Goes", ll, 0.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
      .set("She Goes, He Goes, She Goes", fr, 0.0, ArmTarget(elbow = Some(Vec3(0, 0.1, 0))))
    e.hasBeat("She Goes, He Goes, She Goes", 4.0) shouldBe false
    e.hasCorrectionAt("She Goes, He Goes, She Goes", 4.0) shouldBe true
    val r = e.resetBeat("She Goes, He Goes, She Goes", 4.0)
    r.forFigure("She Goes, He Goes, She Goes") shouldBe empty
    r.hasCorrectionAt("She Goes, He Goes, She Goes", 0.0) shouldBe false
    r.hasCorrectionAt("She Goes, He Goes, She Goes", 4.0) shouldBe false
  }

  test("Reset Count before the first of several keyframes stores no correction there and keeps the keyframes") {
    val e = ArmEdits.Empty
      .set("F", ll, 3.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
      .set("F", ll, 6.0, ArmTarget(hand = Some(Vec3(0.2, 0, 0))))
    val r = e.resetBeat("F", 1.0)
    r.armAt("F", ll).map(_._1) shouldBe Vector(1.0, 3.0, 6.0)
    r.at("F", ll, 3.0).hand shouldBe Some(Vec3(0.1, 0, 0))
    r.at("F", ll, 6.0).hand shouldBe Some(Vec3(0.2, 0, 0))
    r.at("F", ll, 1.0).isEmpty shouldBe true
  }

  test("Reset Count between two keyframes stores a no-correction keyframe there and keeps the neighbours") {
    val e = ArmEdits.Empty
      .set("F", ll, 1.0, ArmTarget(hand = Some(Vec3(0.4, 0, 0))))
      .set("F", ll, 5.0, ArmTarget(hand = Some(Vec3(0.4, 0, 0))))
    val r = e.resetBeat("F", 3.0)
    r.armAt("F", ll).map(_._1) shouldBe Vector(1.0, 3.0, 5.0)
    r.at("F", ll, 3.0).isEmpty shouldBe true
    r.at("F", ll, 1.0).hand shouldBe Some(Vec3(0.4, 0, 0))
    r.at("F", ll, 5.0).hand shouldBe Some(Vec3(0.4, 0, 0))
  }

  test("Reset Count at a keyframe also clears a correction held into that count from a neighbour") {
    val e = ArmEdits.Empty
      .set("F", ll, 1.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
      .set("F", ll, 4.0, ArmTarget(hand = Some(Vec3(0.3, 0, 0))))
    val r = e.resetBeat("F", 4.0)
    r.at("F", ll, 4.0).isEmpty shouldBe true
    r.at("F", ll, 1.0).hand shouldBe Some(Vec3(0.1, 0, 0))
  }

  test("Reset Count leaves a figure without corrections at that count unchanged, and other figures untouched") {
    val e = ArmEdits.Empty
      .set("F", ll, 1.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
      .set("G", ll, 0.0, ArmTarget(hand = Some(Vec3(0.1, 0, 0))))
    e.resetBeat("H", 2.0) shouldBe e
    e.resetBeat("F", 1.0).resetBeat("F", 3.0).forFigure("F") shouldBe empty
    e.resetBeat("F", 3.0).forFigure("G").nonEmpty shouldBe true
    e.hasCorrectionAt("F", 7.0) shouldBe true
    e.hasCorrectionAt("H", 0.0) shouldBe false
  }
