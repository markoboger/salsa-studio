package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Retargeting the procedural DSL dancers onto the SMPL-X Neutral skeletons of salsa_basic_gvhmr_smplx.glb. */
class SmplxRetargetSpec extends AnyFunSuite with Matchers:
  private val skeletons = SmplxNeutral.Skeletons
  private val figures = List(
    BasicStep.figure(Position.Closed), Guapea.figure(Position.Closed), Cucaracha.figure(Position.Closed),
    Koordination.figure(Position.Closed))
  private def player(f: Figure) = PlayStart.player(f, Timing.On1, Position.Closed).fold(e => fail(e.toString), identity)
  private val beats = Vector.tabulate(36)(i => -1.0 + i * 0.25)
  /** (figure name, beat, DSL pose, skeleton) for both dancers of every figure. */
  private val samples =
    for
      f <- figures
      p  = player(f)
      b <- beats
      s  = p.poseAt(b)
      (d, sk) <- List(s.leader -> SmplxNeutral.Leader, s.follower -> SmplxNeutral.Follower)
    yield (f.name, b, d, sk)

  private def angleBetween(a: Vec3, b: Vec3) = math.acos(math.max(-1.0, math.min(1.0, a.normalized.dot(b.normalized))))
  /** Twist of a rotation about a bone direction (swing-twist decomposition), radians. */
  private def twist(q: Quat, bone: Vec3): Double =
    val d = bone.normalized
    val sign = if q.w < 0 then -1.0 else 1.0
    math.abs(2 * math.atan2(sign * Vec3(q.x, q.y, q.z).dot(d), sign * q.w))

  test("quaternions follow the Three.js conventions") {
    val v = Vec3(0.3, -0.2, 0.7)
    for yaw <- Seq(-2.0, -0.4, 0.0, 0.9, 3.0) do
      Quat.yaw(yaw).rotate(v).distance(HipMotion.rotated(v, yaw)) shouldBe 0.0 +- 1e-12
    val a = Quat.axisAngle(Vec3(1, 2, 3), 0.7)
    val b = Quat.axisAngle(Vec3(-1, 0, 2), 1.1)
    (a * b).rotate(v).distance(a.rotate(b.rotate(v))) shouldBe 0.0 +- 1e-12
    ((a * b) * (a * b).conjugate).angle shouldBe 0.0 +- 1e-6
  }

  test("aligning maps a bone's direction exactly and its hinge into the target plane") {
    val q = Quat.aligning(Vec3(1, 0.1, 0), Vec3(0, -1, 0), Vec3(0, -1, 0.2), Vec3(-1, 0, 0))
    angleBetween(q.rotate(Vec3(1, 0.1, 0)), Vec3(0, -1, 0.2)) shouldBe 0.0 +- 1e-9
    q.rotate(Vec3(0.1, -1, 0).normalized).dot(Vec3(-1, 0, 0)) should be > 0.99
  }

  test("the SMPL-X data matches the GLB: 55 joints, 10,475 vertices, 30 relaxed finger joints, a valid hierarchy") {
    for s <- skeletons do
      s.size shouldBe 55
      s.vertices shouldBe 10475
      s.relaxedFingers.size shouldBe 30
      s.fingerIndices.size shouldBe 30
      s.parents.head shouldBe -1
      s.parents.zipWithIndex.tail.foreach((p, i) => p should (be >= 0 and be < i))
      s.names.slice(25, 55).forall(_.contains("Hand")) shouldBe true
      s.relaxedFingers.exists(_.angle > 0.1) shouldBe true // curled, not the flat zero pose
      s.ankleHeight should (be > 0.05 and be < 0.12)
    SmplxNeutral.Leader.pelvisHeight should be > SmplxNeutral.Follower.pelvisHeight
  }

  test("the rest pose is the bind pose standing on the floor (identity bones, relaxed fingers)") {
    for s <- skeletons do
      val j = SmplxRetarget.joints(s, SmplxRetarget.rest(s))
      // the body joints and the finger roots sit exactly on the bind pose; the finger segments curl relaxed
      for i <- 0 until s.size if i < SmplxSkeleton.FirstFinger || s.parents(i) < SmplxSkeleton.FirstFinger do
        j(i).distance(s.bind(i) - Vec3(0, s.soleY, 0)) shouldBe 0.0 +- 1e-9
      SmplxRetarget.rest(s).local.take(25).forall(_ == Quat.Identity) shouldBe true
  }

  test("every DSL figure retargets without NaNs for both dancers at every quarter beat") {
    samples.size shouldBe figures.size * beats.size * 2
    samples.foreach { (f, b, d, s) =>
      withClue(s"$f beat $b ${s.role}: ") { SmplxRetarget.retarget(s, d).isFinite shouldBe true }
    }
  }

  test("the feet land on the DSL's ankle spots and the soles touch the floor without sinking or floating") {
    samples.foreach { (f, b, d, s) =>
      val p = SmplxRetarget.retarget(s, d)
      val j = SmplxRetarget.joints(s, p)
      val toeLift = Seq("LeftToeBase", "RightToeBase").map(n => j(s.index(n)).y - (s.bind(s.index(n)).y - s.soleY))
      withClue(s"$f beat $b ${s.role}: lowest ball ${toeLift.min}: ") { toeLift.min shouldBe 0.0 +- 0.01 }
      for (side, leg, foot) <- Seq(("Left", d.leftLeg, Foot.Left), ("Right", d.rightLeg, Foot.Right)) if d.heelAngle(foot) == 0.0 do
        val hip    = j(s.index(side + "UpLeg"))
        val target = Vec3(leg.ankle.x, SmplxRetarget.liftY(s, leg.ankle.y), leg.ankle.z)
        val length = s.boneLength(side + "UpLeg", side + "Leg") + s.boneLength(side + "Leg", side + "Foot")
        if hip.distance(target) < length - 0.005 then
          withClue(s"$f beat $b ${s.role} $side ankle: ") { j(s.index(side + "Foot")).distance(target) shouldBe 0.0 +- 1e-6 }
    }
  }

  test("knees bend forward and only about their hinge (no twist), elbows bend in their anatomical plane") {
    samples.foreach { (f, b, d, s) =>
      val p = SmplxRetarget.retarget(s, d)
      val j = SmplxRetarget.joints(s, p)
      val forward = Quat.yaw(d.hipYaw).rotate(Vec3(0, 0, 1))
      for side <- Seq("Left", "Right") do
        val (hip, knee, ankle) = (j(s.index(side + "UpLeg")), j(s.index(side + "Leg")), j(s.index(side + "Foot")))
        val kneeQ = p.local(s.index(side + "Leg"))
        if kneeQ.angle > 0.05 then
          withClue(s"$f beat $b ${s.role} $side knee: ") {
            (knee - hip.lerp(ankle, 0.5)).dot(forward) should be > 0.0
            twist(kneeQ, s.bind(s.index(side + "Foot")) - s.bind(s.index(side + "Leg"))) should be < math.toRadians(10) // no twist
          }
        val foreQ    = p.local(s.index(side + "ForeArm"))
        val restFore = (s.bind(s.index(side + "Hand")) - s.bind(s.index(side + "ForeArm"))).normalized
        if foreQ.angle > 0.1 then
          withClue(s"$f beat $b ${s.role} $side elbow: ") {
            twist(foreQ, restFore) should be < 1e-6 // a pure flexion: no twist about the forearm
            // the hinge of the elbow lies within 25 degrees of its anatomical axis (the bind forearm x forward)
            val axisLocal = Vec3(foreQ.x, foreQ.y, foreQ.z).normalized * (if foreQ.w < 0 then -1.0 else 1.0)
            math.abs(axisLocal.dot(restFore.cross(Vec3(0, 0, 1)).normalized)) should be > math.cos(math.toRadians(25))
          }
    }
  }

  test("the arms follow the directions of the DSL's drawn arms (held hands)") {
    var held = 0
    samples.foreach { (f, b, d, s) =>
      val j = SmplxRetarget.joints(s, SmplxRetarget.retarget(s, d))
      for (side, hand) <- Seq(("Left", Hand.Left), ("Right", Hand.Right)); a <- BodyMotion.arm(d, hand) do
        held += 1
        val up   = j(s.index(side + "ForeArm")) - j(s.index(side + "Arm"))
        val fore = j(s.index(side + "Hand")) - j(s.index(side + "ForeArm"))
        withClue(s"$f beat $b ${s.role} $side arm: ") {
          angleBetween(up, a.elbow - a.shoulder) shouldBe 0.0 +- 1e-6
          angleBetween(fore, a.wrist - a.elbow) shouldBe 0.0 +- 1e-6
        }
    }
    held should be > 0
  }

  test("upright, facing like the DSL dancer, hips swaying with the DSL hips, fingers relaxed") {
    samples.foreach { (f, b, d, s) =>
      val p = SmplxRetarget.retarget(s, d)
      val j = SmplxRetarget.joints(s, p)
      val head = j(s.index("Head"))
      withClue(s"$f beat $b ${s.role}: ") {
        head.y should (be > 1.35 and be < 1.85)
        math.hypot(head.x - p.root.x, head.z - p.root.z) should be < 0.2
        p.root.x shouldBe d.hips.x +- 1e-12
        p.root.z shouldBe d.hips.z +- 1e-12
        Quat.yaw(d.hipYaw).conjugate.rotate(j(s.index("LeftUpLeg")) - p.root).x should be > 0.0
        p.local.drop(25) shouldBe s.relaxedFingers
      }
    }
  }

  test("poses change over the counts and differ between figures; partners keep a closed-position distance") {
    for f <- figures; (sk, pick) <- List[(SmplxSkeleton, ScenePose => DancerPose)]((SmplxNeutral.Leader, _.leader), (SmplxNeutral.Follower, _.follower)) do
      val p = player(f)
      val poses = (0 until 8).map(c => SmplxRetarget.retarget(sk, pick(p.poseAt(c + 0.5))))
      withClue(s"${f.name} ${sk.role}: ") { poses.distinct.size should be >= 4 }
    val basic  = SmplxRetarget.retarget(SmplxNeutral.Leader, player(figures(0)).poseAt(0.5).leader)
    val guapea = SmplxRetarget.retarget(SmplxNeutral.Leader, player(figures(1)).poseAt(0.5).leader)
    basic should not be guapea
    for f <- figures; b <- 0 until 8 do
      val s  = player(f).poseAt(b)
      val lr = Vec3.toWorld(s.leader.placement, SmplxRetarget.retarget(SmplxNeutral.Leader, s.leader).root)
      val fr = Vec3.toWorld(s.follower.placement, SmplxRetarget.retarget(SmplxNeutral.Follower, s.follower).root)
      withClue(s"${f.name} beat $b: ") { math.hypot(lr.x - fr.x, lr.z - fr.z) should (be > 0.15 and be < 1.2) }
  }
