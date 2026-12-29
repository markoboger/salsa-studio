package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{Dancer, HandHold, Position, Vec2}

class CouplePainOptimizerSpec extends AnyFunSuite with Matchers:

  private def closedSample(
      t: Double,
      leaderCenter: Vec3,
      followerCenter: Vec3,
      followerError: Vec3 = Vec3(0, 0, 0),
      followerYawErrRad: Double = 0.0,
      pivot: Option[Vec3] = None,
      coupleYawRad: Double = 0.0
  ): PainSample =
    def rotC(v: Vec3): Vec3 =
      val c = math.cos(coupleYawRad); val s = math.sin(coupleYawRad)
      Vec3(v.x * c + v.z * s, v.y, -v.x * s + v.z * c)
    def err(p: Vec3, piv: Vec3): Vec3 =
      val c = math.cos(followerYawErrRad); val s = math.sin(followerYawErrRad)
      val rx = p.x - piv.x; val rz = p.z - piv.z
      Vec3(piv.x + rx * c + rz * s + followerError.x, p.y + followerError.y, piv.z - rx * s + rz * c + followerError.z)

    val lTorso = leaderCenter
    val fIdeal = followerCenter
    val piv    = pivot.getOrElse(fIdeal)

    // Ideal coinciding anchor pairs for a Closed hold
    val lrPalm    = lTorso + rotC(Vec3(-0.18, 0.25, 0.26))
    val fScapula  = lrPalm
    val lShoulder = lTorso + rotC(Vec3(-0.20, 0.35, 0.04))
    val flPalm    = lShoulder
    val llPalm    = lTorso + rotC(Vec3(0.32, 0.22, 0.22))
    val frPalm    = llPalm

    val sites = Map(
      AttractorSite.LeaderRightPalm          -> lrPalm,
      AttractorSite.FollowerLeftShoulderBlade -> err(fScapula, piv),
      AttractorSite.LeaderRightShoulder      -> lShoulder,
      AttractorSite.FollowerLeftPalm         -> err(flPalm, piv),
      AttractorSite.LeaderLeftPalm           -> llPalm,
      AttractorSite.FollowerRightPalm        -> err(frPalm, piv)
    )
    val pairs = Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.LeftRight
    )
    PainSample(
      timeSec = t,
      sites = sites,
      activePairs = pairs,
      leaderTorso = lTorso,
      followerTorso = err(fIdeal, piv),
      position = Some(Position.Closed)
    )

  test("zero-error synthetic clip returns zero offset and ~0 pain"):
    val samples = (0 until 16).toVector.map { i =>
      closedSample(i * 0.25, Vec3(0.0, 0.9, 0.0), Vec3(0.0, 0.9, 0.45))
    }
    val res = CouplePainOptimizer.optimize(samples)
    assert(res.hasResult)
    assert(res.offset.isZero, s"expected zero offset, got ${res.offset}")
    (res.beforeAvgPainM) shouldBe (0.0 +- 1e-6)
    (res.afterAvgPainM) shouldBe (0.0 +- 1e-6)

  test("constant translated Follower recovers opposite shift and drives pain close to 0"):
    val errShift = Vec3(0.30, 0.0, -0.20)
    val samples = (0 until 20).toVector.map { i =>
      val sway = 0.05 * math.sin(i * 0.5)
      closedSample(i * 0.25, Vec3(sway, 0.9, 0.0), Vec3(sway, 0.9, 0.48), followerError = errShift)
    }
    val res = CouplePainOptimizer.optimize(samples)
    assert(res.beforeAvgPainM > 0.30, s"expected large before pain, got ${res.beforeAvgPainM}")
    assert(res.afterAvgPainM < 0.02, s"expected near-zero after pain, got ${res.afterAvgPainM}")
    (res.offset.dx) shouldBe (-0.30 +- 0.025)
    (res.offset.dz) shouldBe (0.20 +- 0.025)
    assert(math.abs(res.offset.yawDeg) <= 2.5, s"expected near-zero yaw, got ${res.offset.yawDeg}")

  test("translated and slightly rotated Follower recovers both shift and small bounded yaw"):
    val errShift = Vec3(-0.18, 0.0, 0.14)
    val errYaw   = math.toRadians(8.0)
    val piv      = Vec3(0.0, 0.9, 0.48)
    val samples = (0 until 16).toVector.map { i =>
      closedSample(i * 0.25, Vec3(0.0, 0.9, 0.0), piv, followerError = errShift, followerYawErrRad = errYaw, pivot = Some(piv))
    }
    val res = CouplePainOptimizer.optimize(samples)
    assert(res.beforeAvgPainM > 0.20)
    assert(res.afterAvgPainM < 0.025, s"expected low after pain, got ${res.afterAvgPainM}")
    assert(res.offset.yawDeg < -4.0 && res.offset.yawDeg >= -12.0, s"expected negative yaw correction, got ${res.offset.yawDeg}")

  test("turning/swapping couple with constant world depth error recovers exact world offset across 180-deg turn"):
    // Couple rotates 180 degrees over the clip while carrying a constant world monocular depth error (+0.24 m in Z)
    val worldDepthErr = Vec3(0.06, 0.0, 0.24)
    val samples = (0 until 24).toVector.map { i =>
      val angle = math.Pi * i / 23.0
      val l = Vec3(-0.24 * math.sin(angle), 0.9, -0.24 * math.cos(angle))
      val f = Vec3(0.24 * math.sin(angle), 0.9, 0.24 * math.cos(angle))
      closedSample(i * 0.2, l, f, followerError = worldDepthErr, coupleYawRad = angle)
    }
    val res = CouplePainOptimizer.optimize(samples)
    assert(res.beforeAvgPainM > 0.22)
    assert(res.afterAvgPainM < 0.02, s"expected world offset to eliminate depth error across turn, got ${res.afterAvgPainM}")
    (res.offset.dx) shouldBe (-0.06 +- 0.025)
    (res.offset.dz) shouldBe (-0.24 +- 0.025)

  test("collision guard prevents pushing torsos into each other even when anchors pull close"):
    // Place Leader and Follower 0.45 m apart in Open hold, but artificially place Follower palm 0.40 m behind Leader torso
    // so pure anchor minimization without collision guard would slam torsos to 0.05 m.
    val lTorso = Vec3(0.0, 0.9, 0.0)
    val fTorso = Vec3(0.0, 0.9, 0.46)
    val sites = Map(
      AttractorSite.LeaderLeftPalm   -> Vec3(0.0, 1.0, 0.05),
      AttractorSite.FollowerRightPalm -> Vec3(0.0, 1.0, 0.45)
    )
    val samples = (0 until 12).toVector.map { i =>
      PainSample(i * 0.25, sites, Set(MagnetPair.LeftRight), lTorso, fTorso, Some(Position.Open))
    }
    val res = CouplePainOptimizer.optimize(samples)
    assert(res.afterMinTorsoM >= 0.36, s"collision guard must prevent torso slam, got minTorso=${res.afterMinTorsoM}")

  test("collision guard never worsens already-overlapping torsos and never increases average pain"):
    val lTorso = Vec3(0.0, 0.9, 0.0)
    val fTorso = Vec3(0.0, 0.9, 0.18) // already close
    val sites = Map(
      AttractorSite.LeaderLeftPalm   -> Vec3(0.0, 1.0, 0.10),
      AttractorSite.FollowerRightPalm -> Vec3(0.0, 1.0, 0.30) // pulling closer would shrink torso below 0.18
    )
    val samples = (0 until 10).toVector.map { i =>
      PainSample(i * 0.25, sites, Set(MagnetPair.LeftRight), lTorso, fTorso, Some(Position.Open))
    }
    val res = CouplePainOptimizer.optimize(samples)
    assert(res.afterMinTorsoM >= res.beforeMinTorsoM - 0.01, s"collision guard must not worsen overlap: before=${res.beforeMinTorsoM}, after=${res.afterMinTorsoM}")
    assert(res.afterAvgPainM <= res.beforeAvgPainM + 1e-6, s"optimizer must never increase raw avg pain: before=${res.beforeAvgPainM}, after=${res.afterAvgPainM}")

  test("clip with no active magnets or NaN coordinates safely returns Zero with no NaNs"):
    val emptyRes = CouplePainOptimizer.optimize(Vector.empty)
    assert(emptyRes.offset.isZero)
    assert(!emptyRes.beforeAvgPainM.isNaN && !emptyRes.afterAvgPainM.isNaN)

    val nanSample = PainSample(
      0.0,
      Map(AttractorSite.LeaderLeftPalm -> Vec3(Double.NaN, 1.0, 0.0), AttractorSite.FollowerRightPalm -> Vec3(0.0, 1.0, 0.2)),
      Set(MagnetPair.LeftRight),
      Vec3(0.0, 0.9, 0.0),
      Vec3(0.0, 0.9, 0.5),
      Some(Position.Open)
    )
    val nanRes = CouplePainOptimizer.optimize(Vector(nanSample))
    assert(nanRes.offset.isZero)
    (nanRes.activeSampleCount) shouldBe (0)
    assert(!nanRes.beforeAvgPainM.isNaN && !nanRes.afterAvgPainM.isNaN)

  test("localTransformForStage matches applyToFloorPoint for both normal and mirrored stages"):
    val off = CoupleOffset(dx = 0.18, dz = -0.12, yawRad = math.toRadians(-7.5), pivotX = 0.35, pivotZ = -0.25)
    val pt  = Vec2(0.55, 0.10)
    for dancer <- Seq(Dancer.Leader, Dancer.Follower); mirrored <- Seq(false, true) do
      val (tx, tz, lyaw) = off.localTransformForStage(dancer, mirrored)
      val lx = if mirrored then -pt.x else pt.x
      val lz = pt.z
      val c = math.cos(lyaw); val s = math.sin(lyaw)
      val lx1 = lx * c + lz * s + tx
      val lz1 = -lx * s + lz * c + tz
      val wx1 = if mirrored then -lx1 else lx1
      val wz1 = lz1
      val expected = off.applyToFloorPoint(dancer, pt)
      (wx1) shouldBe (expected.x +- 1e-9)
      (wz1) shouldBe (expected.z +- 1e-9)
