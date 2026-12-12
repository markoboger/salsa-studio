package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Open position: all four hands on the Hip plane, both hand pairs joined, mirror-symmetric, one grid cell of empty
  * floor between the dancers' toes, each dancer's feet in their own grid cells, heels flat.
  */
class OpenPoseSpec extends AnyFunSuite with Matchers:
  private val s    = StaticPose.of(Position.Open)
  private val l    = s.leader
  private val f    = s.follower
  private val grid = FloorGrid.default
  private val cell = grid.cellSize
  private val centre = Position.OpenCentreX

  private def hand(d: DancerPose, h: Hand): Vec3 =
    Vec3.toWorld(d.placement, (if h == Hand.Left then d.leftArm else d.rightArm).get.hand)
  private def arm(d: DancerPose, h: Hand): ArmPose = (if h == Hand.Left then d.leftArm else d.rightArm).get

  /** Index of the grid cell that contains coordinate c, for a span inside one cell (tolerance for lines). */
  private def cellOf(c: Double): Int = math.floor((c + grid.size / 2) / cell).toInt
  private def cellsOf(lo: Double, hi: Double): Set[Int] = (cellOf(lo + 1e-9) to cellOf(hi - 1e-9)).toSet

  private val leaderShoes   = CoupleShift.shoes(s).take(2)
  private val followerShoes = CoupleShift.shoes(s).drop(2)

  test("Open holds both hand pairs: leader left - follower right and leader right - follower left") {
    Position.Open.handholds shouldBe Set(HandHold.BothHands)
    HandHold.BothHands.pairs.toSet shouldBe Set(Hand.Left -> Hand.Right, Hand.Right -> Hand.Left)
    Position.Open.defaultPlanes shouldBe HandPlanes(Some(HandPlane.Hip), Some(HandPlane.Hip))
  }

  test("all four hands are on the Hip plane, within 1 cm, and reached by the IK") {
    val hip = HandPlaneHeights.heightOf(HandPlane.Hip)
    for (d, h) <- List(l -> Hand.Left, l -> Hand.Right, f -> Hand.Left, f -> Hand.Right) do
      hand(d, h).y shouldBe hip +- 0.01
      arm(d, h).status shouldBe IKStatus.Reached
    s.adjustments.map(a => (a.plane, a.reachClamped, a.detachedContact)) shouldBe
      List((HandPlane.Hip, false, false), (HandPlane.Hip, false, false))
  }

  test("both joined pairs meet with a 0 cm gap") {
    hand(l, Hand.Left).distance(hand(f, Hand.Right)) shouldBe 0.0 +- 1e-6
    hand(l, Hand.Right).distance(hand(f, Hand.Left)) shouldBe 0.0 +- 1e-6
  }

  test("the dancers face each other, mirror-symmetric about the centre of the couple") {
    l.placement.yaw shouldBe math.Pi / 2 +- 1e-12
    f.placement.yaw shouldBe -math.Pi / 2 +- 1e-12
    (l.placement.anchor.x + f.placement.anchor.x) / 2 shouldBe centre +- 1e-12
    l.placement.anchor.z shouldBe f.placement.anchor.z +- 1e-12
    (f.placement.anchor.x - l.placement.anchor.x) shouldBe 2 * Position.OpenHalfSpacing +- 1e-12
    // shoes mirror across x = centre, same z
    leaderShoes.sortBy(_.minZ).zip(followerShoes.sortBy(_.minZ)).foreach { (a, b) =>
      (2 * centre - a.maxX) shouldBe b.minX +- 1e-9
      (2 * centre - a.minX) shouldBe b.maxX +- 1e-9
      a.minZ shouldBe b.minZ +- 1e-9
      a.maxZ shouldBe b.maxZ +- 1e-9
    }
    // the arms mirror too: leader left and follower right are on the same side of the slot
    hand(l, Hand.Left).z shouldBe hand(f, Hand.Right).z +- 1e-9
    hand(l, Hand.Right).z shouldBe hand(f, Hand.Left).z +- 1e-9
    (arm(l, Hand.Left).elbow.y) shouldBe arm(f, Hand.Right).elbow.y +- 1e-9
    (Vec3.toWorld(l.placement, arm(l, Hand.Left).elbow).x - centre) shouldBe
      -(Vec3.toWorld(f.placement, arm(f, Hand.Right).elbow).x - centre) +- 1e-9
  }

  test("exactly one grid cell (24 cm) of floor between the two dancers' nearest toe tips") {
    val leaderToe   = leaderShoes.map(_.maxX).max
    val followerToe = followerShoes.map(_.minX).min
    (followerToe - leaderToe) shouldBe cell +- 1e-9
    (followerToe - leaderToe) shouldBe FloorGrid.FootLength +- 1e-9
    // toe tips come from the foot model: anchor +/- FootModel.ToeZ
    (f.placement.anchor.x - FootModel.ToeZ) - (l.placement.anchor.x + FootModel.ToeZ) shouldBe cell +- 1e-9
  }

  test("each dancer's feet stay inside their own grid cells and no shoe straddles a grid line") {
    // grid: 42 divisions of 0.24 over 10.08, lines at -5.04 + k * 0.24 (so x = 0 and z = 0 are lines)
    grid.divisions shouldBe 42
    grid.size shouldBe 10.08 +- 1e-9
    (leaderShoes ++ followerShoes).foreach { sh =>
      cellsOf(sh.minX, sh.maxX).size shouldBe 1
      cellsOf(sh.minZ, sh.maxZ).size shouldBe 1
    }
    // the leader's shoes are in one x cell, the follower's in another, and the cell between them is empty
    val lc = leaderShoes.flatMap(sh => cellsOf(sh.minX, sh.maxX)).toSet
    val fc = followerShoes.flatMap(sh => cellsOf(sh.minX, sh.maxX)).toSet
    lc.size shouldBe 1
    fc.size shouldBe 1
    fc.head - lc.head shouldBe 2
    // x extents: leader heel -0.24 .. toe 0.00, follower toe 0.24 .. heel 0.48
    leaderShoes.map(_.minX).min shouldBe -0.24 +- 1e-9
    leaderShoes.map(_.maxX).max shouldBe 0.0 +- 1e-9
    followerShoes.map(_.minX).min shouldBe 0.24 +- 1e-9
    followerShoes.map(_.maxX).max shouldBe 0.48 +- 1e-9
  }

  test("the yellow slot line (z = 0) is midway between each dancer's left and right foot, the empty cell is centred on the couple") {
    for d <- List(l, f) do
      val zs = List(d.leftLeg, d.rightLeg).map(leg => Vec3.toWorld(d.placement, leg.ankle).z)
      zs.sum shouldBe 0.0 +- 1e-9
      zs.count(_ > 0) shouldBe 1
      zs.count(_ < 0) shouldBe 1
    // two feet on each side of the line
    val allZ = CoupleShift.ankleZ(s)
    allZ.count(_ > 0) shouldBe 2
    allZ.count(_ < 0) shouldBe 2
    // the empty cell spans [0, 0.24] along x: its centre is the couple's centre
    val gapLo = leaderShoes.map(_.maxX).max
    val gapHi = followerShoes.map(_.minX).min
    (gapLo + gapHi) / 2 shouldBe centre +- 1e-9
    // grid lines: z = 0 (the yellow line) is a grid line, the centre of the empty cell is a cell centre
    ((0.0 + grid.size / 2) / cell) shouldBe math.rint((0.0 + grid.size / 2) / cell) +- 1e-9
    (((centre + grid.size / 2) / cell) % 1.0) shouldBe 0.5 +- 1e-9
  }

  test("heels are flat and the foot footprint is the foot model's: heel -0.06, toe +0.18 from the ankle") {
    l.heels shouldBe FootHeels.Flat
    f.heels shouldBe FootHeels.Flat
    leaderShoes.foreach(sh => (sh.maxX - sh.minX) shouldBe FootModel.Length +- 1e-9)
    leaderShoes.foreach(sh => (sh.maxZ - sh.minZ) shouldBe FootModel.Width +- 1e-9)
    FootModel.heelLift(HeelState.Flat) shouldBe 0.0
  }

  test("a dropdown choice overrides Open's default Hip plane, and auto keeps it") {
    val up = StaticPose.of(Position.Open, HandPlanes(Some(HandPlane.NeckShoulder), None))
    hand(up.leader, Hand.Left).y shouldBe HandPlane.NeckShoulder.height +- 0.01
    hand(up.leader, Hand.Right).y shouldBe HandPlane.Hip.height +- 0.01
    StaticPose.of(Position.Open, HandPlanes.Auto) shouldBe s
  }
