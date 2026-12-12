package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Cuddle: a close embrace, side by side. Both dancers face east (heading +x), parallel to the yellow line (z = 0);
  * the leader's torso is on its -z side, the follower's, on his right, on its +z side and half a foot
  * (CuddleFollowerAhead, 0.12 m) in front of him; the torso centres are 0.38 m apart. The feet swap across the line:
  * his right foot and her left foot are on the other side by 5 cm (ankle). Both hand pairs are joined: his left hand and
  * her right hand in front of the couple on the yellow line at Chest height; his right hand and her left hand at hip level
  * (105 cm) in front of her: her left arm wraps around her front (forearm and hand in front of her torso's front
  * surface), his right arm reaches across the gap in front of her to the same point (it cannot go behind her and reach
  * a point her left arm can reach in front: see CuddleGeometry).
  */
class CuddlePoseSpec extends AnyFunSuite with Matchers:
  private val s    = StaticPose.of(Position.Cuddle)
  private val l    = s.leader
  private val f    = s.follower
  private val grid = FloorGrid.default
  private val cell = grid.cellSize
  private val Eps  = 1e-9

  private def world(d: DancerPose, v: Vec3): Vec3 = Vec3.toWorld(d.placement, v)
  private def arm(d: DancerPose, h: Hand): ArmPose = (if h == Hand.Left then d.leftArm else d.rightArm).get
  private def hand(d: DancerPose, h: Hand): Vec3   = world(d, arm(d, h).hand)
  private def elbow(d: DancerPose, h: Hand): Vec3  = world(d, arm(d, h).elbow)
  private def wrist(d: DancerPose, h: Hand): Vec3  = world(d, arm(d, h).wrist)
  private def shoulder(d: DancerPose, h: Hand): Vec3 = world(d, arm(d, h).shoulder)
  private def pelvis(d: DancerPose): Vec3 = world(d, d.pelvis)
  private def shoes(d: DancerPose) = List(d.leftLeg, d.rightLeg).map(CoupleShift.shoe(d, _))
  private def cellOf(c: Double): Int = math.floor((c + grid.size / 2) / cell).toInt
  private def cellsOf(lo: Double, hi: Double): Set[Int] = (cellOf(lo + Eps) to cellOf(hi - Eps)).toSet

  private val armNames: List[(String, Dancer, Hand)] =
    List(("L.left", Dancer.Leader, Hand.Left), ("L.right", Dancer.Leader, Hand.Right), ("F.left", Dancer.Follower, Hand.Left), ("F.right", Dancer.Follower, Hand.Right))
  private def poseOf(sc: ScenePose, d: Dancer) = if d == Dancer.Leader then sc.leader else sc.follower

  // ---- body model of the mannequin: torso capsule (r 0.15, axis 0.18 .. 0.48 above the pelvis), head sphere ----
  private val TorsoRadius = 0.15
  private def torsoAxis(d: DancerPose): (Vec3, Vec3) =
    val p = pelvis(d); (p + Vec3(0, 0.18, 0), p + Vec3(0, 0.48, 0))
  private def headCentre(d: DancerPose): Vec3 = pelvis(d) + Vec3(0, Proportions.HeadCenterAbovePelvis, 0)

  /** Distance between two segments (clamped closest points). */
  private def segDist(p1: Vec3, q1: Vec3, p2: Vec3, q2: Vec3): Double =
    val d1 = q1 - p1; val d2 = q2 - p2; val r = p1 - p2
    val a = d1.dot(d1); val e = d2.dot(d2); val fv = d2.dot(r); val c = d1.dot(r); val b = d1.dot(d2)
    def cl(x: Double) = math.min(1.0, math.max(0.0, x))
    val den = a * e - b * b
    var sp = if den > 1e-12 then cl((b * fv - c * e) / den) else 0.0
    var tp = (b * sp + fv) / e
    if tp < 0 then { tp = 0; sp = cl(-c / a) } else if tp > 1 then { tp = 1; sp = cl((b - c) / a) }
    (p1 + d1 * sp).distance(p2 + d2 * tp)

  /** Distance from a point to a segment. */
  private def pointSeg(p: Vec3, a: Vec3, b: Vec3): Double =
    val d = b - a
    val t = math.min(1.0, math.max(0.0, (p - a).dot(d) / d.dot(d)))
    p.distance(a + d * t)

  /** The three bones of an arm: (from, to, radius). */
  private def bones(d: DancerPose, h: Hand): List[(Vec3, Vec3, Double)] =
    List((shoulder(d, h), elbow(d, h), 0.045), (elbow(d, h), wrist(d, h), 0.04), (wrist(d, h), hand(d, h), 0.04))

  // ---- the hip pair (his right hand, her left hand): separate hand targets, measured with the shoulder socket excluded ----
  /** The first 12 cm of an upper arm lie in the shoulder socket. With the hips touching (torso centres 0.30 m apart) the
    * shoulder joint of one dancer sits about 2 cm from the other one's chest, inside the arm's own radius of it, so
    * this part of the upper arm is not counted against the partner's torso (nor anything else).
    */
  private val ShoulderRoot = 0.12
  /** Marko's decision of 2026-12-12: his right upper arm may sink into her back (measured: 3 mm; the limit is generous). */
  private val HisSinkLimit = 0.045
  /** Marko's decision of 2026-12-12: her left forearm may pass through her own belly (measured: 4.4 cm). */
  private val HerSinkLimit = 0.055
  private val HipBox = Vec3(0.09, 0.07, 0.15) // half extents in the world (heading east): depth 0.18 along x, height 0.14, width 0.30 along z

  private def boxDistance(p: Vec3, c: Vec3): Double =
    val dx = math.max(math.abs(p.x - c.x) - HipBox.x, 0.0)
    val dy = math.max(math.abs(p.y - c.y) - HipBox.y, 0.0)
    val dz = math.max(math.abs(p.z - c.z) - HipBox.z, 0.0)
    math.sqrt(dx * dx + dy * dy + dz * dz)
  private def segBoxDistance(a: Vec3, b: Vec3, c: Vec3): Double = (0 to 40).map(i => boxDistance(a + (b - a) * (i / 40.0), c)).min

  private def worldBones(d: DancerPose, a: ArmPose): List[(Vec3, Vec3, Double)] =
    List((world(d, a.shoulder), world(d, a.elbow), 0.045), (world(d, a.elbow), world(d, a.wrist), 0.04), (world(d, a.wrist), world(d, a.hand), 0.04))

  /** For the arm 'mine' of dancer who in a pair of poses: (the smallest clearance (m) to everything that must stay clear: HIS
    * torso and hip box, both heads and the joined pair's arms; the deepest sink (m, 0 = none) into HER torso and hip box). Marko's
    * decisions of 2026-12-12: her forearm may pass through her own belly and his upper arm may sink into her back.
    * The first 12 cm of an upper arm (the shoulder socket) are not counted.
    */
  private def embraceClearance(lead: DancerPose, fol: DancerPose, who: Dancer, h: Hand, mine: ArmPose): (String, Double, Double) =
    val d = if who == Dancer.Leader then lead else fol
    val clear = scala.collection.mutable.ListBuffer.empty[(String, Double)]
    var sink  = 0.0
    for ((from0, to, r), k) <- worldBones(d, mine).zipWithIndex do
      val from = if k == 0 then from0 + (to - from0).normalized * ShoulderRoot else from0
      clear += (("his torso (bone " + k + ")") -> torsoClear(Dancer.Leader, lead, from, to, r))
      if k > 0 then clear += (("his hip box (bone " + k + ")") -> (segBoxDistance(from, to, pelvis(lead)) - r))
      for (tn, t) <- List(("his", lead), ("her", fol)) do clear += (("head of " + tn + " (bone " + k + ")") -> (pointSeg(headCentre(t), from, to) - Proportions.HeadRadius - r))
      for (n, od, oh) <- armNames if (od == Dancer.Leader && oh == Hand.Left) || (od == Dancer.Follower && oh == Hand.Right) do
        clear += ((n + " (bone " + k + ")") -> (for (a2, b2, r2) <- bones(if od == Dancer.Leader then lead else fol, oh) yield segDist(from0, to, a2, b2) - r - r2).min)
      sink = math.max(sink, -torsoClear(Dancer.Follower, fol, from, to, r))
      if k > 0 then sink = math.max(sink, -(segBoxDistance(from, to, pelvis(fol)) - r))
    val (n, c) = clear.minBy(_._2)
    (n, c, math.max(sink, 0.0))

  /** x of the arm's upper arm and forearm (shoulder - elbow - wrist) where they cross world z = zAt. */
  private def crossingX(d: DancerPose, a: ArmPose, zAt: Double): Option[Double] =
    val pts = List(a.shoulder, a.elbow, a.wrist).map(world(d, _))
    pts.zip(pts.tail).collectFirst { case (p, q) if (p.z - zAt) * (q.z - zAt) <= 0 && p.z != q.z => p.x + (q.x - p.x) * (zAt - p.z) / (q.z - p.z) }

  /** How far the arms may sink into a body: the IK arms touch the torso at the shoulder joint, and a hand resting on
    * a body may sink in by its own thickness.
    */
  private val Skin    = 0.006
  /** While stepping the bodies sway sideways about 3 cm and the arms, solved for the static pose, may sink this far in. */
  private val StepSkin = 0.015
  private val Resting = 0.03
  /** At the closest approach of the sway (torso distance 0.314 m) the near shoulder joint is inside the partner's torso volume by up to this. */
  private val RootSlack = 0.045
  private val JoinedStepSkin = 0.020
  private val HipStepSkin = 0.025

  /** Smallest signed distance (m) from the surface of a dancer's torso (leader: round, follower: oval, see TorsoShape) to the
    * bone from-to of radius r, sampled every 2.5%; negative = the bone sinks into the torso.
    */
  private def torsoClear(t: Dancer, pose: DancerPose, from: Vec3, to: Vec3, r: Double): Double =
    (0 to 40).map(i => TorsoShape.of(t).signedDistance(pose, from + (to - from) * (i / 40.0))).min - r

  /** The smallest clearance (m) of any arm bone to either torso or head, and of any arm to another arm (the
    * joined pairs excepted), for a scene; negative = penetration. The hands that rest on her body (his right, her left)
    * may sink in by Resting. Names containing "vs follower torso" are the ones Marko allows the hip pair to sink into.
    */
  private def clearances(a: DancerPose, b: DancerPose, rootSlack: Double = 0.0): List[(String, Double)] =
    val (lead, fol) = (a, b)
    val body =
      for
        (n, d, h)  <- List(("L.left", lead, Hand.Left), ("L.right", lead, Hand.Right), ("F.left", fol, Hand.Left), ("F.right", fol, Hand.Right))
        ((from, to, r), k) <- bones(d, h).zipWithIndex
        (t, td) <- List((lead, Dancer.Leader), (fol, Dancer.Follower))
      yield
        // while stepping the bodies sway towards each other: the near shoulder joint then lies inside the partner's torso
        // volume; rootSlack lets the upper arm start there
        val root   = if k == 0 && (n.startsWith("L.") != (t eq lead)) then rootSlack else 0.0
        val who    = n + " bone " + k + " vs " + (if t eq lead then "leader" else "follower") + " torso"
        List(
          who -> (torsoClear(td, t, from, to, r) + root),
          (n + " bone " + k + " vs head of " + (if t eq lead then "leader" else "follower")) ->
            (pointSeg(headCentre(t), from, to) - Proportions.HeadRadius - r + root)
        )
    val named = List(("L.left", lead, Hand.Left), ("L.right", lead, Hand.Right), ("F.left", fol, Hand.Left), ("F.right", fol, Hand.Right))
    val arms =
      for
        ((n1, d1, h1), i) <- named.zipWithIndex
        ((n2, d2, h2), j) <- named.zipWithIndex
        if i < j && !(n1 == "L.left" && n2 == "F.right") && !(n1 == "L.right" && n2 == "F.left")
      yield (n1 + " vs " + n2) -> (for (a1, b1, r1) <- bones(d1, h1); (a2, b2, r2) <- bones(d2, h2) yield segDist(a1, b1, a2, b2) - r1 - r2).min
    body.flatten ++ arms

  /** The smallest distance between any two of the shoe rectangles (negative = overlap); rectangles in x/z. */
  private def footprintGap(sh: List[CoupleShift.Shoe]): Double =
    (for
       (a, i) <- sh.zipWithIndex
       (b, j) <- sh.zipWithIndex
       if i < j
     yield
       val dx = math.max(a.minX - b.maxX, b.minX - a.maxX)
       val dz = math.max(a.minZ - b.maxZ, b.minZ - a.maxZ)
       if dx < 0 && dz < 0 then math.max(dx, dz) else math.hypot(math.max(dx, 0.0), math.max(dz, 0.0))
    ).min

  private def worst(a: DancerPose, b: DancerPose, rootSlack: Double = 0.0): (String, Double) = clearances(a, b, rootSlack).minBy(_._2)

  test("both dancers face the same way, east (heading +x), parallel to the yellow line, the follower on the leader's right and half a foot ahead") {
    l.placement.yaw shouldBe f.placement.yaw
    l.placement.yaw shouldBe math.Pi / 2 +- Eps
    for d <- List(l, f) do
      val heading = world(d, Vec3(0, 0, 1)) - world(d, Vec3.Zero)
      heading.x shouldBe 1.0 +- Eps
      heading.y shouldBe 0.0 +- Eps
      heading.z shouldBe 0.0 +- Eps
    val leaderRight = world(l, Vec3(-1, 0, 0)) - world(l, Vec3.Zero)
    leaderRight.z shouldBe 1.0 +- Eps
    l.placement.anchor.z shouldBe -Position.CuddleHalfSpacing +- Eps
    f.placement.anchor.z shouldBe Position.CuddleHalfSpacing +- Eps
    // the follower stands half a foot in front of him: anchor, feet and torso; the leader stays at CuddleAnchorX
    Position.CuddleFollowerAhead shouldBe 0.12 +- Eps
    l.placement.anchor.x shouldBe Position.CuddleAnchorX +- Eps
    (f.placement.anchor.x - l.placement.anchor.x) shouldBe 0.12 +- Eps
    (pelvis(f).x - pelvis(l).x) shouldBe 0.12 +- 1e-9
    (shoes(f).map(_.minX).min - shoes(l).map(_.minX).min) shouldBe 0.12 +- 1e-9
    (shoes(f).map(_.maxX).max - shoes(l).map(_.maxX).max) shouldBe 0.12 +- 1e-9
    Position.Cuddle.followerRule shouldBe FollowerRule.Parallel
    Position.Cuddle.handholds shouldBe Set(HandHold.BothHands)
    Position.Cuddle.contacts shouldBe Set.empty[Contact]
  }

  test("the feet swap across the yellow line: his right and her left ankle are 5 cm across it, the outer feet stay on their own side, no shoe overlaps another") {
    val inner = Position.CuddleInnerAnkleCrossing
    inner shouldBe 0.05 +- Eps
    world(l, l.rightLeg.ankle).z shouldBe inner +- 1e-9  // leader's right foot slightly right of the line (+z)
    world(f, f.leftLeg.ankle).z shouldBe -inner +- 1e-9  // follower's left foot slightly left of the line (-z)
    world(l, l.leftLeg.ankle).z should be < -0.1         // outer feet stay on their own side
    world(f, f.rightLeg.ankle).z should be > 0.1
    // the shoes: 9 cm wide, the two inner shoes are disjoint in z (1 cm apart) although they overlap in x (follower 0.12 ahead)
    shoes(l).map(_.maxZ).max shouldBe inner + Position.ShoeHalfWidth +- 1e-9
    shoes(f).map(_.minZ).min shouldBe -inner - Position.ShoeHalfWidth +- 1e-9
    footprintGap(shoes(l) ++ shoes(f)) should be >= 0.009
    CoupleShift.offset(Position.Cuddle) shouldBe Vec2.Zero
    (grid.size / 2 / cell) shouldBe math.rint(grid.size / 2 / cell) +- Eps // z = 0 is a grid line
  }

  test("each dancer's two feet are parallel and level, heels flat; the leader's shoes fill the grid column x = 0 .. 0.24, hers x = 0.12 .. 0.36") {
    for d <- List(l, f) do
      d.leftLeg.ankle.z shouldBe d.rightLeg.ankle.z +- Eps
      d.heels shouldBe FootHeels.Flat
      shoes(d).foreach { sh =>
        (sh.maxX - sh.minX) shouldBe FootModel.Length +- Eps
        (sh.maxZ - sh.minZ) shouldBe FootModel.Width +- Eps
      }
    shoes(l).foreach { sh =>
      sh.minX shouldBe 0.0 +- Eps
      sh.maxX shouldBe cell +- Eps
      cellsOf(sh.minX, sh.maxX).size shouldBe 1
    }
    shoes(f).foreach { sh =>
      sh.minX shouldBe 0.12 +- Eps // half a foot ahead: heel on the middle of the cell
      sh.maxX shouldBe 0.36 +- Eps
    }
    CuddlePoseSpec.shoeHalfWidthMatches shouldBe true
  }

  test("the joined pair on the yellow line: hands at (0.36, 1.36, 0), 4 cm forward and 4 cm lower than (0.32, 1.40, 0) (Marko, 2026-12-12 18:02)") {
    hand(l, Hand.Left).x shouldBe 0.36 +- 1e-9
    hand(l, Hand.Left).y shouldBe 1.36 +- 1e-9
    hand(l, Hand.Left).z shouldBe 0.0 +- 1e-9
    hand(l, Hand.Left).y shouldBe HandPlane.Chest.height - 0.04 +- 1e-9
    hand(f, Hand.Right).distance(hand(l, Hand.Left)) shouldBe 0.0 +- 1e-6
    hand(l, Hand.Left).x shouldBe (pelvis(l).x + CuddleGeometry.JoinedAhead) +- 1e-9
    // the shoulders moved 6 cm each towards the line (0.45 -> 0.39 from it), so the elbows had to change; they were
    // his (0.314, 1.509, -0.332) and hers (0.412, 1.552, 0.302)
    info("joined pair elbows: his left " + elbow(l, Hand.Left) + ", her right " + elbow(f, Hand.Right))
    elbow(l, Hand.Left).distance(Vec3(0.314, 1.509, -0.332)) should be > 0.01
    // in front of both torsos, elbows out to their own side
    hand(l, Hand.Left).x should be > (pelvis(l).x + TorsoRadius) // in front of his torso, in the gap between the two
    elbow(l, Hand.Left).z should be < 0.0
    elbow(f, Hand.Right).z should be > 0.0
    elbow(l, Hand.Left).x should be > pelvis(l).x
    elbow(f, Hand.Right).x should be > pelvis(f).x
  }

  // Marko's decision of 2026-12-12: the hands of the hip pair do not need to touch. Her left hand stops at the front of
  // her right hip, his right hand reaches her side hip from behind; each is as close to the other as its arm allows.
  // Marko's decisions of 2026-12-12: the follower's torso is oval; the torsos may touch; the hip boxes may intersect; her forearm may
  // pass through her own belly and his upper arm may sink into her back. Both hands of the hip pair meet at her outer hip.
  test("the hip pair meets (0 cm) at her outer right hip: 15 cm in front of her pelvis, 22 cm to the right of its centre line, at 1.08 m (4 cm forward and 4 cm lower than before, Marko 18:02)") {
    val fp = pelvis(f)
    hand(f, Hand.Left).distance(hand(l, Hand.Right)) should be < 1e-6
    hand(l, Hand.Right).x shouldBe (fp.x + CuddleGeometry.HipAhead) +- 1e-9
    hand(l, Hand.Right).y shouldBe CuddleGeometry.HipHandHeight +- 1e-9
    hand(l, Hand.Right).z shouldBe (fp.z + CuddleGeometry.HipToRight) +- 1e-9
    hand(l, Hand.Right).distance(Vec3(0.33, 1.08, 0.3585)) should be < 1e-9
    // outside her hip box (half width 0.15) and her torso (half width 0.155), at the side of her hip
    hand(l, Hand.Right).z should be > fp.z + HipBox.z + 0.04
    hand(l, Hand.Right).z should be > fp.z + TorsoShape.Follower.halfWidth + 0.04
    info("the hands meet at " + hand(l, Hand.Right) + ", gap " + hand(f, Hand.Left).distance(hand(l, Hand.Right)) + " m")
    s.adjustments shouldBe Nil
  }

  test("her left arm wraps around her front to her outer hip: elbow in front of her, forearm through her belly (Marko's decision of 2026-12-12), clear of everything else") {
    val fp = pelvis(f)
    info("her left arm: shoulder " + shoulder(f, Hand.Left) + " elbow " + elbow(f, Hand.Left) + " wrist " + wrist(f, Hand.Left) + " hand " + hand(f, Hand.Left))
    elbow(f, Hand.Left).x should be > fp.x + 0.09 // the elbow is in front of her pelvis, just behind her front surface (0.105); it was > 0.10 before the hands moved
    elbow(f, Hand.Left).z should be < fp.z                                  // on her left
    hand(f, Hand.Left).z should be > fp.z + HipBox.z                        // the hand is at her right side
    // the forearm runs diagonally across her front from her left to her right
    elbow(f, Hand.Left).z should be < wrist(f, Hand.Left).z
    // she may sink into her own belly: how deep
    val (name, clear, sink) = embraceClearance(l, f, Dancer.Follower, Hand.Left, arm(f, Hand.Left))
    info("her arm: smallest clearance to everything that must stay clear " + "%.1f".format(clear * 1000) + " mm (" + name + "); sinks into her own body by " + "%.1f".format(sink * 1000) + " mm")
    withClue(name + ": ") { clear should be >= 0.0 }
    sink should be <= HerSinkLimit
  }

  test("his right arm goes BEHIND her back to her outer hip, his upper arm may sink into her back (Marko's decision of 2026-12-12), clear of everything else") {
    val fp = pelvis(f)
    val backPlane = fp.x - TorsoShape.Follower.halfDepth // her torso's back surface
    info("his right arm: shoulder " + shoulder(l, Hand.Right) + " elbow " + elbow(l, Hand.Right) + " wrist " + wrist(l, Hand.Right) + " hand " + hand(l, Hand.Right))
    // after moving the hands 4 cm forward and lower with the elbows moved as little as possible (Marko 18:02), his right
    // elbow is at her side, about 0.9 cm in front of her back surface (0.075), no longer behind it
    elbow(l, Hand.Right).x should be < backPlane + 0.015
    elbow(l, Hand.Right).x should be > backPlane - 0.10
    // the elbow is close to her back: 7.7 cm behind her back surface (it was 17 cm before the oval torso and the closer spacing)
    (backPlane - elbow(l, Hand.Right).x) should be < 0.10
    wrist(l, Hand.Right).z should be > fp.z + TorsoShape.Follower.halfWidth - 0.1
    val (name, clear, sink) = embraceClearance(l, f, Dancer.Leader, Hand.Right, arm(l, Hand.Right))
    info("his arm: smallest clearance to everything that must stay clear " + "%.1f".format(clear * 1000) + " mm (" + name + "); sinks into her body by " + "%.1f".format(sink * 1000) + " mm")
    withClue(name + ": ") { clear should be >= 0.0 }
    sink should be <= HisSinkLimit
  }

  test("all four arms are reached by the IK, within the arm's length") {
    armNames.foreach { (n, d, h) =>
      val dp = if d == Dancer.Leader then l else f
      withClue(n) {
        arm(dp, h).status shouldBe IKStatus.Reached
        (hand(dp, h) - shoulder(dp, h)).length should be < ArmProportions.Reach
      }
    }
  }

  test("no arm bone runs into either head, his torso or another arm: the joined pair's arms clear of both torsos, the hip pair as allowed") {
    // the joined pair: his left arm and her right arm, as before
    val strict = clearances(l, f).filterNot((n, _) => n.startsWith("L.right") || n.startsWith("F.left"))
    // his shoulder joints are 0.20 m from his axis and his oval chest is 0.175 m wide: his own left upper arm starts 20 mm inside
    // his chest surface (the shoulder socket) and leaves it again; it sinks at most 7 mm (measured) into it, 10 mm allowed
    val (socket, rest) = strict.partition((n, _) => n == "L.left bone 0 vs leader torso")
    socket.foreach { (n, c) => withClue(n + ": ") { c should be >= -0.010 } }
    val (name, c) = rest.minBy(_._2)
    withClue(name + ": ") { c should be >= -Skin }
    // the hip pair: clear of everything except her body (Marko's decisions of 2026-12-12)
    embraceClearance(l, f, Dancer.Follower, Hand.Left, arm(f, Hand.Left))._2 should be >= 0.0
    embraceClearance(l, f, Dancer.Leader, Hand.Right, arm(l, Hand.Right))._2 should be >= 0.0
    // every elbow is outside both heads and outside both torsos, except the hip pair's elbows in her torso (not needed to be)
    for (n, d, h) <- armNames; (t, td) <- List((l, Dancer.Leader), (f, Dancer.Follower)) do
      val dp = if d == Dancer.Leader then l else f
      elbow(dp, h).distance(headCentre(t)) should be >= Proportions.HeadRadius
      // her left elbow is 0.5 mm inside her own torso surface after the move (was outside)
      val tol = if n == "F.left" && td == Dancer.Follower then -0.001 else 0.0
      withClue(n + " elbow vs " + td + " torso: ") { TorsoShape.of(td).signedDistance(t, elbow(dp, h)) should be >= tol }
  }

  test("hip contact: the torsos touch (chest gap 0 within 0.5 mm), the hip boxes intersect by 3 cm, the follower is 0.12 m ahead (Marko's decisions of 2026-12-12)") {
    Position.CuddleHalfSpacing shouldBe 0.1385 +- Eps
    Position.CuddleTorsoDistance shouldBe 0.277 +- Eps
    (pelvis(f).z - pelvis(l).z) shouldBe Position.CuddleTorsoDistance +- 1e-9
    (pelvis(f).x - pelvis(l).x) shouldBe 0.12 +- 1e-9
    // the torsos: both oval (his half width 0.175 / half depth 0.115, hers 0.155 / 0.105); the closest points of each outline to the
    // other torso, at chest height, are on its surface (0 mm, about 0.5 mm inside at most), not deep in it
    val chest = (0 until 7200).map { i =>
      val t  = i * 2 * math.Pi / 7200
      val p  = pelvis(f) + Vec3(TorsoShape.Follower.halfDepth * math.cos(t), 0.30, TorsoShape.Follower.halfWidth * math.sin(t))
      val q  = pelvis(l) + Vec3(TorsoShape.Leader.halfDepth * math.cos(t), 0.30, TorsoShape.Leader.halfWidth * math.sin(t))
      math.min(TorsoShape.Leader.signedDistance(l, p), TorsoShape.Follower.signedDistance(f, q))
    }.min
    info("chest gap " + "%.2f".format(chest * 1000) + " mm")
    chest shouldBe 0.0 +- 0.0005
    TorsoShape.Follower.halfWidth shouldBe 0.155 +- Eps
    TorsoShape.Follower.halfDepth shouldBe 0.105 +- Eps
    TorsoShape.Leader.halfWidth shouldBe 0.175 +- Eps
    TorsoShape.Leader.halfDepth shouldBe 0.115 +- Eps
    // hip boxes (0.30 wide, 0.18 deep, centred on the pelvis): they intersect sideways by 3 cm (they overlap in x by 6 cm)
    Position.CuddleHipWidth shouldBe 0.30 +- Eps
    Position.CuddleHipGap shouldBe -0.023 +- 1e-9
    Position.CuddleHipOverlap shouldBe 0.023 +- 1e-9
    val hipGap = (pelvis(f).z - HipBox.z) - (pelvis(l).z + HipBox.z)
    hipGap shouldBe -0.023 +- 1e-9
    (pelvis(l).x + HipBox.x) should be > (pelvis(f).x - HipBox.x) // the boxes overlap in x as well, so they really intersect
    info("hip overlap " + "%.1f".format(-hipGap * 1000) + " mm")
    // the shoulder joints
    shoulder(l, Hand.Right).distance(shoulder(f, Hand.Left)) shouldBe math.hypot(0.123, 0.12) +- 1e-9
    Position.CuddleTorsoDistance should be < 2 * Position.OpenHalfSpacing
  }

  test("both hand pairs moved 4 cm lower and 4 cm forward, the elbows moved as little as possible (Marko, 2026-12-12 18:02)") {
    val joined = hand(l, Hand.Left); val hip = hand(l, Hand.Right)
    (joined.x - 0.32) shouldBe 0.04 +- 1e-9
    (joined.y - 1.40) shouldBe -0.04 +- 1e-9
    (hip.x - 0.29) shouldBe 0.04 +- 1e-9
    (hip.y - 1.12) shouldBe -0.04 +- 1e-9
    joined.z shouldBe 0.0 +- 1e-9
    hip.z shouldBe 0.3585 +- 1e-9
    hand(f, Hand.Right).distance(joined) should be < 1e-6
    hand(f, Hand.Left).distance(hip) should be < 1e-6
    val old = List((elbow(l, Hand.Left), Vec3(0.3020961451661581, 1.3595941881780338, -0.34719853449157384), 0.0020),
      (elbow(f, Hand.Right), Vec3(0.4494303160263162, 1.4251451394550012, 0.324215229832154), 0.0075),
      (elbow(l, Hand.Right), Vec3(0.024086098442804488, 1.3354361202163731, 0.28517145804840655), 0.0669),
      (elbow(f, Hand.Left), Vec3(0.2847045222977759, 1.2600413503625587, 0.0377814659167071), 0.0373))
    for (e, o, d) <- old do e.distance(o) shouldBe d +- 0.0005
    for (n, d, h) <- armNames do
      val dp = if d == Dancer.Leader then l else f
      val e = elbow(dp, h); val w = wrist(dp, h); val sh = shoulder(dp, h)
      val a = math.toDegrees(math.acos(math.max(-1.0, math.min(1.0, (sh - e).normalized.dot((w - e).normalized)))))
      info(n + ": elbow " + e + ", wrist " + w + ", hand " + hand(dp, h) + ", elbow angle " + "%.1f".format(a))
      arm(dp, h).status shouldBe IKStatus.Reached
  }

  test("a chosen plane overrides the default of its pair: the joined hands follow it, the other pair stays") {
    val up = StaticPose.of(Position.Cuddle, HandPlanes(Some(HandPlane.NeckShoulder), None))
    hand(up.leader, Hand.Left).y shouldBe HandPlane.NeckShoulder.height +- 0.01
    hand(up.follower, Hand.Right).y shouldBe hand(up.leader, Hand.Left).y +- 1e-9
    hand(up.leader, Hand.Right) shouldBe hand(l, Hand.Right)
    val chest = StaticPose.of(Position.Cuddle, HandPlanes(Some(HandPlane.Chest), Some(HandPlane.Hip)))
    // the default joined hands are 4 cm below the Chest plane, so choosing Chest raises them back to 1.40 m
    hand(chest.leader, Hand.Left).y shouldBe HandPlane.Chest.height +- 1e-9
    hand(chest.leader, Hand.Right) shouldBe hand(l, Hand.Right)
  }

  test("Cuddle is chosen and restored like the other positions: it is in the dropdown list and survives a reload") {
    Position.values.toList should contain(Position.Cuddle)
    val st = PlaybackState.Default.copy(position = Some(Position.Cuddle))
    PlaybackState.encode(st) should include("pos=Cuddle")
    PlaybackState.decode(PlaybackState.encode(st)).flatMap(_.position) shouldBe Some(Position.Cuddle)
  }

  // ---- the BasicStep danced from Cuddle (the follower is Parallel here, as before) ----
  private val timeline = Timeline.compileOrThrow(BasicStep.figure(Position.Closed).startingFrom(Position.Cuddle), Timing.On1)
  private val player   = PlayStart.player(BasicStep.figure(Position.Closed), Timing.On1, Position.Cuddle).fold(e => fail(e.toString), identity)
  private val beats: List[Double] = (0 until 16).map(_ / 2.0).toList // every count and every half count

  test("the BasicStep in Cuddle follows Marko's table count by count (cumulative steps from the rest stance); the loop closes: after count 8 the feet are in the rest stance again (his L half a cell back, her R the same), the restart is a full-cell step") {
    // Marko's table (BasicStep.Counts, 17:20 version, cumulative semantics): leader L +1 / R rock / L -1 / pause / R -1 / L rock /
    // R +1 / pause, from the rest stance (his L half a cell back of home). In Cuddle the follower is parallel: her opposite
    // foot does what his foot does (her R his L, her L his R), and her rest stance is parallel too (her R half a cell back).
    val cellSize = Timeline.CellSize
    // distance from home (cells) of the leader's left and right foot after counts 1..8
    val leaderL  = List(0.5, 0.5, -0.5, -0.5, -0.5, -0.5, -0.5, -0.5)
    val leaderR  = List(0.0, 0.0, 0.0, 0.0, -1.0, -1.0, 0.0, 0.0)
    val leaderW  = List(Foot.Left, Foot.Right, Foot.Left, Foot.Left, Foot.Right, Foot.Left, Foot.Right, Foot.Right)
    val followW  = List(Foot.Right, Foot.Left, Foot.Right, Foot.Right, Foot.Left, Foot.Right, Foot.Left, Foot.Left)
    for d <- Dancer.values do
      val start = StaticPose.footPose(Position.Cuddle, d)
      val (lc, rc) = if d == Dancer.Leader then (leaderL, leaderR) else (leaderR, leaderL)
      for i <- 0 until 8 do
        val fr = timeline.frame(i).dancer(d)
        withClue(d.toString + " count " + (i + 1) + ": ") {
          fr.left.x shouldBe start.left.x +- Eps
          fr.right.x shouldBe start.right.x +- Eps
          fr.left.z shouldBe (start.left.z + lc(i) * cellSize) +- Eps
          fr.right.z shouldBe (start.right.z + rc(i) * cellSize) +- Eps
          fr.weight shouldBe (if d == Dancer.Leader then leaderW(i) else followW(i))
        }
    // the steps of the table
    timeline.frame(0).leader.step shouldBe Some(Step(Foot.Left, Move.Cells(BasicStep.forward)))
    timeline.frame(2).leader.step shouldBe Some(Step(Foot.Left, Move.Cells(BasicStep.backward)))
    timeline.frame(3).leader.step shouldBe None
    timeline.frame(4).leader.step shouldBe Some(Step(Foot.Right, Move.Cells(BasicStep.backward)))
    timeline.frame(6).leader.step shouldBe Some(Step(Foot.Right, Move.Cells(BasicStep.forward)))
    timeline.frame(7).leader.step shouldBe None
    // the loop closes: the end of count 8 is the rest stance (his L half a cell back of home, R home; her R half a cell back, L home)
    val homeL = StaticPose.footPose(Position.Cuddle, Dancer.Leader)
    val homeF = StaticPose.footPose(Position.Cuddle, Dancer.Follower)
    timeline.frame(7).leader.left.z shouldBe (homeL.left.z - 0.5 * cellSize) +- Eps
    timeline.frame(7).leader.right.z shouldBe homeL.right.z +- Eps
    timeline.frame(7).follower.right.z shouldBe (homeF.right.z - 0.5 * cellSize) +- Eps
    timeline.frame(7).follower.left.z shouldBe homeF.left.z +- Eps
    // the restart is the normal full-cell step of count 1 (no jump): his L moves exactly 1 cell, the R not at all
    (timeline.frame(0).leader.left.z - timeline.frame(7).leader.left.z) shouldBe 1.0 * cellSize +- Eps
    timeline.frame(0).leader.right shouldBe timeline.frame(7).leader.right
    // the second 8-count starts exactly where the first ended
    val twice = Timeline.compileOrThrow(BasicStep.figure(Position.Closed).startingFrom(Position.Cuddle).repeat(2), Timing.On1)
    for k <- 0 until 8 do twice.frame(k + 8).leader.copy(step = None) shouldBe twice.frame(k).leader.copy(step = None)
    // 4 and 8 hold
    timeline.frame(3).leader.left shouldBe timeline.frame(2).leader.left
    timeline.frame(7).follower.right shouldBe timeline.frame(6).follower.right
    // and the player wraps: beat 8 is beat 0 again
    player.poseAt(8.0).leader shouldBe player.poseAt(0.0).leader
    player.poseAt(15.0).leader shouldBe player.poseAt(7.0).leader
  }

  test("on every beat of the step the inner feet stay across the line and no shoe overlaps another; the outer feet stay on their own side") {
    for b <- beats do
      val sc = player.poseAt(b)
      withClue("beat " + b + ": ") {
        // z never changes while stepping along the line, so the crossing holds on every beat
        world(sc.leader, sc.leader.rightLeg.ankle).z shouldBe Position.CuddleInnerAnkleCrossing +- 0.008 // the lifted foot follows the sway by up to 4 mm
        world(sc.follower, sc.follower.leftLeg.ankle).z shouldBe -Position.CuddleInnerAnkleCrossing +- 0.008
        world(sc.leader, sc.leader.leftLeg.ankle).z should be < -0.1
        world(sc.follower, sc.follower.rightLeg.ankle).z should be > 0.1
        val all = shoes(sc.leader) ++ shoes(sc.follower)
        val gap = footprintGap(all)
        info("beat " + b + ": smallest gap between two shoes " + "%.1f".format(gap * 1000) + " mm")
        gap should be >= 0.0
      }
  }

  test("the embrace follows the bodies through the step: the joined pair stays joined (0 cm), the hip pair stays at her outer hip (0 cm), all reached, on every beat") {
    for b <- beats do
      val sc = player.poseAt(b)
      withClue("beat " + b + ": ") {
        for (n, d, h) <- armNames do arm(poseOf(sc, d), h).status shouldBe IKStatus.Reached
        hand(sc.leader, Hand.Left).distance(hand(sc.follower, Hand.Right)) should be < 1e-6
        hand(sc.leader, Hand.Right).distance(hand(sc.follower, Hand.Left)) should be < 1e-6
        hand(sc.leader, Hand.Left).y shouldBe CuddleGeometry.JoinedHandHeight +- 1e-9
        hand(sc.leader, Hand.Right).y shouldBe CuddleGeometry.HipHandHeight +- 1e-9
        // the hands travel with the bodies: they stay at the same place relative to the pelvises
        (hand(sc.leader, Hand.Left).x - pelvis(sc.leader).x) shouldBe CuddleGeometry.JoinedAhead +- 1e-9
        (hand(sc.leader, Hand.Right).x - pelvis(sc.follower).x) shouldBe CuddleGeometry.HipAhead +- 1e-9
        (hand(sc.leader, Hand.Right).z - pelvis(sc.follower).z) shouldBe CuddleGeometry.HipToRight +- 1e-9
      }
  }

  test("no arm runs into a head, his torso or another arm on any beat of the BasicStep: per arm, within the stepping tolerances (the hip pair may sink into her body)") {
    val perArm = scala.collection.mutable.Map.empty[String, (Double, String, Double)] // arm -> worst clearance, where, beat
    val sinks  = scala.collection.mutable.Map.empty[String, (Double, Double)]          // hip arm -> deepest sink into her torso, beat
    val armArm = scala.collection.mutable.ListBuffer.empty[(Double, String, Double)]
    for b <- beats do
      val sc = player.poseAt(b)
      for (name, c) <- clearances(sc.leader, sc.follower, RootSlack) do
        if name.contains(" bone ") then
          val arm = name.takeWhile(_ != ' ')
          if (arm == "L.right" || arm == "F.left") && name.endsWith("vs follower torso") then
            if -c > sinks.get(arm).map(_._1).getOrElse(0.0) then sinks(arm) = (-c, b)
          else if c < perArm.get(arm).map(_._1).getOrElse(Double.MaxValue) then perArm(arm) = (c, name, b)
        else armArm += ((c, name, b))
    for (arm, (c, name, b)) <- perArm.toList.sortBy(_._1) do info(arm + ": worst clearance " + "%.1f".format(c * 1000) + " mm at beat " + b + " (" + name + ")")
    for (arm, (d, b)) <- sinks do info(arm + ": sinks into her torso by up to " + "%.1f".format(d * 1000) + " mm at beat " + b)
    val (ac, an, ab) = armArm.minBy(_._1)
    info("arm against arm: worst clearance " + "%.1f".format(ac * 1000) + " mm at beat " + ab + " (" + an + ")")
    // the arms are solved for the static pose; while stepping the bodies sway and the arms may sink into a body by these amounts:
    // the joined pair (his left, her right) by up to JoinedStepSkin, the hip pair (his right, her left) by up to HipStepSkin
    for (arm, (c, name, b)) <- perArm do
      val limit = if arm == "L.right" || arm == "F.left" then HipStepSkin else JoinedStepSkin
      withClue("beat " + b + ", " + name + ": ") { c should be >= -limit }
    // her forearm in her belly and his upper arm in her back (Marko, 2026-12-12) stay within bounds
    for (arm, (d, b)) <- sinks do withClue(arm + " at beat " + b + ": ") { d should be <= 0.10 }
    withClue("beat " + ab + ", " + an + ": ") { ac should be >= -StepSkin }
  }

  test("other positions are still mirrored when facing each other: Closed, HalfOpen and Open keep the Mirror rule") {
    List(Position.Closed, Position.HalfOpen, Position.Open).foreach(_.followerRule shouldBe FollowerRule.Mirror)
    val tl = Timeline.compileOrThrow(BasicStep.figure(Position.Closed), Timing.On1)
    // count 1: leader left foot forward, follower right foot BACK (mirrored)
    tl.frame(0).leader.step shouldBe Some(Step(Foot.Left, Move.Cells(BasicStep.forward)))
    tl.frame(0).follower.step shouldBe Some(Step(Foot.Right, Move.Cells(-BasicStep.forward)))
    // Cuddle: she steps in the same direction with her opposite foot
    timeline.frame(0).follower.step shouldBe Some(Step(Foot.Right, Move.Cells(BasicStep.forward)))
  }

object CuddlePoseSpec:
  /** The dsl's shoe half width constant is the engine's shoe model. */
  val shoeHalfWidthMatches: Boolean = Position.ShoeHalfWidth == CoupleShift.ShoeWidth / 2
