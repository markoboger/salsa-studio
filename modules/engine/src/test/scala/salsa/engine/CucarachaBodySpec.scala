package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Cucaracha: the weight transfer (completely onto the outer foot on the step out, back onto the inner foot on the way in)
  * and the whole-body lateral shift (Marko, 12 Dec 20:10): the body centre sits over the weighted foot, the whole body
  * travels sideways with the weight, no rotation, feet as modelled, 4 and 8 hold.
  */
class CucarachaBodySpec extends AnyFunSuite with Matchers:
  private val Tol    = 1e-9
  private val solver = SimpleBodySolver()
  private val fig    = Cucaracha.figure(Position.Closed)
  private val player = TimelinePlayer(Timeline.compileOrThrow(fig))
  private val played = PlayStart.player(fig, Timing.On1, Position.Closed).toOption.get
  private val t      = player.timeline

  /** The leader's weight on counts 1..8 (1 = all on R): outer L, inner R, L closed (4 holds), outer R, inner L, R closed (8 holds). */
  private val leaderW = Vector(0.0, 1.0, 0.0, 0.0, 1.0, 0.0, 1.0, 1.0)

  private def pose(p: TimelinePlayer, b: Double, d: Dancer) =
    val s = p.poseAt(b); if d == Dancer.Leader then s.leader else s.follower

  /** Sideways position of the body centre: the middle of the two hip joints (they are symmetric about the hips' centre). */
  private def centreX(p: DancerPose): Double = (p.leftLeg.hip.x + p.rightLeg.hip.x) / 2

  /** Sideways position the body centre must have: over the weighted foot, i.e. the ankles weighted by the weight. */
  private def wantX(p: DancerPose): Double = CucarachaTorso.bodyCentreX(p.leftLeg.ankle.x, p.rightLeg.ankle.x, p.weightOnRight)

  test("weight: after the step OUT it is completely on the outer foot (counts 1 and 5), after the step back completely on the inner foot (2 and 6)") {
    for d <- Dancer.values; k <- 0 until 8 do
      val want = if d == Dancer.Leader then leaderW(k) else 1.0 - leaderW(k)
      withClue(d.toString + " count " + (k + 1) + ": ") { player.footPoseAt(k.toDouble, d).weightOnRight shouldBe want +- Tol }
    for d <- Dancer.values do
      def side(k: Int, f: Foot) = math.abs(t.frames(k).dancer(d).foot(f).x - t.frames(7).dancer(d).foot(f).x)
      val outerL = if d == Dancer.Leader then LF else RF
      val outerR = outerL.other
      t.frames(0).dancer(d).weight shouldBe outerL
      side(0, outerL) shouldBe Timeline.CellSize +- Tol
      t.frames(1).dancer(d).weight shouldBe outerR
      side(1, outerR) shouldBe 0.0 +- Tol
      t.frames(4).dancer(d).weight shouldBe outerR
      side(4, outerR) shouldBe Timeline.CellSize +- Tol
      t.frames(5).dancer(d).weight shouldBe outerL
      side(5, outerL) shouldBe 0.0 +- Tol
  }

  test("weight: 4 stays on the foot of 3, 8 on the foot of 7; it moves completely and monotonically within each count, no overshoot") {
    t.frames(3).leader.weight shouldBe t.frames(2).leader.weight
    t.frames(7).leader.weight shouldBe t.frames(6).leader.weight
    for d <- Dancer.values; k <- 0 until 8 do
      val a  = player.footPoseAt(k.toDouble, d).weightOnRight
      val z  = player.footPoseAt(k + 1.0, d).weightOnRight
      val ws = (0 to 20).map(i => player.footPoseAt(k + i / 20.0, d).weightOnRight)
      ws.foreach(w => { w should be >= (math.min(a, z) - Tol); w should be <= (math.max(a, z) + Tol) })
      if a <= z then ws.zip(ws.tail).foreach((x, y) => y should be >= (x - Tol)) else ws.zip(ws.tail).foreach((x, y) => y should be <= (x + Tol))
  }

  /** The stance centre of a dancer (midway between the home feet): 0 for the leader, the closed leg offset for the follower. */
  private def stanceCentre(d: Dancer): Double = Position.Closed.footOffset(d).x

  test("halved amplitude: hips and torso stay together and move sideways only half as far as before, 12 cm for the 24 cm step, on every beat") {
    CucarachaTorso.LateralAmplitude shouldBe 0.12
    CucarachaTorso.AmplitudeShare shouldBe 0.5
    for p <- List(player, played); d <- Dancer.values; i <- 0 to 128 do
      val b  = i / 16.0
      val po = pose(p, b, d)
      val c  = stanceCentre(d)
      val full = wantX(po) // where the body would be if it sat over the weighted foot (the un-halved position)
      withClue(d.toString + " beat " + b + ": ") {
        po.hips.x shouldBe c + 0.5 * (full - c) +- 1e-9
        po.pelvis.x shouldBe po.hips.x +- 1e-9 // hips and torso move together
        centreX(po) shouldBe po.hips.x +- 1e-9
      }
  }

  test("lateral travel: the body centre moves 12 cm with the outer foot from the closed stance (count 3 to 1) while the foot moves the full 24 cm; same on 5 to 7") {
    for d <- Dancer.values do
      val c = (0 until 8).map(k => centreX(pose(player, k.toDouble, d)))
      withClue(d.toString + " " + c.mkString(",") + ": ") {
        math.abs(c(0) - c(2)) shouldBe CucarachaTorso.LateralAmplitude +- 1e-9
        math.abs(c(4) - c(6)) shouldBe CucarachaTorso.LateralAmplitude +- 1e-9
        // from the outer side (1) to the inner side (2): half of one cell plus the stance width
        math.abs(c(0) - c(1)) shouldBe 0.5 * (Timeline.CellSize + 2 * Timeline.HalfStance) +- 1e-9
        math.abs(c(4) - c(5)) shouldBe 0.5 * (Timeline.CellSize + 2 * Timeline.HalfStance) +- 1e-9
        math.signum(c(0) - c(1)) shouldBe -math.signum(c(4) - c(5))
      }
      // the feet still travel the full cell
      val outer = if d == Dancer.Leader then LF else RF
      val f1 = t.frames(0).dancer(d).foot(outer).x
      val f3 = t.frames(2).dancer(d).foot(outer).x
      math.abs(f1 - f3) shouldBe Timeline.CellSize +- 1e-9
  }

  test("the hip rotation matches BasicStep's sway mechanism per count: HipMotion.yaw of the same weight, 8 degrees toward the weighted foot, same sign and magnitude") {
    HipMotion.RotationDeg shouldBe 8.0
    var seen = 0
    for p <- List(player, played); d <- Dancer.values; i <- 0 to 128 do
      val b  = i / 16.0
      val po = pose(p, b, d)
      val w  = p.footPoseAt(b, d).weightOnRight
      withClue(d.toString + " beat " + b + ": ") {
        po.hipYaw shouldBe HipMotion.RotationRad * (1 - 2 * w) +- 1e-12
        po.hipYaw shouldBe solver.solve(p.footPoseAt(b, d).copy(stillTorso = true)).hipYaw +- 1e-12
      }
    // on the landed counts: full 8 degrees, the free hip forward; weight on the left foot turns the pelvis so the right hip comes forward
    for d <- Dancer.values; k <- 0 until 8 do
      val po = pose(player, k.toDouble, d)
      val s  = if po.weightOnRight > 0.5 then -1.0 else 1.0
      withClue(d.toString + " count " + (k + 1) + ": ") { po.hipYaw shouldBe s * math.toRadians(8.0) +- 1e-12 }
      seen += 1
    seen shouldBe 16
    // and it equals the BasicStep sway at the same weight: compare the mechanism, not the figure
    val basic = TimelinePlayer(Timeline.compileOrThrow(BasicStep.figure(Position.Closed)))
    for d <- Dancer.values; k <- 0 until 8 do
      val cb = pose(player, k.toDouble, d); val bb = pose(basic, k.toDouble, d)
      if math.abs(cb.weightOnRight - bb.weightOnRight) < 1e-12 then cb.hipYaw shouldBe bb.hipYaw +- 1e-12
  }

  test("foot positions unchanged: ankles and feet stay where the DSL and the unchanged solver put them") {
    for d <- Dancer.values; k <- 0 until 8; f <- Foot.values do
      val want = t.frames(k).dancer(d).worldFoot(f)
      val fp   = player.footPoseAt(k.toDouble, d)
      val got  = Vec3.toWorld(fp.placement, if f == Foot.Left then fp.left else fp.right)
      withClue(d.toString + " " + f + " count " + (k + 1) + ": ") {
        got.x shouldBe want.x +- 1e-9
        got.z shouldBe want.z +- 1e-9
      }
    for p <- List(player, played); d <- Dancer.values; i <- 0 to 64 do
      val b     = i / 8.0
      val plain = solver.solve(p.footPoseAt(b, d).copy(stillTorso = true))
      val got   = pose(p, b, d)
      (got.leftLeg.ankle - plain.leftLeg.ankle).length shouldBe 0.0 +- 1e-12
      (got.rightLeg.ankle - plain.rightLeg.ankle).length shouldBe 0.0 +- 1e-12
      got.hips.y should be <= (plain.hips.y + 1e-12) // the body may dip so the free leg reaches, never rise
      got.hips.z shouldBe plain.hips.z +- 1e-12
      got.pelvis.y should be <= (plain.pelvis.y + 1e-12)
      got.pelvis.z shouldBe plain.pelvis.z +- 1e-12
  }

  test("legs reach: with the body over a foot the legs stay within reach and the knees stay in front, no clamp") {
    for d <- Dancer.values; i <- 0 to 64 do
      val po = pose(player, i / 8.0, d)
      for leg <- List(po.leftLeg, po.rightLeg) do
        (leg.hip - leg.ankle).length should be <= (Proportions.Thigh + Proportions.Shin + 1e-9)
        leg.knee.z should be >= (math.min(leg.hip.z, leg.ankle.z) - 1e-9)
      // the legs hang from the moved hips
      po.leftLeg.hip.x shouldBe po.hips.x + Proportions.HipHalfWidth * math.cos(po.hipYaw) +- 1e-9
      po.rightLeg.hip.x shouldBe po.hips.x - Proportions.HipHalfWidth * math.cos(po.hipYaw) +- 1e-9
  }

  test("4 and 8 hold: the body centre, the weight and the feet stay exactly as on 3 and 7") {
    for d <- Dancer.values; k <- List(3, 7) do
      val now = pose(player, k.toDouble, d); val before = pose(player, k - 1.0, d)
      withClue(d.toString + " count " + (k + 1) + ": ") {
        centreX(now) shouldBe centreX(before) +- 1e-12
        now.weightOnRight shouldBe before.weightOnRight +- 1e-12
        now.leftLeg.ankle shouldBe before.leftLeg.ankle
        now.rightLeg.ankle shouldBe before.rightLeg.ankle
      }
  }

  test("partner clearance: both partners shift to the same side of the room, so the sideways gap of their body centres stays constant") {
    for i <- 0 to 64 do
      val s = player.poseAt(i / 8.0)
      def world(p: DancerPose) = Vec3.toWorld(p.placement, p.hips)
      val gap = world(s.leader) - world(s.follower)
      withClue("beat " + (i / 8.0) + ": ") { math.abs(gap.z) shouldBe 0.10 +- 1e-9 } // the closed leg offset: constant on every beat
    // and the bodies do not overlap sideways: the torso half width is 0.15 m, the anchors are 0.30 m apart along x
  }

  test("other figures are unchanged: BasicStep and Koordination keep the still torso and the 8 degree hip rotation") {
    for fg <- List(BasicStep.figure(Position.Closed), Koordination.figure(Position.Closed)); d <- Dancer.values; i <- 0 to 32 do
      val p  = TimelinePlayer(Timeline.compileOrThrow(fg))
      val b  = i / 4.0
      val po = pose(p, b, d)
      val plain = solver.solve(p.footPoseAt(b, d).copy(stillTorso = true, restCentreZ = p.restCentreZ(d)))
      (po.hips - plain.hips).length shouldBe 0.0 +- 1e-12
      po.pelvis shouldBe plain.pelvis
      po.hipYaw shouldBe plain.hipYaw
      if fg.name == "Koordination" then
        // the Koordination now tilts its hips (HipTilt): the hip joints move, the feet and the torso stay
        po.leftLeg.ankle shouldBe plain.leftLeg.ankle
        po.rightLeg.ankle shouldBe plain.rightLeg.ankle
      else
        po.leftLeg shouldBe plain.leftLeg
        po.rightLeg shouldBe plain.rightLeg
    CucarachaTorso.appliesTo(Timeline.compileOrThrow(BasicStep.figure(Position.Closed))) shouldBe false
    CucarachaTorso.appliesTo(t) shouldBe true
  }
