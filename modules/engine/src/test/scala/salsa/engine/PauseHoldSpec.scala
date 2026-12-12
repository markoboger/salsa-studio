package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Marko, 2026-12-12 19:41: on the pauses (counts 4 and 8) the weight STAYS on the foot placed on 3 or 7; the weighted foot
  * holds exactly its position and state of 3 or 7 (flat), the free foot stays raised (heel up, ball on the floor) through
  * the whole pause, and the hip stays shifted out to the side over the weighted foot as on 3 or 7. Every figure, both dancers.
  */
class PauseHoldSpec extends AnyFunSuite with Matchers:
  private def fp(d: DancerFrame, w: Double) = FootPose(d.placement, Vec3.floor(d.left), Vec3.floor(d.right), w)
  private def player(fig: Figure): TimelinePlayer =
    val tl = Timeline.compileOrThrow(fig)
    TimelinePlayer(tl, leadIn = Some(LeadIn(fp(tl.frame(7).leader, 1.0), fp(tl.frame(7).follower, 0.0))))

  private val figures: List[(String, Figure)] = List(
    "BasicStep"    -> BasicStep.figure(Position.Closed),
    "Koordination" -> Koordination.figure(Position.Closed),
    "Cucaracha"    -> Cucaracha.figure(Position.Closed),
    "Guapea"       -> Guapea.figure(Position.Closed)
  )
  private val pauses = Seq(3, 7) // beats of counts 4 and 8; the count before is beat - 1

  private def pose(pl: TimelinePlayer, b: Double, d: Dancer) = if d == Dancer.Leader then pl.poseAt(b).leader else pl.poseAt(b).follower
  private def deg(p: DancerPose, f: Foot) = math.toDegrees(p.heelAngle(f))
  private def weightFoot(pl: TimelinePlayer, b: Double, d: Dancer): Foot = if pl.footPoseAt(b, d).weightOnRight > 0.5 then Foot.Right else Foot.Left
  private def clue(d: Dancer, k: Int) = d.toString + " count " + (k + 1) + ": "

  for (name, fig) <- figures do
    test(name + ": on counts 4 and 8 the weight stays on the foot of counts 3 and 7, both dancers") {
      val pl = player(fig)
      for d <- Dancer.values; k <- pauses do
        withClue(clue(d, k)) {
          pl.footPoseAt(k, d).weightOnRight shouldBe pl.footPoseAt(k - 1, d).weightOnRight +- 1e-12
          (pl.footPoseAt(k, d).weightOnRight == 0.0 || pl.footPoseAt(k, d).weightOnRight == 1.0) shouldBe true
        }
    }

    test(name + ": on counts 4 and 8 the weighted foot is flat and unchanged from 3 or 7, and the free foot is raised (22 degrees), both dancers") {
      val pl = player(fig)
      for d <- Dancer.values; k <- pauses do
        val w = weightFoot(pl, k, d); val free = w.other
        val now = pose(pl, k, d); val before = pose(pl, k - 1, d)
        withClue(clue(d, k) + "weight " + w + ": ") {
          deg(now, w) shouldBe 0.0 +- 1e-9
          deg(before, w) shouldBe 0.0 +- 1e-9
          deg(now, free) shouldBe FootModel.RaiseAngleDeg +- 1e-9
          now.heels(w) shouldBe HeelState.Flat
          now.heels(free) shouldBe HeelState.Raised
          val fNow = pl.footPoseAt(k, d); val fBefore = pl.footPoseAt(k - 1, d)
          fNow.left shouldBe fBefore.left
          fNow.right shouldBe fBefore.right
        }
    }

    val hipTitle =
      if name == "Cucaracha" then ": on counts 4 and 8 the hip and torso stay where they are on 3 and 7 (the halved lateral shift of CucarachaTorso), turned 8 degrees as on 3 or 7"
      else ": on counts 4 and 8 the hip stays shifted 3.5 cm to the side and turned 8 degrees over the weighted foot, as on 3 or 7"
    test(name + hipTitle) {
      val pl = player(fig)
      for d <- Dancer.values; k <- pauses do
        if name == "Cucaracha" then
          // Marko, 20:24: the Cucaracha has the BasicStep hip sway (8 degrees toward the weighted foot); the hips and torso
          // move together by the halved lateral shift; on the pauses 4 and 8 they hold exactly the position and turn of 3 and 7.
          val now = pose(pl, k, d); val before = pose(pl, k - 1, d)
          val centre = pl.timeline.frames.head.position.footOffset(d).x
          val ankle = if weightFoot(pl, k, d) == Foot.Right then before.rightLeg.ankle.x else before.leftLeg.ankle.x
          withClue(clue(d, k)) {
            now.hips.x shouldBe before.hips.x +- 1e-9
            now.pelvis.x shouldBe before.pelvis.x +- 1e-9
            now.hips.x shouldBe centre + CucarachaTorso.AmplitudeShare * (ankle - centre) +- 1e-9
            now.pelvis.x shouldBe now.hips.x +- 1e-9
            val s = weightFoot(pl, k, d).lateralSign
            now.hipYaw shouldBe s * HipMotion.RotationRad +- 1e-9
            now.hipYaw shouldBe before.hipYaw +- 1e-9
          }
        else {
        val now = pose(pl, k, d); val before = pose(pl, k - 1, d)
        val s = weightFoot(pl, k, d).lateralSign
        // the hips themselves (pelvis + hipShift): in the Cucaracha the torso reference also moves sideways (CucarachaTorso),
        // so hipShift alone is not the hips' offset; the standing centre is midway between the two hip extremes
        val centre = (pose(pl, 0.0, d).hips.x + pose(pl, 1.0, d).hips.x) / 2
        withClue(clue(d, k) + "centre " + centre + " ") {
          now.hips.x - centre shouldBe s * HipMotion.LateralShift +- 1e-9
          now.hipYaw shouldBe s * HipMotion.RotationRad +- 1e-9
          now.hips.x shouldBe before.hips.x +- 1e-9
          now.hipYaw shouldBe before.hipYaw +- 1e-9
          math.abs(now.hipShift.x) shouldBe 0.035 +- 1e-9
        }
        }
    }

    test(name + ": the free heel stays up and the weighted heel flat from the pause until halfway to the next count") {
      val pl = player(fig)
      for d <- Dancer.values; k <- pauses do
        val w = weightFoot(pl, k, d)
        for i <- 0 to 10 do
          val b = k + i / 20.0
          val p = pose(pl, b, d)
          withClue(d.toString + " beat " + b + ": ") {
            deg(p, w) should be <= FootModel.RaiseAngleDeg * 0.5 + 1e-9
            deg(p, w.other) should be >= FootModel.RaiseAngleDeg * 0.5 - 1e-9
          }
    }
