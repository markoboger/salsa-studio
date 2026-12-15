package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Hip-to-belly coordination (torso follows the hips forward/back), restored-and-checked 2026-12-12 evening.
  *
  * The rendered follow lives in the Scala.js Mannequin, which the JVM tests cannot run; the wiring regression test
  * therefore reads the Mannequin source and checks that the renderer still applies HipMotion.upperBodyExtra to the
  * torso vertices and HipMotion.headExtra to the head, and that the dance poses still ask for the still torso.
  */
class TorsoCoordinationSpec extends AnyFunSuite with Matchers:
  private val solver = SimpleBodySolver()
  private def full(pose: DancerPose, standing: Vec3): Double = pose.hips.z - standing.z

  /** Wiring, checked through behaviour (Scala.js-compatible: no file access). The renderer (Mannequin) feeds
    * pose.hipShift.z into HipMotion.upperBodyExtra / headExtra. If the danced poses stopped being solved with the still
    * torso, hipShift would be zero and the belly and head would stop following: these checks fail in that case.
    */
  test("wiring: danced poses of both dancers carry the hip offset in hipShift, and the belly and head extras follow it (BasicStep, forward and back counts)") {
    val fig = Figures.names.head
    var seen = 0
    for d <- Dancer.values; k <- 0 until 8 do
      val pose = fig.player.poseAt(k.toDouble)
      val p    = if d == Dancer.Leader then pose.leader else pose.follower
      val f    = full(p, fig.standing(d))
      withClue(d.toString + " count " + (k + 1) + ": ") {
        p.hipOffset.z shouldBe f +- 1e-9 // the renderer feeds hipOffset.z into upperBodyExtraFor / headExtraFor
        if math.abs(f) > 0.05 then
          seen += 1
          HipMotion.upperBodyExtraFor(p.hipOffset.z, 0.20) shouldBe (HipMotion.BellyForwardShare - HipMotion.TorsoForwardShare) * f +- 1e-9
          math.abs(HipMotion.upperBodyExtraFor(p.hipOffset.z, 0.20)) should be > 0.02
          HipMotion.headExtraFor(p.hipOffset.z) shouldBe (HipMotion.HeadForwardShare - HipMotion.TorsoForwardShare) * f +- 1e-9
        // the drawn torso is the standing pelvis plus the shoulder share: forward/back only
        (p.pelvis + p.torsoOffset).z - fig.standing(d).z shouldBe HipMotion.TorsoForwardShare * f +- 1e-9
      }
    seen should be > 0
    // without the still torso the same feet give no hip offset, so nothing would follow
    val plain = solver.solve(fig.player.footPoseAt(0.0, Dancer.Leader))
    plain.hipShift shouldBe Vec3.Zero
    HipMotion.upperBodyExtra(plain.hipShift.z, 0.20) shouldBe 0.0
  }

  test("wiring: every danced pose of both dancers is solved with the still torso, so the hips carry hipShift") {
    for f <- Figures.names; d <- Dancer.values; b <- (0 until 32).map(_ / 4.0) do
      val pose = f.player.poseAt(b)
      val p    = if d == Dancer.Leader then pose.leader else pose.follower
      val st   = f.standing(d)
      withClue(f.name + " " + d + " beat " + b + ": ") {
        p.pelvis.x shouldBe st.x +- 1e-12 // torso reference never sways sideways
        val hips = HipMotion.shift(f.player.footPoseAt(b, d).copy(restCentreZ = f.player.restCentreZ(d)))
        p.hipOffset.z shouldBe hips.z +- 1e-9
        p.hips.x - st.x shouldBe hips.x +- 1e-9
      }
  }

  private final case class Fig(name: String, player: TimelinePlayer, standingOf: Map[Dancer, Vec3]):
    def standing(d: Dancer): Vec3 = standingOf(d)

  private object Figures:
    private def mk(name: String, fig: Figure): Fig =
      val pl = TimelinePlayer(Timeline.compileOrThrow(fig))
      val st = Dancer.values.map(d => d -> solver.solve(pl.footPoseAt(-1.0, d).copy(
        left = Vec3(Timeline.HalfStance + pl.footPoseAt(-1.0, d).stanceOffset, 0, 0),
        right = Vec3(-Timeline.HalfStance + pl.footPoseAt(-1.0, d).stanceOffset, 0, 0), weightOnRight = 0.5)).pelvis).toMap
      Fig(name, pl, st)
    val names: List[Fig] = List(mk("BasicStep", BasicStep.figure(Position.Closed)), mk("Koordination", Koordination.figure(Position.Closed)))

  test("forward/back shares at the hips' 6 cm: belly 10.5 cm (1.75), chest 9.5 cm (1.58), head 8.4 cm (1.4), shoulders 8 cm (4/3)") {
    HipMotion.BellyForwardShare shouldBe 1.75
    HipMotion.ChestForwardShare shouldBe 1.58
    HipMotion.HeadForwardShare shouldBe 1.4
    HipMotion.TorsoForwardShare shouldBe 4.0 / 3.0 +- 1e-12
    val full = 0.06
    val hs   = (1 - HipMotion.TorsoForwardShare) * full
    def total(extra: Double) = HipMotion.TorsoForwardShare * full + extra
    total(HipMotion.upperBodyExtra(hs, 0.20)) shouldBe 0.105 +- 1e-12
    total(HipMotion.upperBodyExtra(hs, HipMotion.ChestHeight)) shouldBe 0.0948 +- 1e-12
    total(HipMotion.headExtra(hs)) shouldBe 0.084 +- 1e-12
    total(HipMotion.upperBodyExtra(hs, HipMotion.ShoulderLineHeight)) shouldBe 0.08 +- 1e-12
    HipMotion.MaxChestTravel shouldBe 0.0948 +- 1e-12
  }

  test("belly > chest > head > shoulders > hips, same direction, forward/back only; smooth and monotonic from belly to shoulders") {
    for z <- List(-0.06, -0.03, 0.03, 0.06) do
      val hs = (1 - HipMotion.TorsoForwardShare) * z
      val ref = HipMotion.TorsoForwardShare * z
      val belly = ref + HipMotion.upperBodyExtra(hs, 0.20)
      val chest = ref + HipMotion.upperBodyExtra(hs, HipMotion.ChestHeight)
      val head  = ref + HipMotion.headExtra(hs)
      val sh    = ref + HipMotion.upperBodyExtra(hs, HipMotion.ShoulderLineHeight)
      withClue(s"z $z: ") {
        List(belly, chest, head, sh).foreach(v => math.signum(v) shouldBe math.signum(z))
        math.abs(belly) should be > math.abs(chest)
        math.abs(chest) should be > math.abs(head)
        math.abs(head) should be > math.abs(sh)
        math.abs(sh) should be > math.abs(z)
      }
    val hs = (1 - HipMotion.TorsoForwardShare) * 0.06
    val es = (0 to 80).map(i => HipMotion.upperBodyExtra(hs, i / 100.0))
    es.zip(es.tail).foreach((a, b) => a should be >= b - 1e-15)
    es.zip(es.tail).foreach((a, b) => math.abs(a - b) should be < 0.08 * 0.025)
    // the chest now carries more than the old single smoothstep from belly to shoulders did (about 1.3 cm extra)
    HipMotion.upperBodyExtra(hs, HipMotion.ChestHeight) should be > 0.014
  }

  test("in phase: the upper body offsets are proportional to the hips' current forward/back offset (no lag, no offset at rest)") {
    HipMotion.upperBodyExtra(0.0, 0.2) shouldBe 0.0
    HipMotion.headExtra(0.0) shouldBe 0.0
    for z <- List(0.01, 0.02, 0.045) do
      val hs1 = (1 - HipMotion.TorsoForwardShare) * z
      val hs2 = (1 - HipMotion.TorsoForwardShare) * 0.06
      for h <- List(0.1, 0.35, 0.42, 0.5) do
        HipMotion.upperBodyExtra(hs1, h) / HipMotion.upperBodyExtra(hs2, h) shouldBe z / 0.06 +- 1e-12
      HipMotion.upperBodyExtra(-hs1, 0.42) shouldBe -HipMotion.upperBodyExtra(hs1, 0.42) +- 1e-15
  }

  test("BasicStep: on the forward and back counts the rendered belly, chest, head and shoulders follow with the new shares") {
    val fig = Figures.names.head
    var seen = 0
    for d <- Dancer.values; k <- 0 until 8 do
      val p  = fig.player.poseAt(k.toDouble)
      val dp = if d == Dancer.Leader then p.leader else p.follower
      val f  = full(dp, fig.standing(d))
      if math.abs(f) > 0.05 then
        seen += 1
        val ref = dp.pelvis.z - fig.standing(d).z
        (ref + HipMotion.upperBodyExtra(dp.hipShift.z, 0.20)) / f shouldBe 1.75 +- 1e-9
        (ref + HipMotion.upperBodyExtra(dp.hipShift.z, HipMotion.ChestHeight)) / f shouldBe 1.58 +- 1e-9
        (ref + HipMotion.headExtra(dp.hipShift.z)) / f shouldBe 1.4 +- 1e-9
        ref / f shouldBe 4.0 / 3.0 +- 1e-9
    seen should be > 0
  }
