package salsa.web

import org.scalajs.dom
import salsa.dsl.{Dancer, Foot}
import salsa.engine.{ActiveWave, FootModel, FootWave, Ripple, ScenePose, TimelinePlayer}
import salsa.web.three.{BufferGeometry, Group, Material, Mesh}
import scala.scalajs.js
import scala.scalajs.js.annotation.*

/** Three.js pieces only the foot wave needs (kept here, not in three/Three.scala). */
private object WaveThree:
  @js.native
  @JSImport("three", "RingGeometry")
  class RingGeometry(innerRadius: Double, outerRadius: Double, thetaSegments: Int) extends BufferGeometry

  @js.native
  @JSImport("three", "MeshBasicMaterial")
  class MeshBasicMaterial(parameters: js.Object) extends Material:
    var opacity: Double = js.native

/** Draws the foot waves (engine FootWave): a thin ring on the floor that grows out of the foot and fades, plus a soft
  * light disc under the foot that is strongest at the landing; both slightly oval along the foot, centred in the
  * middle of the footprint. One ring and one disc per foot, children of the dancer's root (so they take its position and
  * turn), made once and only shown, moved and faded while a wave runs.
  *
  * A pure view of the beat: show(...) draws exactly the state FootWave.active gives for that beat, so it is right
  * while playing, paused on a beat, scrubbing and at any tempo; the wave is strongest on the beat the foot lands.
  * Nothing is drawn for a static position (hide()).
  */
final class FootWaveView(leaderRoot: Group, followerRoot: Group):
  import WaveThree.*

  private val Height  = 0.006 // above floor (0), grid (0.001) and slot line (0.003)
  private val AcrossShare = 0.8
  private val AlongShare  = 1.35
  /** The centre, ahead of the ankle: the middle of the footprint (heel end to toe tip). */
  private val CentreZ = (FootModel.HeelZ + FootModel.ToeZ) / 2

  private final class Marks(root: Group, color: Int):
    private def material = MeshBasicMaterial(js.Dynamic.literal(color = color, transparent = true, opacity = 0.0, depthWrite = false, side = 2, toneMapped = false))
    private val ringMaterial = material
    private val discMaterial = material
    val ring: Mesh = Mesh(RingGeometry(0.84, 1.0, 48), ringMaterial)
    val disc: Mesh = Mesh(RingGeometry(0.0, 1.0, 48), discMaterial)
    for m <- Seq(ring, disc) do
      m.rotation.x = -math.Pi / 2
      m.visible = false
      root.add(m)
    disc.position.y = Height - 0.002

    def show(x: Double, z: Double, w: ActiveWave): Unit =
      val radius = Ripple.radius(w.progress)
      ring.position.set(x, Height, z)
      ring.scale.set(radius * AcrossShare, radius * AlongShare, 1.0)
      ringMaterial.opacity = w.intensity
      ring.visible = true
      val glow = Ripple.glow(w.progress, w.event.source)
      disc.position.set(x, Height - 0.002, z)
      disc.scale.set(radius * AcrossShare * 0.9, radius * AlongShare * 0.9, 1.0)
      discMaterial.opacity = glow
      disc.visible = glow > 0.0
    def hide(): Unit =
      ring.visible = false
      disc.visible = false

  private val marks: Map[(Dancer, Foot), Marks] =
    (for d <- Dancer.values; f <- Foot.values
     yield (d, f) -> Marks(if d == Dancer.Leader then leaderRoot else followerRoot, if d == Dancer.Leader then 0x9cc3ff else 0xffa3ab)).toMap

  def hide(): Unit =
    marks.values.foreach(_.hide())
    publish(Vector.empty, Double.NaN)

  /** Shows the waves at beat. Landings before the first dance beat (during the lead-in) and from the ending beat on
    * show none (see FootWave.active). The pose supplies where the feet are.
    */
  def show(player: TimelinePlayer, pose: ScenePose, beat: Double, endAt: Option[Double]): Unit =
    val from   = if player.leadIn.isDefined then 0.0 else Double.NegativeInfinity
    val until  = endAt.getOrElse(Double.PositiveInfinity)
    val active = FootWave.active(player.timeline, beat, from, until)
    marks.values.foreach(_.hide())
    for w <- active do
      val dancerPose = if w.event.dancer == Dancer.Leader then pose.leader else pose.follower
      val leg        = if w.event.foot == Foot.Left then dancerPose.leftLeg else dancerPose.rightLeg
      marks((w.event.dancer, w.event.foot)).show(leg.ankle.x, leg.ankle.z + CentreZ, w)
    publish(active, beat)

  /** For the browser console and automated checks: dom.window.salsaWaves = { beat, count, visibleRings, waves: [text] }. */
  private def publish(active: Vector[ActiveWave], beat: Double): Unit =
    val text = active.map { w =>
      val e = w.event
      e.dancer.toString + "." + e.foot + " count " + e.count + " " + e.source + " progress=" + (math.round(w.progress * 100) / 100.0).toString
    }
    dom.window.asInstanceOf[js.Dynamic].salsaWaves = js.Dynamic.literal(
      beat = beat, count = active.size, visibleRings = marks.values.count(_.ring.visible), waves = js.Array(text*))
