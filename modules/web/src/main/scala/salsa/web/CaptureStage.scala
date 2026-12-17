package salsa.web

import salsa.dsl.{CapturedFigure, Dancer, Foot, Vec2}
import salsa.engine.{SoleMark, Vec3}
import salsa.web.three.*
import scala.collection.mutable
import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.scalajs.js.Dynamic.literal

/** The capture models of the main viewer in the studio's own Three.js scene: the GLBs (GVHMR rig, stand-in, SMPL-X,
  * SMPL-H) are loaded on first use and cached, only the chosen one is visible, and its two AnimationMixers (one per
  * dancer, rooted at the dancer's armature when it has one) are set to the clip time of the unified count clock every
  * frame (setTime, never the mixers' own clock). A GLB that is missing or broken is reported in status, nothing throws.
  */
final class CaptureStage(scene: Scene):
  private val root = Group()
  root.name = "CaptureStage"
  root.visible = false
  scene.add(root)

  private final case class Loaded(scene: Object3D, mixers: Seq[(String, Object3D, AnimationClip, AnimationMixer)],
      animations: Seq[String])
  private val loaded  = mutable.Map.empty[String, Loaded]
  private val failed  = mutable.Map.empty[String, String]
  private val loading = mutable.Set.empty[String]
  private var shown: Option[CapturedFigure] = None
  private var clipTime = 0.0

  /** Shows a captured figure's GLB (loading it once), or hides every GLB with None (the mannequins are shown). */
  def show(captured: Option[CapturedFigure]): Unit =
    shown = captured
    captured match
      case None => root.visible = false
      case Some(c) =>
        root.visible = true
        val asset = c.clip.asset
        if !loaded.contains(asset) && !failed.contains(asset) && !loading.contains(asset) then load(c)
        loaded.foreach((a, l) => l.scene.visible = a == asset)
        root.scale.set(if c.controls.mirrored then -1 else 1, 1, 1)

  /** Poses the shown GLB at a clip time (seconds into the captured video). */
  def update(time: Double): Unit =
    clipTime = time
    current.foreach(_.mixers.foreach(_._4.setTime(time)))

  /** The shown GLB is loaded and posed. */
  def ready: Boolean = current.isDefined

  private def current: Option[Loaded] = shown.flatMap(c => loaded.get(c.clip.asset))

  /** loading, ready, missing (with the reason) or hidden. */
  def state: String = shown.fold("hidden") { c =>
    val a = c.clip.asset
    if loaded.contains(a) then "ready" else if failed.contains(a) then "missing" else "loading"
  }

  private def load(c: CapturedFigure): Unit =
    val asset = c.clip.asset
    loading += asset
    GLTFLoader().loadAsync(asset).toFuture.map { gltf =>
      val names = gltf.animations.toSeq.map(_.name)
      val mixers = Seq(Dancer.Leader, Dancer.Follower).flatMap { d =>
        val animation = c.clip.animationOf(d)
        gltf.animations.find(_.name == animation).map { clip =>
          val dancer   = animation.stripSuffix("Capture")
          val armature = gltf.scene.getObjectByName(dancer).getOrElse(gltf.scene)
          val mixer    = AnimationMixer(armature)
          mixer.clipAction(clip).play()
          (dancer, armature, clip, mixer)
        }
      }
      if mixers.isEmpty then throw IllegalStateException(s"no LeaderCapture/FollowerCapture animation in ${asset}")
      gltf.scene.visible = shown.exists(_.clip.asset == asset)
      root.add(gltf.scene)
      loaded(asset) = Loaded(gltf.scene, mixers, names)
      loading -= asset
      mixers.foreach(_._4.setTime(clipTime))
    }.recover { case e =>
      loading -= asset
      failed(asset) = Option(e.getMessage).getOrElse(e.toString)
    }

  private def bonesOf(o: Object3D): Seq[js.Dynamic] =
    val out = js.Array[js.Dynamic]()
    o.asInstanceOf[js.Dynamic].traverse((x: js.Dynamic) =>
      if x.isBone.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false) then out.push(x))
    out.toSeq

  /** Bones and animated bones of each dancer of the shown GLB (headless checks). */
  /** World bounding box (min xyz, max xyz) of the shown capture dancers, skinning applied (headless checks). */
  def bounds(): js.Array[Double] =
    root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
    val box = js.Dynamic.newInstance(js.constructorOf[Box3])()
    box.setFromObject(root, true)
    js.Array(box.min.x, box.min.y, box.min.z, box.max.x, box.max.y, box.max.z).map(_.asInstanceOf[Double])

  def rig(): js.Dynamic =
    val r = literal()
    current.foreach(_.mixers.foreach { (dancer, armature, clip, _) =>
      val tracks  = clip.asInstanceOf[js.Dynamic].tracks.asInstanceOf[js.Array[js.Dynamic]].toSeq
      val tracked = tracks.map(_.name.asInstanceOf[String].takeWhile(_ != '.')).toSet
      val bones   = bonesOf(armature).map(_.name.asInstanceOf[String]).distinct
      r.updateDynamic(dancer)(literal(bones = bones.size, animatedBones = bones.count(tracked.contains), tracks = tracks.size))
    })
    r

  /** Quaternions of every bone and the first bone's position, of both dancers: changes whenever the pose changes. */
  def pose(): js.Array[Double] =
    val out = js.Array[Double]()
    current.foreach(_.mixers.foreach { (_, armature, _, _) =>
      val bones = bonesOf(armature)
      bones.foreach { b =>
        val q = b.quaternion
        out.push(q.x.asInstanceOf[Double], q.y.asInstanceOf[Double], q.z.asInstanceOf[Double], q.w.asInstanceOf[Double])
      }
      bones.headOption.foreach(h => out.push(h.position.x.asInstanceOf[Double], h.position.y.asInstanceOf[Double], h.position.z.asInstanceOf[Double]))
    })
    out

  def status: js.Dynamic = literal(
    state = state,
    asset = shown.fold("")(_.clip.asset),
    visible = root.visible,
    mirrored = root.scale.x < 0,
    clipTime = clipTime,
    animations = js.Array(current.fold(Seq.empty[String])(_.animations)*),
    dancers = js.Array(current.fold(Seq.empty[String])(_.mixers.map(_._1))*),
    error = shown.flatMap(c => failed.get(c.clip.asset)).getOrElse(""),
    loadedAssets = js.Array(loaded.keys.toSeq.sorted*)
  )

  // ---- foot markers: the soles of the captured feet, sampled once per frame of the clip ----

  /** Per dancer and foot: the centre of the rendered sole and the foot direction, for one frame. */
  private final case class FootSample(sole: Vec3, yaw: Double)
  private val soleSamples = mutable.Map.empty[String, (Vector[Map[(String, String), FootSample]], Double)]

  private final class SoleMesh(val mesh: js.Dynamic, val feet: Map[String, js.Array[Int]])
  private val soleMeshCache = mutable.Map.empty[String, Map[String, SoleMesh]]

  /** The shoe mesh of each dancer (the bare body mesh without shoes) and, per foot, its vertices (skin weight of the
    * foot and toe joints above 0.5).
    */
  private def soleMeshes(asset: String, l: Loaded): Map[String, SoleMesh] =
    soleMeshCache.getOrElseUpdate(asset, {
      val out = mutable.Map.empty[String, SoleMesh]
      l.mixers.foreach { (dancer, armature, _, _) =>
        val meshes = js.Array[js.Dynamic]()
        armature.asInstanceOf[js.Dynamic].traverse((o: js.Dynamic) =>
          if o.isSkinnedMesh.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false) then meshes.push(o))
        val shoes = meshes.find(_.name.asInstanceOf[String].startsWith(dancer + "Shoes"))
        val body  = meshes.find(_.name.asInstanceOf[String].startsWith(dancer + "Body")).orElse(meshes.headOption)
        shoes.orElse(body).foreach { m =>
          val bones = m.skeleton.bones.asInstanceOf[js.Array[js.Dynamic]]
          val g     = m.geometry
          val si    = g.attributes.skinIndex
          val sw    = g.attributes.skinWeight
          val n     = g.attributes.position.count.asInstanceOf[Int]
          val feet = Seq("Left", "Right").map { side =>
            val idx = js.Array[Int]()
            for v <- 0 until n do
              var w = 0.0
              for c <- 0 until 4 do
                val b  = si.getComponent(v, c).asInstanceOf[Int]
                val bn = bones(b).name.asInstanceOf[String].replaceAll("_\\d+$", "")
                if bn == side + "Foot" || bn == side + "ToeBase" then w += sw.getComponent(v, c).asInstanceOf[Double]
              if w > 0.5 then idx.push(v)
            side -> idx
          }.toMap
          out(dancer) = SoleMesh(m, feet)
        }
      }
      out.toMap
    })

  /** Centre (world) of the rendered sole: the centroid of the foot's vertices within 12 mm of its lowest vertex. */
  private def soleCentre(sm: SoleMesh, side: String): Vec3 =
    val pts = sm.feet(side).map { v =>
      val p = js.Dynamic.newInstance(js.constructorOf[Vector3])()
      p.fromBufferAttribute(sm.mesh.geometry.attributes.position, v)
      sm.mesh.applyBoneTransform(v, p)
      sm.mesh.localToWorld(p)
      (p.x.asInstanceOf[Double], p.y.asInstanceOf[Double], p.z.asInstanceOf[Double])
    }.toSeq
    if pts.isEmpty then Vec3(0, 0, 0)
    else
      val minY = pts.map(_._2).min
      val low  = pts.filter(_._2 < minY + 0.012)
      Vec3(low.map(_._1).sum / low.size, minY, low.map(_._3).sum / low.size)

  private def boneIn(armature: Object3D, name: String): Option[js.Dynamic] =
    bonesOf(armature).find { b => val n = b.name.asInstanceOf[String]; n == name || n.startsWith(name + "_") }

  private def worldPos(b: js.Dynamic): Vec3 =
    val p = js.Dynamic.newInstance(js.constructorOf[Vector3])()
    b.getWorldPosition(p)
    Vec3(p.x.asInstanceOf[Double], p.y.asInstanceOf[Double], p.z.asInstanceOf[Double])

  /** Samples the feet of every frame of the shown GLB (the mixers are set back to the shown clip time afterwards). */
  private def samplesOf(asset: String, l: Loaded): (Vector[Map[(String, String), FootSample]], Double) =
    soleSamples.getOrElseUpdate(asset, {
      val fps    = shown.map(_.clip.fps).getOrElse(30.0)
      val frames = l.mixers.map(_._3.duration).maxOption.fold(1)(d => math.round(d * fps).toInt + 1)
      val meshes = soleMeshes(asset, l)
      val wasVisible = l.scene.visible
      l.scene.visible = true
      val out = Vector.tabulate(frames) { f =>
        l.mixers.foreach(_._4.setTime(f / fps))
        root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
        l.mixers.foreach(m => m._2.asInstanceOf[js.Dynamic].traverse((o: js.Dynamic) =>
          if o.isSkinnedMesh.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false) then o.skeleton.update()))
        (for
          (dancer, armature, _, _) <- l.mixers
          side <- Seq("Left", "Right")
          sm   <- meshes.get(dancer)
        yield
          val sole = soleCentre(sm, side)
          val yaw = (boneIn(armature, side + "Foot"), boneIn(armature, side + "ToeBase")) match
            case (Some(foot), Some(toe)) =>
              val a = worldPos(foot); val t = worldPos(toe)
              math.atan2(t.x - a.x, t.z - a.z)
            case _ => 0.0
          (dancer, side) -> FootSample(sole, yaw)
        ).toMap
      }
      l.mixers.foreach(_._4.setTime(clipTime))
      l.scene.visible = wasVisible
      root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
      (out, fps)
    })

  /** The sole marks of the four feet of the shown capture at a clip time (None while it is not loaded). */
  def soleMarks(time: Double): Option[Map[(Dancer, Foot), SoleMark]] =
    current.map { l =>
      val asset = shown.get.clip.asset
      val (samples, fps) = samplesOf(asset, l)
      val x = math.max(0.0, math.min(samples.size - 1.0, time * fps))
      val i = math.min(samples.size - 2, math.floor(x).toInt).max(0)
      val t = if samples.size < 2 then 0.0 else x - i
      (for d <- Seq(Dancer.Leader, Dancer.Follower); f <- Seq(Foot.Left, Foot.Right) yield
        val side = if f == Foot.Left then "Left" else "Right"
        val key  = (d.toString, side)
        (samples(i).get(key), samples(math.min(i + 1, samples.size - 1)).get(key)) match
          case (Some(sa), Some(sb)) =>
            val s   = sa.sole.lerp(sb.sole, t)
            val dy  = math.atan2(math.sin(sb.yaw - sa.yaw), math.cos(sb.yaw - sa.yaw))
            (d, f) -> SoleMark(Vec2(s.x, s.z), sa.yaw + dy * t, s.y)
          case _ => (d, f) -> SoleMark(Vec2(0, 0), 0)
      ).toMap
    }
