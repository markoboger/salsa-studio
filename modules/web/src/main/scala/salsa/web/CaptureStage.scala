package salsa.web

import salsa.dsl.{CapturedFigure, Dancer, Foot, Hand, Vec2}
import salsa.engine.{ArmChain, AttractorSite, CaptureAlignment, CaptureStagePolicy, CoupleOffset, DancerAlignGizmo, HoldAttractors, MotionFootprints, SoleMark, Vec3}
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

  private final case class Loaded(scene: Object3D, wrappers: Map[Dancer, Object3D],
      mixers: Seq[(String, Object3D, AnimationClip, AnimationMixer)], animations: Seq[String])
  private val loaded  = mutable.Map.empty[String, Loaded]
  private val failed  = mutable.Map.empty[String, String]
  private val loading = mutable.Set.empty[String]
  private var lruOrder: Vector[String] = Vector.empty
  private var shown: Option[CapturedFigure] = None
  private var lastAlignedAsset: Option[String] = None
  private var lastAlignedMirrored: Boolean = false
  private var clipTime = 0.0

  private var topHidden = false
  private var leaderShown = true
  private var followerShown = true
  private var alignment: CaptureAlignment = CaptureAlignment.Zero
  private var painOffset: CoupleOffset = CoupleOffset.Zero

  /** Sets per-dancer world-floor alignment offsets (dx, dz) applied uniformly to each dancer's 3D rig and soles. */
  def setAlignment(a: CaptureAlignment): Unit =
    if a != alignment then
      alignment = a
      applyAlignment()

  /** Sets the static clip-wide pain-optimized couple offset (applied beneath manual alignment shifts). */
  def setPainOffset(o: CoupleOffset): Unit =
    if o != painOffset then
      painOffset = o
      applyAlignment()

  private def applyFullSole(d: Dancer, raw: SoleMark): SoleMark =
    alignment.of(d).applyTo(painOffset.applyToSole(d, raw))

  private def applyAlignment(): Unit =
    val mirrored = root.scale.x < 0
    loaded.values.foreach { l =>
      l.wrappers.foreach { (d, w) =>
        val (ptx, ptz, pyaw) = painOffset.localTransformForStage(d, mirrored)
        val manual = alignment.of(d).localOffsetForStage(mirrored)
        w.rotation.y = pyaw
        w.position.set(ptx + manual.x, 0.0, ptz + manual.z)
      }
    }
    root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
  /** The Both / Leader / Follower visibility buttons: shows or hides each captured dancer (its node named Leader /
    * Follower). The top view still hides both.
    */
  def setDancerVisibility(leader: Boolean, follower: Boolean): Unit =
    leaderShown = leader
    followerShown = follower
    applyDancerVisibility()
  private def applyDancerVisibility(): Unit =
    loaded.values.foreach { l =>
      l.scene.getObjectByName("Leader").foreach(_.visible = leaderShown)
      l.scene.getObjectByName("Follower").foreach(_.visible = followerShown)
    }

  /** Top view: the captured dancers are hidden so only the footprints show. */
  def hideForTopView(on: Boolean): Unit =
    topHidden = on
    if on then root.visible = false

  /** Enforces that at most the active asset's scene is visible under root (never leaving stale mannequins). */
  private def syncVisibleScene(activeAsset: Option[String]): Unit =
    val activeScene = activeAsset.flatMap(loaded.get).map(_.scene)
    val children = root.asInstanceOf[js.Dynamic].children.asInstanceOf[js.Array[Object3D]]
    var i = 0
    while i < children.length do
      val ch = children(i)
      ch.visible = activeScene.exists(_ eq ch)
      i += 1

  private def disposeObject3D(obj: Object3D): Unit =
    obj.asInstanceOf[js.Dynamic].traverse((o: js.Dynamic) => {
      val geo = o.geometry
      if !js.isUndefined(geo) && geo != null && js.typeOf(geo.dispose) == "function" then geo.dispose()
      val mat = o.material
      if !js.isUndefined(mat) && mat != null then
        val mats = if js.Array.isArray(mat) then mat.asInstanceOf[js.Array[js.Dynamic]] else js.Array(mat)
        mats.foreach { m =>
          if m != null then
            for k <- Seq("map", "normalMap", "roughnessMap", "metalnessMap", "emissiveMap", "aoMap") do
              val tex = m.selectDynamic(k)
              if !js.isUndefined(tex) && tex != null && js.typeOf(tex.dispose) == "function" then tex.dispose()
            if js.typeOf(m.dispose) == "function" then m.dispose()
        }
    })

  private def evictIfNeeded(): Unit =
    val keep = shown.map(_.clip.asset)
    val (kept, evicted) = CaptureStagePolicy.evictLru(lruOrder, keep, CaptureStagePolicy.MaxCachedScenes)
    lruOrder = kept
    evicted.foreach { a =>
      loaded.remove(a).foreach { l =>
        l.scene.visible = false
        root.asInstanceOf[js.Dynamic].remove(l.scene)
        disposeObject3D(l.scene)
      }
      soleMeshCache.remove(a)
      soleSamples.keys.filter(_._1 == a).toVector.foreach(soleSamples.remove)
      painFrameCache.keys.filter(_._1 == a).toVector.foreach(painFrameCache.remove)
      soleTrajectories.keys.filter(_._1 == a).toVector.foreach(soleTrajectories.remove)
      stanceCache.keys.filter(_._1 == a).toVector.foreach(stanceCache.remove)
      steppingStanceCache.keys.filter(_._1 == a).toVector.foreach(steppingStanceCache.remove)
      startPoses.keys.filter(_._1 == a).toVector.foreach(startPoses.remove)
    }

  /** Shows a captured figure's GLB (loading it once), or hides every GLB with None (the mannequins are shown). */
  def show(captured: Option[CapturedFigure]): Unit =
    shown = captured
    captured match
      case None =>
        root.visible = false
        syncVisibleScene(None)
      case Some(c) =>
        root.visible = !topHidden
        val asset = c.clip.asset
        if !loaded.contains(asset) && !failed.contains(asset) && !loading.contains(asset) then load(c)
        if loaded.contains(asset) then lruOrder = CaptureStagePolicy.touchLru(lruOrder, asset)
        syncVisibleScene(Some(asset))
        val mir = c.controls.mirrored
        root.scale.set(if mir then -1 else 1, 1, 1)
        if !lastAlignedAsset.contains(asset) || lastAlignedMirrored != mir then
          lastAlignedAsset = Some(asset)
          lastAlignedMirrored = mir
          applyAlignment()

  /** Poses the shown GLB at a clip time (seconds into the captured video). */
  def update(time: Double): Unit =
    clipTime = time
    current.foreach(_.mixers.foreach(_._4.setTime(time)))

  // ---- loop closure (engine LoopClosure) ----
  private final case class BonePose(q: (Double, Double, Double, Double), p: (Double, Double, Double))
  private val startPoses = mutable.Map.empty[(String, Long), Vector[Vector[BonePose]]]
  /** Blend weight of the last frame (0 = capture unchanged), for the headless checks. */
  var loopBlend: Double = 0.0

  private def bonePose(b: js.Dynamic): BonePose =
    val q = b.quaternion; val p = b.position
    BonePose((q.x.asInstanceOf[Double], q.y.asInstanceOf[Double], q.z.asInstanceOf[Double], q.w.asInstanceOf[Double]),
      (p.x.asInstanceOf[Double], p.y.asInstanceOf[Double], p.z.asInstanceOf[Double]))

  private def slerp(a: (Double, Double, Double, Double), b0: (Double, Double, Double, Double), t: Double): (Double, Double, Double, Double) =
    var d = a._1 * b0._1 + a._2 * b0._2 + a._3 * b0._3 + a._4 * b0._4
    val b = if d < 0 then { d = -d; (-b0._1, -b0._2, -b0._3, -b0._4) } else b0
    val r =
      if d > 0.9995 then (a._1 + (b._1 - a._1) * t, a._2 + (b._2 - a._2) * t, a._3 + (b._3 - a._3) * t, a._4 + (b._4 - a._4) * t)
      else
        val th = math.acos(math.min(1.0, d)); val s = math.sin(th)
        val (wa, wb) = (math.sin((1 - t) * th) / s, math.sin(t * th) / s)
        (a._1 * wa + b._1 * wb, a._2 * wa + b._2 * wb, a._3 * wa + b._3 * wb, a._4 * wa + b._4 * wb)
    val n = math.sqrt(r._1 * r._1 + r._2 * r._2 + r._3 * r._3 + r._4 * r._4)
    (r._1 / n, r._2 / n, r._3 / n, r._4 / n)

  /** The bones of both dancers in a fixed order (per dancer armature, traverse order). */
  private def orderedBones(l: Loaded): Vector[Vector[js.Dynamic]] =
    l.mixers.toVector.map((_, armature, _, _) => bonesOf(armature).toVector)

  /** Poses the shown GLB at clip time, and when the playback loops a range, blends the last counts before the loop end
    * towards the pose at the loop start (LoopClosure), so the endless loop has no jump at the seam.
    * loop: (clip time of the loop start, clip time of the loop end, seconds per count); None = no closure.
    */
  def updateLooped(time: Double, loop: Option[(Double, Double, Double)]): Unit =
    update(time)
    loopBlend = 0.0
    for
      l <- current
      (start, end, spc) <- loop
      if end > start && spc > 0 && time > start
    do
      val length = (end - start) / spc
      val w = salsa.engine.LoopClosure.weight((time - start) / spc, length)
      if w > 0 then
        val asset = shown.get.clip.asset
        val key   = (asset, math.round(start * 1000))
        val bones = orderedBones(l)
        val target = startPoses.getOrElseUpdate(key, {
          l.mixers.foreach(_._4.setTime(start))
          val t = bones.map(_.map(bonePose))
          l.mixers.foreach(_._4.setTime(time))
          t
        })
        for (bs, ts) <- bones.zip(target); (b, t) <- bs.zip(ts) do
          val cur = bonePose(b)
          val q   = slerp(cur.q, t.q, w)
          b.quaternion.set(q._1, q._2, q._3, q._4)
          // the hips carry the translation
          b.position.set(cur.p._1 + (t.p._1 - cur.p._1) * w, cur.p._2 + (t.p._2 - cur.p._2) * w, cur.p._3 + (t.p._3 - cur.p._3) * w)
        loopBlend = w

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
    GLTFLoader.withMeshopt().loadAsync(asset).toFuture.map { gltf =>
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
      Seq(Dancer.Leader, Dancer.Follower).foreach(d => gltf.scene.getObjectByName(d.toString).foreach(n => HairView.attach(n, d)))
      val wrappers = Seq(Dancer.Leader, Dancer.Follower).flatMap { d =>
        gltf.scene.getObjectByName(d.toString).toOption.flatMap { node =>
          val par = node.asInstanceOf[js.Dynamic].parent.asInstanceOf[js.UndefOr[Object3D]].toOption
          par.map { parentObj =>
            val w = Group()
            w.name = d.toString + "AlignWrapper"
            parentObj.add(w)
            w.add(node)
            d -> (w: Object3D)
          }
        }
      }.toMap
      if loaded.contains(asset) then
        disposeObject3D(gltf.scene)
      else
        root.add(gltf.scene)
        loaded(asset) = Loaded(gltf.scene, wrappers, mixers, names)
        lruOrder = CaptureStagePolicy.touchLru(lruOrder, asset)
        applyDancerVisibility()
        syncVisibleScene(shown.map(_.clip.asset))
        applyAlignment()
        evictIfNeeded()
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

  /** Placements (world anchor on the floor, facing yaw) of the captured leader and follower, from their Hips / Pelvis
    * bones and the line between the left and right hip joints; None while no GLB is shown. Used by the camera presets
    * while a capture plays (the procedural couple is not rendered then).
    */
  def dancerPlacements: Option[(salsa.dsl.Placement, salsa.dsl.Placement)] =
    current.flatMap { l =>
      root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
      val mirrorSign = if root.scale.x < 0 then -1.0 else 1.0
      def placement(name: String): Option[salsa.dsl.Placement] =
        l.mixers.find(_._1 == name).flatMap { (_, armature, _, _) =>
          val bones = bonesOf(armature)
          def bone(names: String*): Option[js.Dynamic] =
            bones.find(b => names.exists(n => { val bn = b.name.asInstanceOf[String].replaceAll("_\\d+$", ""); bn == n }))
          bone("Hips", "Pelvis").map { h =>
            val hp = worldPos(h)
            val yaw = (bone("LeftUpLeg", "LeftHip"), bone("RightUpLeg", "RightHip")) match
              case (Some(lb), Some(rb)) =>
                val a = worldPos(lb); val b = worldPos(rb)
                // the dancer's left points to its left: facing = left rotated by -90 degrees = (-lz, lx),
                // so yaw = atan2(-lz, lx) (same as dancerGizmoPoses); mirrored stages flip the left vector.
                val lx = (a.x - b.x) * mirrorSign; val lz = (a.z - b.z) * mirrorSign
                math.atan2(-lz, lx)
              case _ => 0.0
            salsa.dsl.Placement(Vec2(hp.x, hp.z), yaw)
          }
        }
      for lp <- placement("Leader"); fp <- placement("Follower") yield (lp, fp)
    }

  /** World position of one captured dancer's Hips/Pelvis bone (including any alignment shift). */
  def dancerWorldCenter(d: Dancer): Option[Vec3] =
    current.flatMap { l =>
      root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
      l.mixers.find(_._1 == d.toString).flatMap { (_, armature, _, _) =>
        val bones = bonesOf(armature)
        bones.find { b =>
          val bn = b.name.asInstanceOf[String].replaceAll("_\\d+$", "")
          bn == "Hips" || bn == "Pelvis"
        }.map(worldPos)
      }
    }

  /** Floor gizmo poses (world floor centre, facing yaw in Geometry.scala convention) for visible captured dancers. */
  def dancerGizmoPoses(leaderVisible: Boolean, followerVisible: Boolean): Vector[DancerAlignGizmo.DancerGizmoPose] =
    current.fold(Vector.empty) { l =>
      root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
      val mirrorSign = if root.scale.x < 0 then -1.0 else 1.0
      def poseOf(d: Dancer): Option[DancerAlignGizmo.DancerGizmoPose] =
        l.mixers.find(_._1 == d.toString).flatMap { (_, armature, _, _) =>
          val bones = bonesOf(armature)
          def bone(names: String*): Option[js.Dynamic] =
            bones.find(b => names.exists(n => { val bn = b.name.asInstanceOf[String].replaceAll("_\\d+$", ""); bn == n }))
          bone("Hips", "Pelvis").map { h =>
            val hp = worldPos(h)
            val yaw = (bone("LeftUpLeg", "LeftHip"), bone("RightUpLeg", "RightHip")) match
              case (Some(lb), Some(rb)) =>
                val a  = worldPos(lb); val b = worldPos(rb)
                val lx = (a.x - b.x) * mirrorSign
                val lz = (a.z - b.z) * mirrorSign
                math.atan2(-lz, lx)
              case _ => 0.0
            DancerAlignGizmo.DancerGizmoPose(d, Vec2(hp.x, hp.z), yaw)
          }
        }
      Vector(
        Option.when(leaderVisible)(poseOf(Dancer.Leader)).flatten,
        Option.when(followerVisible)(poseOf(Dancer.Follower)).flatten
      ).flatten
    }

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
    leaderVisible = current.flatMap(_.scene.getObjectByName("Leader").toOption).forall(n => n.visible && root.visible),
    followerVisible = current.flatMap(_.scene.getObjectByName("Follower").toOption).forall(n => n.visible && root.visible),
    loopBlend = loopBlend,
    error = shown.flatMap(c => failed.get(c.clip.asset)).getOrElse(""),
    visibleScenes = {
      val ch = root.asInstanceOf[js.Dynamic].children.asInstanceOf[js.Array[Object3D]]
      var n = 0; var i = 0
      while i < ch.length do { if ch(i).visible then n += 1; i += 1 }
      if root.visible then n else 0
    },
    cachedScenes = loaded.size,
    loadedAssets = js.Array(loaded.keys.toSeq.sorted*)
  )

  // ---- foot markers: the soles of the captured feet, sampled once per frame of the clip ----

  /** Per dancer and foot: the centre of the rendered sole and the foot direction, for one frame. */
  private final case class FootSample(sole: Vec3, yaw: Double)
  private val soleSamples = mutable.Map.empty[(String, Boolean), (Vector[Map[(String, String), FootSample]], Double)]
  private val painFrameCache = mutable.Map.empty[(String, Boolean), Vector[(Double, Map[AttractorSite, Vec3], Vec3, Vec3)]]
  private val soleTrajectories = mutable.Map.empty[(String, Boolean), (Map[(Dancer, Foot), Vector[SoleMark]], Double)]
  private val stanceCache = mutable.Map.empty[(String, Boolean, Long, Long), Map[(Dancer, Foot), SoleMark]]
  private val steppingStanceCache = mutable.Map.empty[(String, Boolean, Dancer, Foot, Long, Long, Long), SoleMark]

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

  /** Rendered foot pose (world): true longitudinal axis from 2D XZ PCA over all shoe/foot vertices (disambiguated
    * heel -> toe with ankle/toe joints), bounding-box midpoint along that axis, and minimum vertex Y.
    */
  private def soleSample(sm: SoleMesh, side: String, ankle: Option[Vec3], toe: Option[Vec3]): FootSample =
    val verts = sm.feet(side)
    val n = verts.length
    val p = js.Dynamic.newInstance(js.constructorOf[Vector3])()
    val posAttr = sm.mesh.geometry.attributes.position
    val pts = new Array[(Double, Double, Double)](n)
    var i = 0
    while i < n do
      val v = verts(i)
      p.fromBufferAttribute(posAttr, v)
      sm.mesh.applyBoneTransform(v, p)
      sm.mesh.localToWorld(p)
      pts(i) = (p.x.asInstanceOf[Double], p.y.asInstanceOf[Double], p.z.asInstanceOf[Double])
      i += 1
    val mark = MotionFootprints.footSoleMarkFromVertices(pts.toIndexedSeq, ankle, toe)
    FootSample(Vec3(mark.center.x, mark.soleY, mark.center.z), mark.yaw)

  private def boneIn(armature: Object3D, name: String): Option[js.Dynamic] =
    bonesOf(armature).find { b => val n = b.name.asInstanceOf[String]; n == name || n.startsWith(name + "_") }

  private def worldPos(b: js.Dynamic): Vec3 =
    val p = js.Dynamic.newInstance(js.constructorOf[Vector3])()
    b.getWorldPosition(p)
    Vec3(p.x.asInstanceOf[Double], p.y.asInstanceOf[Double], p.z.asInstanceOf[Double])

  /** Samples the feet of every frame of the shown GLB (the mixers are set back to the shown clip time afterwards). */
  private def samplesOf(asset: String, l: Loaded): (Vector[Map[(String, String), FootSample]], Double) =
    soleSamples.getOrElseUpdate((asset, root.scale.x < 0), {
      val fps    = shown.map(_.clip.fps).getOrElse(30.0)
      val frames = l.mixers.map(_._3.duration).maxOption.fold(1)(d => math.round(d * fps).toInt + 1)
      val meshes = soleMeshes(asset, l)
      val wasVisible = l.scene.visible
      l.scene.visible = true
      l.wrappers.values.foreach { w => w.position.set(0.0, 0.0, 0.0); w.rotation.y = 0.0 }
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
          val ankle = boneIn(armature, side + "Foot").map(worldPos)
          val toe   = boneIn(armature, side + "ToeBase").map(worldPos)
          (dancer, side) -> soleSample(sm, side, ankle, toe)
        ).toMap
      }
      l.mixers.foreach(_._4.setTime(clipTime))
      l.scene.visible = wasVisible
      applyAlignment()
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
            (d, f) -> applyFullSole(d, SoleMark(Vec2(s.x, s.z), sa.yaw + dy * t, s.y))
          case _ => (d, f) -> applyFullSole(d, SoleMark(Vec2(0, 0), 0))
      ).toMap
    }

  /** Ground-contact stance sole marks of the four feet for a beat at beatTime (seconds into the clip).
    * Anchors each foot to its actual stationary floor contact around the beat rather than sampling mid-swing.
    */
  private def trajectoriesOf(asset: String, l: Loaded): (Map[(Dancer, Foot), Vector[SoleMark]], Double) =
    val mirrored = root.scale.x < 0
    soleTrajectories.getOrElseUpdate((asset, mirrored), {
      val (samples, fps) = samplesOf(asset, l)
      val map = (for d <- Seq(Dancer.Leader, Dancer.Follower); f <- Seq(Foot.Left, Foot.Right) yield
        val side = if f == Foot.Left then "Left" else "Right"
        val key  = (d.toString, side)
        val traj = samples.map(frame =>
          frame.get(key) match
            case Some(s) => SoleMark(Vec2(s.sole.x, s.sole.z), s.yaw, s.sole.y)
            case None    => SoleMark(Vec2(0.0, 0.0), 0.0, 0.0)
        )
        (d, f) -> traj
      ).toMap
      (map, fps)
    })

  private def rawStanceSoleMarks(asset: String, l: Loaded, beatTime: Double, secondsPerCount: Double): Map[(Dancer, Foot), SoleMark] =
    val mirrored = root.scale.x < 0
    val cacheKey = (asset, mirrored, math.round(beatTime * 1000.0), math.round(secondsPerCount * 1000.0))
    stanceCache.getOrElseUpdate(cacheKey, {
      val (trajs, fps) = trajectoriesOf(asset, l)
      trajs.map { case ((d, f), traj) =>
        (d, f) -> MotionFootprints.stanceSoleAtBeat(traj, fps, beatTime, secondsPerCount)
      }
    })

  def stanceSoleMarks(beatTime: Double, secondsPerCount: Double): Option[Map[(Dancer, Foot), SoleMark]] =
    current.map { l =>
      val raw = rawStanceSoleMarks(shown.get.clip.asset, l, beatTime, secondsPerCount)
      raw.map { case ((d, f), stance) => (d, f) -> applyFullSole(d, stance) }
    }

  /** Stepping-foot-aware landed stance sole mark for a known stepping foot on beatTime (using prevBeatTime to detect
    * late departures that lifted off just after beatTime and landed at a new spot).
    */
  def steppingStanceSoleMark(
      dancer: Dancer,
      foot: Foot,
      beatTime: Double,
      secondsPerCount: Double,
      prevBeatTime: Double
  ): Option[SoleMark] =
    current.map { l =>
      val asset    = shown.get.clip.asset
      val mirrored = root.scale.x < 0
      val key = (
        asset, mirrored, dancer, foot,
        math.round(beatTime * 1000.0), math.round(secondsPerCount * 1000.0), math.round(prevBeatTime * 1000.0)
      )
      val raw = steppingStanceCache.getOrElseUpdate(key, {
        val (trajs, fps) = trajectoriesOf(asset, l)
        val prevRaw = rawStanceSoleMarks(asset, l, prevBeatTime, secondsPerCount).get((dancer, foot))
        trajs.get((dancer, foot)) match
          case Some(traj) => MotionFootprints.steppingStanceSoleAtBeat(traj, fps, beatTime, secondsPerCount, prevRaw)
          case None       => SoleMark(Vec2(0.0, 0.0), 0.0, 0.0)
      })
      applyFullSole(dancer, raw)
    }

  private def localToWorldPos(b: js.Dynamic, x: Double, y: Double, z: Double): Vec3 =
    val p = js.Dynamic.newInstance(js.constructorOf[Vector3])(x, y, z)
    b.localToWorld(p)
    Vec3(p.x.asInstanceOf[Double], p.y.asInstanceOf[Double], p.z.asInstanceOf[Double])

  private def boneMapOfArmature(armature: Object3D): Map[String, js.Dynamic] =
    val m = mutable.Map.empty[String, js.Dynamic]
    bonesOf(armature).foreach { b =>
      val raw  = b.name.asInstanceOf[String]
      val base = raw.replaceAll("_\\d+$", "")
      if !m.contains(base) then m(base) = b
    }
    m.toMap

  /** Samples uncorrected world-space [[AttractorSite]] positions and Leader/Follower torso centers across the given
    * clip timestamps (seconds). Temporarily zeroes wrapper transforms and restores the current clipTime afterwards.
    * Results are cached per (asset, mirrored).
    */
  def samplePainPoseFrames(sampleTimes: Vector[Double]): Option[Vector[(Double, Map[AttractorSite, Vec3], Vec3, Vec3)]] =
    current.map { l =>
      val asset    = shown.get.clip.asset
      val mirrored = root.scale.x < 0
      painFrameCache.getOrElseUpdate((asset, mirrored), {
        val boneMaps: Map[Dancer, Map[String, js.Dynamic]] =
          l.mixers.flatMap { (name, armature, _, _) =>
            val dOpt = if name == "Leader" then Some(Dancer.Leader) else if name == "Follower" then Some(Dancer.Follower) else None
            dOpt.map(d => d -> boneMapOfArmature(armature))
          }.toMap
        def armChainOf(bm: Map[String, js.Dynamic], side: Hand): Option[ArmChain] =
          val p = if side == Hand.Left then "Left" else "Right"
          for
            u <- bm.get(p + "Arm")
            f <- bm.get(p + "ForeArm")
            h <- bm.get(p + "Hand")
          yield ArmChain(worldPos(u), worldPos(f), worldPos(h))
        def sitePosOf(d: Dancer, site: AttractorSite): Option[Vec3] =
          boneMaps.get(d).flatMap { bm =>
            if site.isUpperArm then
              val side = if site == AttractorSite.LeaderRightUpperArmOuter then Hand.Right else Hand.Left
              armChainOf(bm, side).map { ch =>
                if site == AttractorSite.LeaderRightUpperArmOuter then HoldAttractors.leaderElbowMagnet(ch)
                else HoldAttractors.followerElbowMagnet(ch)
              }
            else
              val a = AttractorSite.anchorOf(site)
              bm.get(a.boneName)
                .map(b => localToWorldPos(b, a.localOffset.x, a.localOffset.y, a.localOffset.z))
                .orElse(bm.get(a.fallbackBoneName).map(b => localToWorldPos(b, a.fallbackOffset.x, a.fallbackOffset.y, a.fallbackOffset.z)))
          }
        def torsoOf(d: Dancer): Vec3 =
          boneMaps.get(d).flatMap { bm =>
            bm.get("Hips").orElse(bm.get("Pelvis")).map(worldPos).orElse {
              for la <- bm.get("LeftArm"); ra <- bm.get("RightArm") yield worldPos(la).lerp(worldPos(ra), 0.5)
            }
          }.getOrElse(Vec3(Double.NaN, Double.NaN, Double.NaN))

        val wasVisible = l.scene.visible
        l.scene.visible = true
        l.wrappers.values.foreach { w => w.position.set(0.0, 0.0, 0.0); w.rotation.y = 0.0 }
        val out = sampleTimes.map { t =>
          l.mixers.foreach(_._4.setTime(t))
          root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
          val sites = AttractorSite.All.flatMap(site => sitePosOf(site.dancer, site).map(p => site -> p)).toMap
          (t, sites, torsoOf(Dancer.Leader), torsoOf(Dancer.Follower))
        }
        l.mixers.foreach(_._4.setTime(clipTime))
        l.scene.visible = wasVisible
        applyAlignment()
        out
      })
    }
