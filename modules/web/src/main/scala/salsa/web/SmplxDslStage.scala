package salsa.web

import salsa.dsl.{Dancer, Foot, Placement, Vec2}
import salsa.engine.{CaptureAlignment, DancerAlignGizmo, SoleMark}
import salsa.engine.{DancerPose, SmplxNeutral, SmplxPose, SmplxRetarget, SmplxSkeleton, Vec3, VideoBasicStep, VideoDrivenFrame, SmplxGrounding}
import salsa.web.three.*
import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.scalajs.js.Dynamic.literal

/** The procedural DSL figures on an SMPL-X Neutral body: Body "SMPL-X Neutral (DSL)" (salsa_basic_gvhmr_smplx.glb,
  * tinted with the mannequins' colours) or "SMPL-X Neutral (Clothed)" (salsa_basic_gvhmr_smplx_clothed.glb, its own
  * PBR clothing materials kept: tint = None). Its own copy of the GLB (loaded separately from the capture GLBs, no
  * AnimationMixer), whose two dancers are posed every frame from the DSL dancer poses through SmplxRetarget: the bones'
  * local rotations, the hips' position and the dancer's placement on the floor.
  *
  * A dancer node may hold several skinned meshes (body + clothes) bound to the same 55 SMPL-X bones; the bones are
  * looked up by name under the dancer (GLTFLoader suffixes duplicates with _1), so the skins' joint order does not
  * matter. A missing GLB (still being exported) leaves the stage in state "missing" with the error, nothing shown.
  */
final class SmplxDslStage(scene: Scene, tint: Option[(Int, Int)],
    asset: String = salsa.figures.CapturedFigures.basicStepSmplxClip.asset):
  private val root = Group()
  root.name = "SmplxDslStage:" + asset
  root.visible = false
  scene.add(root)

  private final case class Dancer(skeleton: SmplxSkeleton, node: Object3D, meshes: js.Array[js.Dynamic], bones: js.Array[js.Dynamic])
  private var dancers: Option[(Dancer, Dancer)] = None
  private var state     = "idle"
  private var error     = ""
  private var wanted    = false
  private var lastPoses: Option[(SmplxPose, SmplxPose)] = None
  private var videoDriven = false // the last frame came from VideoBasicStep (the video-driven Basic Step)
  private var lastVideoFrames: Option[(VideoDrivenFrame, VideoDrivenFrame)] = None
  private var alignment: CaptureAlignment = CaptureAlignment.Zero

  /** Per-dancer floor shift (video-driven BasicStep alignment), added to each dancer's placement. */
  def setAlignment(a: CaptureAlignment): Unit = alignment = a

  private def which(d: Dancer): salsa.dsl.Dancer =
    if dancers.exists(_._2 eq d) then salsa.dsl.Dancer.Follower else salsa.dsl.Dancer.Leader

  /** World position of a dancer's pelvis (headless checks; includes the alignment shift). */
  def dancerWorldCenter(dn: salsa.dsl.Dancer): Option[Vec3] =
    dancers.map { ds =>
      val d = if dn == salsa.dsl.Dancer.Leader then ds._1 else ds._2
      root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
      worldPos(d.bones(0))
    }

  /** Floor gizmo poses (pelvis on the floor, facing yaw) of the visible SMPL-X dancers. */
  def dancerGizmoPoses(leaderVisible: Boolean, followerVisible: Boolean): Vector[DancerAlignGizmo.DancerGizmoPose] =
    dancers.fold(Vector.empty) { ds =>
      root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
      Vector((ds._1, salsa.dsl.Dancer.Leader, leaderVisible), (ds._2, salsa.dsl.Dancer.Follower, followerVisible))
        .filter(_._3).map { (d, dn, _) =>
          val c = worldPos(d.bones(0))
          DancerAlignGizmo.DancerGizmoPose(dn, Vec2(c.x, c.z), d.node.rotation.y)
        }
    }

  /** Shows (loading on first use) or hides the SMPL-X dancers; each dancer can be hidden like a mannequin. */
  def show(on: Boolean, leaderShown: Boolean = true, followerShown: Boolean = true): Unit =
    wanted = on
    root.visible = on
    if on && state == "idle" then load()
    dancers.foreach { (l, f) => l.node.visible = leaderShown; f.node.visible = followerShown }

  private def isTrue(v: js.Dynamic): Boolean = v.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false)
  private def baseName(n: String): String = n.replaceAll("_\\d+$", "")

  private def load(): Unit =
    state = "loading"
    GLTFLoader.withMeshopt().loadAsync(asset).toFuture.map { gltf =>
      def dancer(name: String, skeleton: SmplxSkeleton, color: Option[Int]): Dancer =
        val node = gltf.scene.getObjectByName(name).getOrElse(throw IllegalStateException("no " + name + " in " + asset))
        val meshes = js.Array[js.Dynamic]()
        val byName = js.Dictionary[js.Dynamic]()
        node.asInstanceOf[js.Dynamic].traverse { (o: js.Dynamic) =>
          if isTrue(o.isSkinnedMesh) then meshes.push(o)
          if isTrue(o.isBone) then
            val n = baseName(o.name.asInstanceOf[String])
            if !byName.contains(n) then byName(n) = o
        }
        if meshes.isEmpty then throw IllegalStateException("no skinned mesh under " + name)
        val bones = js.Array[js.Dynamic]()
        skeleton.names.foreach { n =>
          bones.push(byName.getOrElse(n, throw IllegalStateException(name + " has no bone " + n + " in " + asset)))
        }
        meshes.foreach { m =>
          m.frustumCulled = false // the skinned meshes move far from their bind-pose bounds
          color.foreach { c => m.material.color.setHex(c); m.material.roughness = 0.6 }
        }
        Dancer(skeleton, node, meshes, bones)
      val l = dancer("Leader", SmplxNeutral.Leader, tint.map(_._1))
      val f = dancer("Follower", SmplxNeutral.Follower, tint.map(_._2))
      HairView.attach(l.node, salsa.dsl.Dancer.Leader)
      HairView.attach(f.node, salsa.dsl.Dancer.Follower)
      root.add(gltf.scene)
      dancers = Some((l, f))
      state = "ready"
    }.recover { case e =>
      state = "missing"
      error = Option(e.getMessage).getOrElse(e.toString)
    }

  /** Poses both SMPL-X dancers from the DSL dancer poses of this frame. */
  def update(leader: DancerPose, follower: DancerPose): Unit =
    if wanted then dancers.foreach { (l, f) =>
      val lp = SmplxRetarget.retarget(l.skeleton, leader)
      val fp = SmplxRetarget.retarget(f.skeleton, follower)
      place(l, leader.placement, lp)
      place(f, follower.placement, fp)
      lastPoses = Some((lp, fp))
      videoDriven = false
    }

  /** Poses both dancers from the video-driven Basic Step (VideoBasicStep: the GVHMR cycle's hips, legs, feet and upper
    * body, with the DSL's foot edits) at a count position (0 = count 1, cyclic); the DSL poses of the same moment are
    * retargeted too and handed over for the upper-body blend.
    */
  def updateVideoDriven(steps: VideoBasicStep, position: Double, leader: DancerPose, follower: DancerPose): Unit =
    if wanted then dancers.foreach { (l, f) =>
      val dsl = (SmplxRetarget.retarget(l.skeleton, leader), SmplxRetarget.retarget(f.skeleton, follower))
      val (lf, ff) = steps.frames(position, Some(dsl))
      place(l, lf.placement, SmplxGrounding.grounded(l.skeleton, lf.pose))
      place(f, ff.placement, SmplxGrounding.grounded(f.skeleton, ff.pose))
      lastPoses = Some((lf.pose, ff.pose))
      lastVideoFrames = Some((lf, ff))
      videoDriven = true
    }

  private def place(d: Dancer, placement: Placement, p: SmplxPose): Unit =
    val s = alignment.of(which(d))
    d.node.position.set(placement.anchor.x + s.dx, 0, placement.anchor.z + s.dz)
    d.node.rotation.y = placement.yaw
    var i = 0
    while i < d.bones.length do
      val b = d.bones(i)
      val o = if i == 0 then p.root else d.skeleton.offset(i)
      b.position.set(o.x, o.y, o.z)
      val q = p.local(i)
      b.quaternion.set(q.x, q.y, q.z, q.w)
      i += 1

  def ready: Boolean = state == "ready"

  private def each[A](f: (String, Dancer) => A): Seq[A] = dancers.toSeq.flatMap((l, fo) => Seq(f("Leader", l), f("Follower", fo)))

  private def materialsOf(m: js.Dynamic): js.Array[js.Dynamic] =
    if js.Array.isArray(m.material) then m.material.asInstanceOf[js.Array[js.Dynamic]] else js.Array(m.material)

  private def count(m: js.Dynamic): Int = m.geometry.attributes.position.count.asInstanceOf[Int]

  /** Per dancer: bones, meshes, vertices, materials, visibility (headless checks). */
  def rig(): js.Dynamic =
    val r = literal()
    each { (name, d) =>
      val body = d.meshes.reduce((a, b) => if count(a) >= count(b) then a else b)
      val mats = d.meshes.flatMap(m => materialsOf(m)).map { mat =>
        literal(name = mat.name, kind = mat.selectDynamic("type"), color = mat.color.getHex(),
          map = !js.isUndefined(mat.map) && mat.map != null)
      }
      r.updateDynamic(name)(literal(bones = d.bones.length, meshes = d.meshes.length,
        meshNames = d.meshes.map(_.name), skeletonBones = d.meshes.map(m => m.skeleton.bones.length),
        vertices = count(body), totalVertices = d.meshes.map(count).sum,
        skinned = d.meshes.forall(m => isTrue(m.isSkinnedMesh)),
        frustumCulled = d.meshes.exists(m => isTrue(m.frustumCulled)),
        visible = root.visible && d.node.visible, color = body.material.color.getHex(), materials = mats,
        tinted = tint.isDefined))
    }
    r

  /** Bone quaternions and hips positions of both dancers (changes whenever the pose changes). */
  def pose(): js.Array[Double] =
    val out = js.Array[Double]()
    each { (_, d) =>
      d.bones.foreach { b =>
        out.push(b.quaternion.x.asInstanceOf[Double], b.quaternion.y.asInstanceOf[Double], b.quaternion.z.asInstanceOf[Double], b.quaternion.w.asInstanceOf[Double])
      }
      val h = d.bones(0).position
      out.push(h.x.asInstanceOf[Double], h.y.asInstanceOf[Double], h.z.asInstanceOf[Double])
    }
    out

  /** World bounding box of each whole dancer node (all skinned meshes, bone transforms applied to every vertex) and
    * its hips' world position.
    */
  def bounds(): js.Dynamic =
    root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
    val r = literal()
    each { (name, d) =>
      val box = js.Dynamic.newInstance(js.constructorOf[Box3])()
      box.setFromObject(d.node, true)
      val hips = js.Dynamic.newInstance(js.constructorOf[Vector3])()
      d.bones(0).getWorldPosition(hips)
      r.updateDynamic(name)(literal(
        min = js.Array(box.min.x, box.min.y, box.min.z), max = js.Array(box.max.x, box.max.y, box.max.z),
        height = box.max.y.asInstanceOf[Double] - box.min.y.asInstanceOf[Double],
        hips = js.Array(hips.x, hips.y, hips.z)))
    }
    r

  def status: js.Dynamic = literal(state = state, visible = root.visible, error = error, asset = asset,
    tinted = tint.isDefined, finite = lastPoses.forall((a, b) => a.isFinite && b.isFinite),
    videoDrivenRetarget = wanted && videoDriven,
    videoWeightOnRight = lastVideoFrames.filter(_ => videoDriven).fold(js.Array[Double]())((a, b) => js.Array(a.weightOnRight, b.weightOnRight)))


  // ---- foot markers: the soles of the rendered shoes / feet of the video-driven Basic Step ----

  private final class SoleMesh(val mesh: js.Dynamic, val feet: Map[String, js.Array[Int]])
  private var soleMeshCache: Option[Map[String, SoleMesh]] = None
  private var soleSampleCache: Option[(VideoBasicStep, Vector[Map[(salsa.dsl.Dancer, Foot), SoleMark]])] = None
  private val SoleSteps: Int = 16 // samples per count

  private def soleMeshes(ds: (Dancer, Dancer)): Map[String, SoleMesh] =
    soleMeshCache.getOrElse {
      val out = Seq("Leader" -> ds._1, "Follower" -> ds._2).map { (name, d) =>
        val shoes = d.meshes.find(_.name.asInstanceOf[String].startsWith(name + "Shoes"))
        val body  = d.meshes.find(_.name.asInstanceOf[String].startsWith(name + "Body")).orElse(d.meshes.headOption)
        val m     = shoes.orElse(body).get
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
        name -> SoleMesh(m, feet)
      }.toMap
      soleMeshCache = Some(out)
      out
    }

  /** Centre of the rendered foot (world): halfway between the heel end and the toe tip of the foot along its
    * direction (ankle -> toe, seen from above), in the middle across it. Unlike the centroid of the sole vertices
    * (the lowest 12 mm), this is the centre of the footprint outline of FootprintShape, so the print's heel end lies
    * under the heel and its toe tip under the toes, also when the heel is raised (follower's shoes) and the sole
    * centroid moves towards the ball. y: the lowest vertex of the foot.
    */
  private def soleCentre(sm: SoleMesh, side: String, ankle: Option[Vec3], toe: Option[Vec3]): Vec3 =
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
      val dir = (ankle, toe) match
        case (Some(a), Some(t)) if math.hypot(t.x - a.x, t.z - a.z) > 1e-6 =>
          val l = math.hypot(t.x - a.x, t.z - a.z); ((t.x - a.x) / l, (t.z - a.z) / l)
        case _ => (0.0, 1.0)
      val (fx, fz) = dir
      val along  = pts.map(p => p._1 * fx + p._3 * fz)
      val across = pts.map(p => p._1 * -fz + p._3 * fx)
      val am = (along.min + along.max) / 2
      val cm = (across.min + across.max) / 2
      Vec3(am * fx + cm * -fz, minY, am * fz + cm * fx)

  private def worldPos(b: js.Dynamic): Vec3 =
    val p = js.Dynamic.newInstance(js.constructorOf[Vector3])()
    b.getWorldPosition(p)
    Vec3(p.x.asInstanceOf[Double], p.y.asInstanceOf[Double], p.z.asInstanceOf[Double])

  /** The sole marks of the four feet of the video-driven Basic Step at a count position (cyclic), sampled from the
    * rendered soles at SoleSteps positions per count and interpolated. The dancers are posed back as they were.
    */
  def videoSoles(steps: VideoBasicStep, position: Double): Option[Map[(salsa.dsl.Dancer, Foot), SoleMark]] =
    dancers.map { ds =>
      val applied = alignment
      alignment = CaptureAlignment.Zero // the cached soles are sampled unshifted; the shift is added below
      val samples = soleSampleCache.filter(_._1 eq steps).map(_._2).getOrElse {
        val meshes = soleMeshes(ds)
        val n      = 8 * SoleSteps
        val out = Vector.tabulate(n) { k =>
          val (lf, ff) = steps.frames(k.toDouble / SoleSteps)
          place(ds._1, lf.placement, SmplxGrounding.grounded(ds._1.skeleton, lf.pose))
          place(ds._2, ff.placement, SmplxGrounding.grounded(ds._2.skeleton, ff.pose))
          root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
          for d <- Seq(ds._1, ds._2); m <- d.meshes do m.skeleton.update()
          val acc = Seq.newBuilder[((salsa.dsl.Dancer, Foot), SoleMark)]
          for (name, d, dancer) <- Seq(("Leader", ds._1, salsa.dsl.Dancer.Leader), ("Follower", ds._2, salsa.dsl.Dancer.Follower)) do
            for (side, foot) <- Seq(("Left", Foot.Left), ("Right", Foot.Right)); sm <- meshes.get(name) do
              val aw = worldPos(d.bones(d.skeleton.index(side + "Foot")))
              val tw = worldPos(d.bones(d.skeleton.index(side + "ToeBase")))
              val s = soleCentre(sm, side, Some(aw), Some(tw))
              acc += (dancer, foot) -> SoleMark(Vec2(s.x, s.z), math.atan2(tw.x - aw.x, tw.z - aw.z), s.y)
          acc.result().toMap
        }
        // pose back
        alignment = applied
        lastVideoFrames match
          case Some((lf, ff)) =>
            place(ds._1, lf.placement, SmplxGrounding.grounded(ds._1.skeleton, lf.pose))
            place(ds._2, ff.placement, SmplxGrounding.grounded(ds._2.skeleton, ff.pose))
          case None => ()
        root.asInstanceOf[js.Dynamic].updateMatrixWorld(true)
        for d <- Seq(ds._1, ds._2); m <- d.meshes do m.skeleton.update()
        soleSampleCache = Some((steps, out))
        out
      }
      alignment = applied
      val n = samples.size
      val x = (((position % 8) + 8) % 8) * SoleSteps
      val i = math.floor(x).toInt % n
      val j = (i + 1) % n
      val t = x - math.floor(x)
      samples(i).map { (k, a) =>
        val b  = samples(j)(k)
        val dy = math.atan2(math.sin(b.yaw - a.yaw), math.cos(b.yaw - a.yaw))
        k -> applied.of(k._1).applyTo(SoleMark(a.center + (b.center - a.center) * t, a.yaw + dy * t, a.soleY + (b.soleY - a.soleY) * t))
      }
    }

object SmplxDslStage:
  /** The clothed SMPL-X Neutral GLB (leader: white shirt, black pants and shoes; follower: red dress), same skeleton. */
  val ClothedAsset: String = "mocap/salsa_basic_gvhmr_smplx_clothed.glb"
