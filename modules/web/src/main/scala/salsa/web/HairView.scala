package salsa.web

import salsa.dsl.Dancer
import salsa.engine.{HairPiece, HairStyle}
import salsa.web.three.*
import scala.scalajs.js
import scala.scalajs.js.Dynamic.literal

/** Puts the hair (engine HairStyle) on the Head bone of an SMPL-X dancer: children of the bone, so the hair follows the
  * head. Short hair for the leader, long straight hair for the follower. Added once per loaded GLB. */
object HairView:
  private def material(d: Dancer): Material =
    MeshStandardMaterial(literal(color = HairStyle.color(d), roughness = 0.75, metalness = 0.0))

  private def meshOf(piece: HairPiece, mat: Material): Mesh = piece match
    case HairPiece.Ellipsoid(c, r) =>
      val m = Mesh(SphereGeometry(1.0, 28, 20), mat)
      m.position.set(c.x, c.y, c.z)
      m.scale.set(r.x, r.y, r.z)
      m
    case HairPiece.Shell(c, r, theta, tilt) =>
      val geo = js.Dynamic.newInstance(js.constructorOf[SphereGeometry])(1.0, 36, 24, 0.0, 2 * math.Pi, 0.0, theta)
      val m = Mesh(geo.asInstanceOf[SphereGeometry], mat)
      mat.asInstanceOf[js.Dynamic].side = 2 // DoubleSide: the inside of the shell is visible at the hairline
      m.position.set(c.x, c.y, c.z)
      m.scale.set(r.x, r.y, r.z)
      m.rotation.x = tilt
      m
    case HairPiece.Crop(c, r, front, side, back) =>
      val nPhi = 64; val nTheta = 20
      val pos = js.Array[Double]()
      val idx = js.Array[Int]()
      for j <- 0 to nTheta; i <- 0 to nPhi do
        val phi  = 2 * math.Pi * i / nPhi // 0 = forehead (+z)
        val cf   = math.cos(phi)
        val edge = side + (if cf >= 0 then (front - side) * cf * cf else (back - side) * cf * cf)
        val th   = edge * j / nTheta
        pos.push(r.x * math.sin(th) * math.sin(phi), r.y * math.cos(th), r.z * math.sin(th) * math.cos(phi))
      for j <- 0 until nTheta; i <- 0 until nPhi do
        val a = j * (nPhi + 1) + i; val b = a + nPhi + 1
        idx.push(a, b, a + 1, a + 1, b, b + 1)
      val geo = BufferGeometry()
      val gd  = geo.asInstanceOf[js.Dynamic]
      gd.setAttribute("position", js.Dynamic.newInstance(js.constructorOf[BufferAttribute])(js.Dynamic.newInstance(js.Dynamic.global.Float32Array)(pos), 3))
      gd.setIndex(idx)
      geo.computeVertexNormals()
      val m = Mesh(geo, mat)
      mat.asInstanceOf[js.Dynamic].side = 2
      m.position.set(c.x, c.y, c.z)
      m
    case HairPiece.Curtain(top, bottom, halfWidth, thickness, backZ) =>
      val h = top - bottom
      val m = Mesh(SphereGeometry(1.0, 24, 18), mat)
      // a stretched ellipsoid: straight sides, rounded bottom
      m.scale.set(halfWidth, h / 2, thickness / 2)
      m.position.set(0, (top + bottom) / 2, backZ)
      m

  /** Adds the hair to the dancer's Head bone (once). Returns true when the hair is on the head. */
  def attach(dancerNode: Object3D, d: Dancer): Boolean =
    var head: Option[js.Dynamic] = None
    var already = false
    dancerNode.asInstanceOf[js.Dynamic].traverse { (o: js.Dynamic) =>
      val n = o.name.asInstanceOf[String].replaceAll("_\\d+$", "")
      if o.isBone.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false) && n == "Head" && head.isEmpty then head = Some(o)
      if n == "Hair" then already = true
    }
    if already then true
    else head.exists { h =>
      val g = Group()
      g.name = "Hair"
      val mat = material(d)
      HairStyle.pieces(d).foreach(p => g.add(meshOf(p, mat)))
      h.asInstanceOf[Object3D].add(g)
      true
    }
