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
