package salsa.web

import org.scalajs.dom
import org.scalajs.dom.html
import salsa.engine.{GridSpec, ParquetFloor}
import salsa.web.three.{Mesh, MeshStandardMaterial, PlaneGeometry}
import scala.scalajs.js
import scala.scalajs.js.annotation.*

/** Three.js texture only the floor needs (kept here, not in three/Three.scala). */
@js.native
@JSImport("three", "CanvasTexture")
class CanvasTexture(canvas: html.Canvas) extends js.Object:
  var colorSpace: String  = js.native
  var anisotropy: Int     = js.native
  var needsUpdate: Boolean = js.native

/** The wooden parquet floor: one procedural texture over the grid extent, drawn cell by cell on the 0.24 m cells.
  * Each cell gets planks with grain; the plank direction is turned 90° against the four neighbours and the tone is
  * slightly different (ParquetFloor). Cell edges fall exactly on the grid lines.
  */
object ParquetFloorView:
  /** Texture pixels per cell. */
  val PixelsPerCell = 96
  /** Planks per cell (across the grain). */
  val PlanksPerCell = 3

  /** Deterministic pseudo random in [0, 1) from integer seeds. */
  private def rnd(a: Int, b: Int, c: Int): Double =
    var h = a * 374761393 + b * 668265263 + c * 1274126177
    h = (h ^ (h >>> 13)) * 1103515245
    h = h ^ (h >>> 16)
    (h & 0x7fffffff).toDouble / 2147483647.0

  private def rgb(c: (Int, Int, Int), f: Double): String =
    def k(v: Int) = math.max(0, math.min(255, math.round(v * f).toInt))
    s"rgb(${k(c._1)},${k(c._2)},${k(c._3)})"

  def canvas(grid: GridSpec): html.Canvas =
    val c = dom.document.createElement("canvas").asInstanceOf[html.Canvas]
    val px = PixelsPerCell
    val n = grid.divisions
    c.width = n * px
    c.height = n * px
    val g = c.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
    val plank = px.toDouble / PlanksPerCell
    for i <- 0 until n; j <- 0 until n do
      val base = ParquetFloor.cellColor(i, j)
      // canvas column = cell i (x grows to the right); canvas row grows downward while world z = -local y grows upward,
      // and the texture is flipped vertically on upload (flipY), so canvas row = cell j.
      val x0 = i * px.toDouble
      val y0 = j * px.toDouble
      g.save()
      g.beginPath()
      g.rect(x0, y0, px, px)
      g.clip()
      g.translate(x0 + px / 2.0, y0 + px / 2.0)
      if ParquetFloor.rotationDeg(i, j) == 90 then g.rotate(math.Pi / 2)
      g.translate(-px / 2.0, -px / 2.0)
      // planks run along local x
      for p <- 0 until PlanksPerCell do
        val y = p * plank
        val shade = 0.94 + 0.12 * rnd(i, j, p)          // each plank its own slight shade
        g.fillStyle = rgb(base, shade)
        g.fillRect(-1, y, px + 2, plank + 0.5)
        // grain: thin streaks along the plank, slightly darker or lighter
        for s <- 0 until 7 do
          val gy = y + plank * (s + 0.5) / 7.0 + (rnd(i * 7 + p, j, s) - 0.5) * plank / 9.0
          val light = rnd(i, j * 7 + p, s + 11) > 0.6
          g.strokeStyle = if light then "rgba(255,236,200,0.16)" else "rgba(70,40,15,0.13)"
          g.lineWidth = 0.8 + rnd(s, i, j) * 0.9
          g.beginPath()
          val segs = 6
          for k <- 0 to segs do
            val gx = -2 + (px + 4) * k / segs.toDouble
            val yy = gy + math.sin(k * 1.7 + rnd(i + s, j + p, k) * 6.28) * 1.1
            if k == 0 then g.moveTo(gx, yy) else g.lineTo(gx, yy)
          g.stroke()
        // butt joint between plank ends, placed differently per plank
        if p != 1 || rnd(i, j, 99) > 0.5 then
          val jx = px * (0.2 + 0.6 * rnd(p, i, j + 5))
          g.strokeStyle = "rgba(60,35,12,0.28)"
          g.lineWidth = 1.2
          g.beginPath()
          g.moveTo(jx, y)
          g.lineTo(jx, y + plank)
          g.stroke()
        // seam between planks
        g.strokeStyle = "rgba(55,32,12,0.30)"
        g.lineWidth = 1.0
        g.beginPath()
        g.moveTo(-1, y)
        g.lineTo(px + 1, y)
        g.stroke()
      g.restore()
      // thin seam on the cell border, centred on the grid line
      g.strokeStyle = "rgba(50,28,10,0.22)"
      g.lineWidth = 1.5
      g.strokeRect(x0, y0, px, px)
    c

  /** Floor mesh, same centre as the grid and exactly the grid's extent, lying at y = 0. */
  def mesh(grid: GridSpec): Mesh =
    val tex = CanvasTexture(canvas(grid))
    tex.colorSpace = "srgb"
    tex.anisotropy = 8
    val m = Mesh(
      PlaneGeometry(grid.size, grid.size),
      MeshStandardMaterial(js.Dynamic.literal(map = tex, roughness = 0.75, metalness = 0.0))
    )
    m.rotation.x = -math.Pi / 2
    m.name = "parquetFloor"
    m
