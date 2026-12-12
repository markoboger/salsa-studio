package salsa.engine

/** Parquet checkerboard on the floor: the 0.24 m grid cells, each filled with wood planks whose grain runs in one
  * direction. The grain of a cell is turned 90° against its four neighbours, and neighbouring cells also differ
  * slightly in tone, so the checkerboard reads mainly through the grain direction plus a subtle tone shift.
  *
  * Cell indices (i, j) count from the grid's minimum corner (x = z = -size/2): cell i spans
  * x in [-size/2 + i*cell, -size/2 + (i+1)*cell], likewise j for z. Pure logic; the drawing is in the web module.
  */
object ParquetFloor:
  /** Grid line coordinates along one axis: -size/2, -size/2 + cell, ..., +size/2 (divisions + 1 values). */
  def lineCoordinates(grid: GridSpec): Vector[Double] =
    Vector.tabulate(grid.divisions + 1)(k => -grid.size / 2 + k * grid.cellSize)

  /** Index of the cell that contains the coordinate; a point exactly on a line belongs to the cell on its + side.
    * Clamped to the grid.
    */
  def cellIndex(coord: Double, grid: GridSpec): Int =
    val k = math.floor((coord + grid.size / 2) / grid.cellSize + 1e-9).toInt
    math.max(0, math.min(grid.divisions - 1, k))

  /** 0 for "light" cells, 1 for "dark" cells. */
  def parity(i: Int, j: Int): Int = math.floorMod(i + j, 2)

  /** Rotation of the plank texture inside the cell, in degrees: 0 (planks along x) or 90 (planks along z). */
  def rotationDeg(i: Int, j: Int): Int = if parity(i, j) == 0 then 0 else 90

  /** Tone factor multiplied onto the base wood colour. */
  def tint(i: Int, j: Int): Double = if parity(i, j) == 0 then LightTint else DarkTint

  val LightTint: Double = 1.0
  /** Subtle: about 8 % darker than the light cells. */
  val DarkTint: Double = 0.92

  /** Base wood colour (sRGB bytes): a medium oak, clearly lighter than the dark shoes (0x222222). */
  val BaseRgb: (Int, Int, Int) = (184, 140, 94)

  /** sRGB colour of cell (i, j) before the grain is drawn. */
  def cellColor(i: Int, j: Int): (Int, Int, Int) =
    val t = tint(i, j)
    def c(v: Int): Int = math.max(0, math.min(255, math.round(v * t).toInt))
    (c(BaseRgb._1), c(BaseRgb._2), c(BaseRgb._3))
