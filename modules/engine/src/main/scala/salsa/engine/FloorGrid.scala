package salsa.engine

/** Size of the floor grid. */
final case class GridSpec(size: Double, divisions: Int):
  def cellSize: Double = size / divisions

/** The floor grid under the dancers: same overall extent and centre as before, but each cell is a square whose
  * side is one foot length. Cell = one foot length, orientation only; feet are not aligned to lines.
  */
object FloorGrid:
  /** The grid as it was before: GridHelper(10, 20), centred on the origin. */
  val OriginalSize: Double = 10.0

  /** Foot (shoe) length of the mannequin, heel to toe. Leader and follower use the same mannequin, so the
    * leader's foot length is the common one. The mannequin builds its shoe from this constant.
    */
  val FootLength: Double = 0.24

  /** divisions = round(originalSize / footLength); the size is adjusted to divisions * footLength so that every
    * cell is exactly one foot length.
    */
  def fit(originalSize: Double, footLength: Double): GridSpec =
    require(footLength > 0, "foot length must be positive")
    val divisions = math.max(1, math.round(originalSize / footLength).toInt)
    GridSpec(divisions * footLength, divisions)

  val default: GridSpec = fit(OriginalSize, FootLength)
