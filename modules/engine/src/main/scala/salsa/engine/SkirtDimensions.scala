package salsa.engine

/** Dimensions of the follower's skirt (see salsa.web.Mannequin). A truncated cone: the top is at the hips, the
  * bottom flares out. The top radius matches the hip box half width (BoxGeometry(0.3, ...) in Mannequin), so the
  * skirt top sits flush with the hips instead of narrowing to a point. The bottom radius and height are unchanged
  * from the former ConeGeometry(0.26, 0.42).
  */
object SkirtDimensions:
  /** Was 0 (the tip of the cone). */
  val OldTopRadius: Double = 0.0
  /** Hip box width 0.30 m, so half of it. */
  val SkirtTopRadius: Double = 0.15
  val SkirtBottomRadius: Double = 0.26
  val SkirtHeight: Double = 0.42
  val SkirtSegments: Int = 20

  /** Half width of the oval top ring, side to side (dancer-local x): the former top radius, as wide as her hips. */
  val SkirtTopHalfWidth: Double = SkirtTopRadius
  /** Half depth of the oval top ring, front to back (dancer-local z): the follower's oval torso depth
    * (TorsoShape.Follower.halfDepth, 0.105 m). Her hip box is 0.18 m deep (half depth 0.09 m).
    */
  val SkirtTopHalfDepth: Double = TorsoShape.Follower.halfDepth

  /** Height fraction of a skirt vertex: 0 at the hem (y = -SkirtHeight / 2), 1 at the top ring (y = +SkirtHeight / 2). */
  def heightFraction(y: Double): Double = math.max(0.0, math.min(1.0, y / SkirtHeight + 0.5))

  /** Half width (side to side) of the skirt cross-section at height fraction t: linear from the hem circle to the top. */
  def halfWidthAt(t: Double): Double = SkirtBottomRadius + (SkirtTopHalfWidth - SkirtBottomRadius) * t

  /** Half depth (front to back) of the skirt cross-section at height fraction t: linear from the hem circle to the top. */
  def halfDepthAt(t: Double): Double = SkirtBottomRadius + (SkirtTopHalfDepth - SkirtBottomRadius) * t

  /** Moves a vertex (x, y, z) of the circular truncated cone CylinderGeometry(SkirtTopRadius, SkirtBottomRadius,
    * SkirtHeight) onto the oval skirt: at its height the front-to-back coordinate is scaled from the cone's circle to
    * the ellipse (halfWidthAt(t), halfDepthAt(t)); the side-to-side coordinate is unchanged because the cone's radius
    * is already halfWidthAt(t). The hem (t = 0) stays the circle of radius SkirtBottomRadius.
    */
  def ovalVertex(x: Double, y: Double, z: Double): (Double, Double, Double) =
    val t = heightFraction(y)
    (x, y, z * halfDepthAt(t) / halfWidthAt(t))

  // ---------- the shorter skirt (Marko, 2026-12-15): only the hem is raised ----------

  /** The share of the former length (SkirtHeight) the skirt keeps: the hem ends 22 % higher, just above the knee. The top
    * ring and the waistband stay exactly where they were; the skirt is the same cone cut off higher (same flare).
    */
  val SkirtLengthShare: Double = 0.78
  /** The skirt's length now (m), from the unchanged top ring down to the raised hem. */
  val SkirtLength: Double = SkirtHeight * SkirtLengthShare
  /** Height fraction (of the former cone) where the hem lies now. */
  val HemFraction: Double = 1.0 - SkirtLengthShare
  /** The hem radius: the former cone's radius at the new hem (the flare is unchanged). */
  val SkirtHemRadius: Double = halfWidthAt(HemFraction)
  /** The skirt mesh's centre moves up by this much (relative to the former centre), so the top ring stays in place. */
  val SkirtCentreRaise: Double = (SkirtHeight - SkirtLength) / 2

  /** ovalVertex for a vertex of the shorter cone CylinderGeometry(SkirtTopRadius, SkirtHemRadius, SkirtLength) (y about
    * its own centre): the same oval as the former skirt at the same height.
    */
  def shortOvalVertex(x: Double, y: Double, z: Double): (Double, Double, Double) =
    val (ox, _, oz) = ovalVertex(x, y + SkirtCentreRaise, z)
    (ox, y, oz)
