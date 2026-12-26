package salsa.engine

/** Pure visibility, footprint-activation, and LRU scene-cache rules for the 3D dancer stages.
  *
  * Ensures that at most one dancer stage (CaptureStage, SmplxDslStage, or procedural Mannequins) is visible at a time,
  * that captured footprints remain visible whenever a clothed captured figure is shown (including extra PromptHMR clips
  * viewed while BodyModel.SmplxClothed is selected), and that CaptureStage bounds its cached Three.js GLB scenes.
  */
object CaptureStagePolicy:
  val MaxCachedScenes: Int = 8

  /** True when the procedural clothed SMPL-X stage should be visible: only when BodyModel.SmplxClothed is active
    * AND no captured GLB figure is currently replacing it.
    */
  def showsSmplxDsl(model: BodyModel, hasCaptured: Boolean): Boolean =
    model == BodyModel.SmplxClothed && !hasCaptured

  /** True when the plain procedural mannequins should be visible: only in Mannequin mode with no active capture. */
  def showsProceduralMannequins(model: BodyModel, hasCaptured: Boolean): Boolean =
    model.showsMannequins && !hasCaptured

  /** True when captured floor footprints should be rendered for the active captured figure: any clothed body model
    * (FlowHMR Capture, PromptHMR Capture, or SMPL-X Clothed showing an extra PromptHMR clip).
    */
  def showsCaptureFootprints(model: BodyModel, hasCaptured: Boolean): Boolean =
    hasCaptured && (
      model == BodyModel.FlowHmrClothedCapture ||
      model == BodyModel.PromptHmrClothedCapture ||
      model == BodyModel.SmplxClothed
    )

  /** Moves key to the most-recently-used end of the LRU order (oldest first, newest last). */
  def touchLru(order: Vector[String], key: String): Vector[String] =
    order.filterNot(_ == key) :+ key

  /** Evicts the oldest non-protected keys until at most maxEntries remain.
    * Returns (remainingOrder, evictedKeys).
    */
  def evictLru(order: Vector[String], keep: Option[String], maxEntries: Int = MaxCachedScenes): (Vector[String], Vector[String]) =
    val limit = math.max(1, maxEntries)
    if order.size <= limit then (order, Vector.empty)
    else
      val evicted = Vector.newBuilder[String]
      var cur = order
      while cur.size > limit do
        cur.indexWhere(k => !keep.contains(k)) match
          case -1 =>
            return (cur, evicted.result())
          case idx =>
            evicted += cur(idx)
            cur = cur.patch(idx, Nil, 1)
      (cur, evicted.result())
