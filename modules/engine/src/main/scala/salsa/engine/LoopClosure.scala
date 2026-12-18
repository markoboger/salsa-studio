package salsa.engine

/** Closes the loop of a captured motion that is played as an endless loop (the Crossbody Lead over the whole video, a
  * capture of the Basic Step over its range): the captured pose at the end of the loop usually differs from the pose at
  * its start, which makes a visible jump when the playback wraps.
  *
  * Over the last BlendCounts counts before the end of the loop, the captured pose is blended towards the pose at the
  * loop start (local joint rotations by slerp, the hips position linearly), with a smoothstep weight that is 0 at the
  * start of the blend and 1 exactly at the end. So the pose arrives at the start pose when the loop wraps, without a
  * jump, and the rest of the loop is the capture unchanged.
  */
object LoopClosure:
  /** Length of the blend before the loop end, in counts. */
  val BlendCounts: Double = 2.0

  def smoothstep(t: Double): Double =
    val u = math.max(0.0, math.min(1.0, t))
    u * u * (3 - 2 * u)

  /** Blend weight (0 = captured pose, 1 = start pose) at count position P of a loop of LENGTH counts
    * (P = 0 at the loop start; the loop wraps at LENGTH).
    */
  def weight(position: Double, length: Double, blendCounts: Double = BlendCounts): Double =
    if length <= 0 || position.isNaN then 0.0
    else
      val p     = ((position % length) + length) % length
      val blend = math.min(blendCounts, length / 2)
      if p <= length - blend then 0.0 else smoothstep((p - (length - blend)) / blend)
