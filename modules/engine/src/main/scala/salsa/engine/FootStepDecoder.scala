package salsa.engine

import salsa.dsl.*

/** Sequence-level decoding of the stepping foot of a captured dancer on the salsa count grid.
  *
  * The per-count kinematic guess (which sole moved farther since the previous count) is noisy: the stance marks lag the
  * beat, dancers travel so both feet move, and on many YouTube training clips the count grid is not calibrated to the
  * music. Salsa footwork, however, follows the default footstep rule (FootstepRule: Leader L-R-L on 1-2-3 and R-L-R on
  * 5-6-7, Follower mirrored) and alternates feet from step to step, with only rare genuine exceptions.
  *
  * The decoder therefore finds the lowest-cost foot sequence over all step counts from beat 0 up to the end of the bar
  * on screen (Viterbi):
  *  - emission: minus the sole displacement of that foot since the previous count (capped), so the foot that moved is
  *    cheaper;
  *  - rule prior: a penalty for choosing the foot the rule does not expect on that count;
  *  - alternation: a penalty for stepping twice in a row with the same foot.
  * A genuine exception (same foot twice, or the other foot) survives only when the kinematic evidence is strong enough
  * to outweigh the penalties. Pause counts (4 and 8) carry no step and are skipped, so alternation continues across them.
  */
object FootStepDecoder:
  /** Displacement (m) above which more movement no longer lowers a foot's emission cost. */
  val EvidenceCap: Double = 0.6
  /** Metres of displacement that equal one cost unit. */
  val EvidenceScale: Double = 0.2
  /** Cost of choosing the foot the default footstep rule does not expect. */
  val RulePenalty: Double = 2.0
  /** Cost of stepping with the same foot as on the previous step count. */
  val RepeatPenalty: Double = 0.5

  private def isStep(k: Int): Boolean = FootstepRule.numberOfCount(MotionFootprints.countOf(k)).isDefined

  private def expected(dancer: Dancer, k: Int): Foot =
    FootstepRule.numberOfCount(MotionFootprints.countOf(k)).map(n => FootstepRule.expectedFoot(dancer, n))
      .getOrElse(if dancer == Dancer.Leader then Foot.Left else Foot.Right)

  /** Kinematic evidence that `foot` stepped on beat `k`: its sole displacement since beat k - 1 (0 on beat 0). */
  def evidence(k: Int, foot: Foot, soleAt: (Foot, Int) => SoleMark): Double =
    if k <= 0 then 0.0 else (soleAt(foot, k).center - soleAt(foot, k - 1).center).length

  /** The decoded stepping foot of every step count from beat 0 to `lastBeat` (inclusive); pause counts are absent. */
  def decode(dancer: Dancer, lastBeat: Int, soleAt: (Foot, Int) => SoleMark): Map[Int, Foot] =
    val steps = (0 to math.max(-1, lastBeat)).filter(isStep).toVector
    if steps.isEmpty then Map.empty
    else
      val feet = Vector(Foot.Left, Foot.Right)
      def localCost(k: Int, f: Foot): Double =
        val ev = -math.min(evidence(k, f, soleAt), EvidenceCap) / EvidenceScale
        ev + (if f == expected(dancer, k) then 0.0 else RulePenalty)
      var cost: Map[Foot, Double] = feet.map(f => f -> localCost(steps.head, f)).toMap
      val back = Vector.newBuilder[Map[Foot, Foot]]
      for i <- 1 until steps.size do
        val k  = steps(i)
        val nc = scala.collection.mutable.Map.empty[Foot, Double]
        val bk = scala.collection.mutable.Map.empty[Foot, Foot]
        for f <- feet do
          // ties prefer the alternating predecessor, then the rule's foot
          val preds = feet.sortBy(p => (if p == f then RepeatPenalty else 0.0, if p == expected(dancer, steps(i - 1)) then 0 else 1))
          val bestP = preds.minBy(p => cost(p) + (if p == f then RepeatPenalty else 0.0))
          nc(f) = localCost(k, f) + cost(bestP) + (if bestP == f then RepeatPenalty else 0.0)
          bk(f) = bestP
        cost = nc.toMap
        back += bk.toMap
      val backs = back.result()
      val last  = steps.size - 1
      var f = feet.minBy(x => (cost(x), if x == expected(dancer, steps(last)) then 0 else 1))
      val out = scala.collection.mutable.Map.empty[Int, Foot]
      var i = last
      while i >= 0 do
        out(steps(i)) = f
        if i > 0 then f = backs(i - 1)(f)
        i -= 1
      out.toMap

  /** The decoded stepping foot on beat `k` (None on a pause count). */
  def footAt(dancer: Dancer, k: Int, lastBeat: Int, soleAt: (Foot, Int) => SoleMark): Option[Foot] =
    if !isStep(k) then None else decode(dancer, math.max(k, lastBeat), soleAt).get(k)
