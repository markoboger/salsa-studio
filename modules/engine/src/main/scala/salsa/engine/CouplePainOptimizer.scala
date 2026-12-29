package salsa.engine

import salsa.dsl.{Dancer, Hand, HandHold, Position, Vec2}

/** One sampled frame of a capture clip used by [[CouplePainOptimizer]] to evaluate clip-wide average magnet pain.
  *
  * All coordinates are uncorrected (pre-magnet, pre-alignment) world coordinates in metres.
  *
  * @param timeSec       Clip timestamp in seconds.
  * @param sites         Uncorrected world positions of the available [[AttractorSite]]s on Leader and Follower.
  * @param activePairs   Active [[MagnetPair]]s recognized for this frame from position/handhold annotations & detection.
  * @param leaderTorso   World position of Leader torso/pelvis center (used for collision guard).
  * @param followerTorso World position of Follower torso/pelvis center (used for collision guard and yaw pivot).
  * @param position      Recognized dance position for this frame, if any (Closed / HalfOpen allow closer torsos).
  */
final case class PainSample(
    timeSec: Double,
    sites: Map[AttractorSite, Vec3],
    activePairs: Set[MagnetPair],
    leaderTorso: Vec3,
    followerTorso: Vec3,
    position: Option[Position] = None
):
  def isEmbrace: Boolean =
    position.exists(p => p == Position.Closed || p == Position.HalfOpen) ||
      activePairs.exists(_.isBodyContact)

/** Static clip-wide horizontal relative placement of Follower with respect to Leader.
  *
  * Geometrically, Follower is rotated around the world floor pivot (pivotX, pivotZ) by yawRad (counter-clockwise
  * around +Y, Three.js convention) and shifted by (dx, dz) relative to Leader. When applied to the 3D stage, the
  * translation is split 50/50 ((-dx/2, -dz/2) on Leader and (+dx/2, +dz/2) on Follower) so the couple stays
  * centered on the floor while keeping every pairwise distance identical.
  */
final case class CoupleOffset(
    dx: Double = 0.0,
    dz: Double = 0.0,
    yawRad: Double = 0.0,
    pivotX: Double = 0.0,
    pivotZ: Double = 0.0
):
  def isZero: Boolean =
    math.abs(dx) < 1e-6 && math.abs(dz) < 1e-6 && math.abs(yawRad) < 1e-6

  def yawDeg: Double = math.toDegrees(yawRad)

  def shiftLength: Double = math.hypot(dx, dz)

  /** Leader half of the symmetric world floor translation. */
  def leaderShift: DancerShift =
    DancerShift(DancerAlignmentCodec.round(-dx * 0.5), DancerAlignmentCodec.round(-dz * 0.5))

  /** Follower half of the symmetric world floor translation. */
  def followerShift: DancerShift =
    DancerShift(DancerAlignmentCodec.round(dx * 0.5), DancerAlignmentCodec.round(dz * 0.5))

  /** Applies the relative transform (rotation around (pivotX, pivotZ) + (dx, dz)) to a Follower world point,
    * keeping Leader fixed (used for pairwise distance evaluation).
    */
  def transformFollowerRelative(p: Vec3): Vec3 =
    if isZero then p
    else
      val c  = math.cos(yawRad)
      val s  = math.sin(yawRad)
      val rx = p.x - pivotX
      val rz = p.z - pivotZ
      Vec3(pivotX + rx * c + rz * s + dx, p.y, pivotZ - rx * s + rz * c + dz)

  /** Applies the symmetric world-space stage transform to a dancer 2D floor point (x, z). */
  def applyToFloorPoint(dancer: Dancer, p: Vec2): Vec2 =
    if isZero then p
    else if dancer == Dancer.Leader then
      Vec2(p.x - dx * 0.5, p.z - dz * 0.5)
    else
      val c  = math.cos(yawRad)
      val s  = math.sin(yawRad)
      val rx = p.x - pivotX
      val rz = p.z - pivotZ
      Vec2(pivotX + rx * c + rz * s + dx * 0.5, pivotZ - rx * s + rz * c + dz * 0.5)

  /** Applies the symmetric stage transform to a floor [[SoleMark]] so footprints stay locked to the 3D dancers. */
  def applyToSole(dancer: Dancer, mark: SoleMark): SoleMark =
    if isZero then mark
    else
      val c = applyToFloorPoint(dancer, mark.center)
      val y = if dancer == Dancer.Follower then mark.yaw + yawRad else mark.yaw
      mark.copy(center = c, yaw = y)

  /** Returns (localTx, localTz, localYawRad) for a Three.js wrapper inside CaptureStage.root
    * (which mirrors via scale.x = -1 when mirrored = true).
    *
    * Setting wrapper.rotation.y = localYawRad and wrapper.position.set(localTx, 0, localTz) produces the exact
    * world transform of [[applyToFloorPoint]].
    */
  def localTransformForStage(dancer: Dancer, mirrored: Boolean): (Double, Double, Double) =
    if isZero then (0.0, 0.0, 0.0)
    else if dancer == Dancer.Leader then
      val lx = if mirrored then dx * 0.5 else -dx * 0.5
      val lz = -dz * 0.5
      (lx, lz, 0.0)
    else
      val ldx  = if mirrored then -dx * 0.5 else dx * 0.5
      val ldz  = dz * 0.5
      val lpx  = if mirrored then -pivotX else pivotX
      val lpz  = pivotZ
      val lyaw = if mirrored then -yawRad else yawRad
      val c    = math.cos(lyaw)
      val s    = math.sin(lyaw)
      val tx   = lpx + ldx - (lpx * c + lpz * s)
      val tz   = lpz + ldz - (-lpx * s + lpz * c)
      (tx, tz, lyaw)

object CoupleOffset:
  val Zero: CoupleOffset = CoupleOffset()

/** Outcome of running [[CouplePainOptimizer.optimize]] over a full capture clip. */
final case class PainOptimizationResult(
    offset: CoupleOffset,
    beforeAvgPainM: Double,
    afterAvgPainM: Double,
    sampleCount: Int,
    activeSampleCount: Int,
    beforeMinTorsoM: Double,
    afterMinTorsoM: Double
):
  def hasResult: Boolean      = activeSampleCount > 0
  def beforeAvgPainCm: Double = beforeAvgPainM * 100.0
  def afterAvgPainCm: Double  = afterAvgPainM * 100.0
  def painReductionM: Double  = math.max(0.0, beforeAvgPainM - afterAvgPainM)
  def painReductionCm: Double = painReductionM * 100.0

object PainOptimizationResult:
  val Empty: PainOptimizationResult = PainOptimizationResult(CoupleOffset.Zero, 0.0, 0.0, 0, 0, 0.0, 0.0)

/** Tuning parameters for clip-wide couple pain minimization. */
final case class PainOptimizerConfig(
    /** Maximum allowed horizontal translation radius (metres). */
    maxRadiusM: Double = 0.60,
    /** Maximum allowed static yaw adjustment (degrees, bounded small since mocap yaw is already good). */
    maxYawDeg: Double = 12.0,
    /** Light yaw regularization (metres of pain equivalent per degree) so small angles are preferred. */
    yawRegMPerDeg: Double = 0.001,
    /** Light translation regularization (dimensionless) to prefer smaller shifts in flat valleys. */
    shiftRegWeight: Double = 0.015,
    /** Soft outlier elbow (metres): distances above this contribute with half slope to the optimization objective. */
    huberDeltaM: Double = 0.35,
    /** Safe minimum horizontal torso-to-torso distance (metres) in Closed / HalfOpen embrace. */
    closedMinTorsoM: Double = 0.36,
    /** Safe minimum horizontal torso-to-torso distance (metres) in Open / non-embrace holds. */
    openMinTorsoM: Double = 0.44,
    /** Weight of the smooth interpenetration collision penalty. */
    collisionWeight: Double = 1.5,
    /** Minimum objective improvement (metres) required to move away from the zero offset. */
    minImprovementM: Double = 0.005
)

object PainOptimizerConfig:
  val Default: PainOptimizerConfig = PainOptimizerConfig()

/** Minimizes average magnet "pain" across an entire capture clip to find one static, clip-wide relative placement
  * (dx, dz, small bounded yaw) between Leader and Follower.
  *
  * For every sampled frame of the clip, active magnet pairs are determined from the clip recognized position and
  * handhold annotations/labels. Per-frame pain is the average 3D Euclidean distance across the active magnet anchor
  * pairs of that frame. A smooth torso-collision guard prevents interpenetration even when anchors pull close.
  * Pure and deterministic.
  */
object CouplePainOptimizer:

  private def finite(v: Vec3): Boolean =
    v.x.isFinite && v.y.isFinite && v.z.isFinite

  /** Resolves the active magnet pairs for one clip sample from table annotations and optional live 3D pose detection.
    *
    * Follows the clip position/handhold annotations first (so even when the raw capture starts 30+ cm too far apart,
    * the annotated hold still engages its magnets for pain measurement), refined with live 3D detection when available.
    */
  def activePairsForSample(
      sites: Map[AttractorSite, Vec3],
      tablePosition: Option[Position],
      tableHandHold: Option[HandHold]
  ): (Set[MagnetPair], Option[Position]) =
    val annotated = HoldAttractors.pairsFor(tablePosition, tableHandHold)
    val prefEmbrace = tablePosition.filter(p => p == Position.Closed || p == Position.HalfOpen)
    val live = LiveHoldDetector.classifyFrame(sites, prefEmbrace)
    if live.valid && live.pairs.nonEmpty then
      val aligned = LiveHoldDetector.alignWithTable(live.pairs, live.position, tablePosition, tableHandHold)
      if aligned.nonEmpty then (aligned, tablePosition.orElse(live.position))
      else if annotated.nonEmpty then (annotated, tablePosition)
      else (Set.empty, tablePosition.orElse(live.position))
    else if annotated.nonEmpty then
      (annotated, tablePosition)
    else
      (Set.empty, tablePosition)

  /** Pre-flattened sample representation for allocation-free inner-loop evaluation. */
  private final class FlatSample(
      val pairCount: Int,
      val lx: Array[Double],
      val ly: Array[Double],
      val lz: Array[Double],
      val fx: Array[Double],
      val fy: Array[Double],
      val fz: Array[Double],
      val lTorsoX: Double,
      val lTorsoZ: Double,
      val fTorsoX: Double,
      val fTorsoZ: Double,
      val safeMinTorso: Double,
      val baseTorsoD: Double
  )

  private final case class EvalMetrics(
      objective: Double,
      avgPainM: Double,
      minTorsoM: Double
  )

  private def flatten(samples: Vector[PainSample], config: PainOptimizerConfig): Vector[FlatSample] =
    samples.flatMap { s =>
      if s.activePairs.isEmpty || !finite(s.leaderTorso) || !finite(s.followerTorso) then None
      else
        val validPairs = s.activePairs.toVector.flatMap { pair =>
          (s.sites.get(pair.a), s.sites.get(pair.b)) match
            case (Some(pa), Some(pb)) if finite(pa) && finite(pb) =>
              if pair.a.dancer == Dancer.Leader && pair.b.dancer == Dancer.Follower then Some((pa, pb))
              else if pair.a.dancer == Dancer.Follower && pair.b.dancer == Dancer.Leader then Some((pb, pa))
              else None
            case _ => None
        }
        if validPairs.isEmpty then None
        else
          val n  = validPairs.size
          val lx = new Array[Double](n)
          val ly = new Array[Double](n)
          val lz = new Array[Double](n)
          val fx = new Array[Double](n)
          val fy = new Array[Double](n)
          val fz = new Array[Double](n)
          var i  = 0
          while i < n do
            val (l, f) = validPairs(i)
            lx(i) = l.x; ly(i) = l.y; lz(i) = l.z
            fx(i) = f.x; fy(i) = f.y; fz(i) = f.z
            i += 1
          val safeMin = if s.isEmbrace then config.closedMinTorsoM else config.openMinTorsoM
          val baseTorso = math.hypot(s.followerTorso.x - s.leaderTorso.x, s.followerTorso.z - s.leaderTorso.z)
          Some(new FlatSample(n, lx, ly, lz, fx, fy, fz, s.leaderTorso.x, s.leaderTorso.z, s.followerTorso.x, s.followerTorso.z, safeMin, baseTorso))
    }

  private def evaluateFlat(
      flat: Array[FlatSample],
      dx: Double,
      dz: Double,
      yawRad: Double,
      pivotX: Double,
      pivotZ: Double,
      config: PainOptimizerConfig
  ): EvalMetrics =
    val n = flat.length
    if n == 0 then EvalMetrics(0.0, 0.0, 0.0)
    else
      val c = math.cos(yawRad)
      val s = math.sin(yawRad)
      val delta = config.huberDeltaM
      val collW = config.collisionWeight
      var sumPain = 0.0
      var sumObj  = 0.0
      var minTorso = Double.PositiveInfinity
      var i = 0
      while i < n do
        val fs = flat(i)
        val trx = fs.fTorsoX - pivotX
        val trz = fs.fTorsoZ - pivotZ
        val ftx = pivotX + trx * c + trz * s + dx
        val ftz = pivotZ - trx * s + trz * c + dz
        val tdx = ftx - fs.lTorsoX
        val tdz = ftz - fs.lTorsoZ
        val torsoD = math.hypot(tdx, tdz)
        if torsoD < minTorso then minTorso = torsoD

        var collPen = 0.0
        if torsoD < fs.safeMinTorso then
          val pen = fs.safeMinTorso - torsoD
          collPen = collW * (pen + 2.0 * pen * pen)

        var framePain = 0.0
        var frameObj  = 0.0
        val m = fs.pairCount
        var j = 0
        while j < m do
          val rx = fs.fx(j) - pivotX
          val rz = fs.fz(j) - pivotZ
          val x1 = pivotX + rx * c + rz * s + dx
          val z1 = pivotZ - rx * s + rz * c + dz
          val ddx = x1 - fs.lx(j)
          val ddy = fs.fy(j) - fs.ly(j)
          val ddz = z1 - fs.lz(j)
          val d = math.sqrt(ddx * ddx + ddy * ddy + ddz * ddz)
          framePain += d
          frameObj += (if d <= delta then d else delta + (d - delta) * 0.5)
          j += 1
        sumPain += framePain / m
        sumObj  += (frameObj / m) + collPen
        i += 1
      val invN = 1.0 / n
      val yawReg = math.abs(math.toDegrees(yawRad)) * config.yawRegMPerDeg
      val shiftReg = math.hypot(dx, dz) * config.shiftRegWeight
      EvalMetrics(
        objective = sumObj * invN + yawReg + shiftReg,
        avgPainM = sumPain * invN,
        minTorsoM = if minTorso.isFinite then minTorso else 0.0
      )

  /** Evaluates raw average pain (metres) across all active samples for a given [[CoupleOffset]]. */
  def averagePain(samples: Vector[PainSample], offset: CoupleOffset, config: PainOptimizerConfig = PainOptimizerConfig.Default): Double =
    val flat = flatten(samples, config).toArray
    evaluateFlat(flat, offset.dx, offset.dz, offset.yawRad, offset.pivotX, offset.pivotZ, config).avgPainM

  /** Finds the clip-wide static [[CoupleOffset]] (dx, dz, small bounded yaw) that minimizes average magnet pain
    * over samples while respecting the torso-collision guard and displacement bounds.
    */
  def optimize(samples: Vector[PainSample], config: PainOptimizerConfig = PainOptimizerConfig.Default): PainOptimizationResult =
    val flatVec = flatten(samples, config)
    if flatVec.isEmpty then
      PainOptimizationResult(CoupleOffset.Zero, 0.0, 0.0, samples.size, 0, 0.0, 0.0)
    else
      val flat = flatVec.toArray
      var sumPx = 0.0
      var sumPz = 0.0
      var k = 0
      while k < flat.length do
        sumPx += flat(k).fTorsoX
        sumPz += flat(k).fTorsoZ
        k += 1
      val pivotX = sumPx / flat.length
      val pivotZ = sumPz / flat.length

      val base = evaluateFlat(flat, 0.0, 0.0, 0.0, pivotX, pivotZ, config)
      val maxR = math.max(0.0, config.maxRadiusM)
      val maxY = math.max(0.0, config.maxYawDeg)

      var bestDx  = 0.0
      var bestDz  = 0.0
      var bestYaw = 0.0
      var bestEval = base

      def tryCandidate(dx: Double, dz: Double, yawDeg: Double): Unit =
        if math.hypot(dx, dz) <= maxR + 1e-9 && math.abs(yawDeg) <= maxY + 1e-9 then
          val ev = evaluateFlat(flat, dx, dz, math.toRadians(yawDeg), pivotX, pivotZ, config)
          if ev.avgPainM <= base.avgPainM + 1e-6 && ev.objective < bestEval.objective - 1e-9 then
            bestDx = dx
            bestDz = dz
            bestYaw = yawDeg
            bestEval = ev

      // Stage 1: coarse global search over the bounded disk and yaw range
      val coarseStep = 0.06
      val coarseN    = math.ceil(maxR / coarseStep).toInt
      val coarseYaws =
        if maxY < 1e-6 then Array(0.0)
        else
          val stepY = math.max(2.0, maxY / 3.0)
          val ny = math.round(maxY / stepY).toInt
          (-ny to ny).map(i => math.max(-maxY, math.min(maxY, i * stepY))).distinct.toArray

      var yi = 0
      while yi < coarseYaws.length do
        val yd = coarseYaws(yi)
        var gx = -coarseN
        while gx <= coarseN do
          val dx = gx * coarseStep
          var gz = -coarseN
          while gz <= coarseN do
            val dz = gz * coarseStep
            tryCandidate(dx, dz, yd)
            gz += 1
          gx += 1
        yi += 1

      // Stage 2: medium refinement around coarse optimum
      val c2x = bestDx; val c2z = bestDz; val c2y = bestYaw
      val medStep = 0.015
      val medYaws = if maxY < 1e-6 then Array(0.0) else (-3 to 3).map(i => c2y + i * 1.0).filter(y => math.abs(y) <= maxY + 1e-9).toArray
      yi = 0
      while yi < medYaws.length do
        val yd = medYaws(yi)
        var gx = -4
        while gx <= 4 do
          var gz = -4
          while gz <= 4 do
            tryCandidate(c2x + gx * medStep, c2z + gz * medStep, yd)
            gz += 1
          gx += 1
        yi += 1

      // Stage 3: fine polish (5 mm, 0.5 deg precision)
      val c3x = bestDx; val c3z = bestDz; val c3y = bestYaw
      val fineStep = 0.005
      val fineYaws = if maxY < 1e-6 then Array(0.0) else (-2 to 2).map(i => c3y + i * 0.5).filter(y => math.abs(y) <= maxY + 1e-9).toArray
      yi = 0
      while yi < fineYaws.length do
        val yd = fineYaws(yi)
        var gx = -3
        while gx <= 3 do
          var gz = -3
          while gz <= 3 do
            tryCandidate(c3x + gx * fineStep, c3z + gz * fineStep, yd)
            gz += 1
          gx += 1
        yi += 1

      // Only move away from zero if the improvement exceeds minImprovementM
      if base.objective - bestEval.objective < config.minImprovementM || bestEval.avgPainM > base.avgPainM + 1e-6 then
        PainOptimizationResult(
          offset = CoupleOffset.Zero,
          beforeAvgPainM = base.avgPainM,
          afterAvgPainM = base.avgPainM,
          sampleCount = samples.size,
          activeSampleCount = flat.length,
          beforeMinTorsoM = base.minTorsoM,
          afterMinTorsoM = base.minTorsoM
        )
      else
        val cleanDx  = math.rint(bestDx * 1000.0) / 1000.0
        val cleanDz  = math.rint(bestDz * 1000.0) / 1000.0
        val cleanYaw = math.toRadians(math.rint(bestYaw * 10.0) / 10.0)
        val finalOffset = CoupleOffset(cleanDx, cleanDz, cleanYaw, pivotX, pivotZ)
        val finalEval = evaluateFlat(flat, cleanDx, cleanDz, cleanYaw, pivotX, pivotZ, config)
        PainOptimizationResult(
          offset = finalOffset,
          beforeAvgPainM = base.avgPainM,
          afterAvgPainM = finalEval.avgPainM,
          sampleCount = samples.size,
          activeSampleCount = flat.length,
          beforeMinTorsoM = base.minTorsoM,
          afterMinTorsoM = finalEval.minTorsoM
        )
