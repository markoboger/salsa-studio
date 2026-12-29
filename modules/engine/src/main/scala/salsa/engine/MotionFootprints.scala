package salsa.engine

import salsa.dsl.*

/** Where a rendered foot's sole lies on the floor: the centre of the sole (world XZ) and the direction the foot points
  * (world yaw, Three.js rotation.y).
  */
final case class SoleMark(center: Vec2, yaw: Double, soleY: Double = 0.0)

/** Per-count classification for captured-motion footprints (from board edits, ML predictions, or default heuristics). */
enum CapturedCountStep:
  /** Pause / Neutral count (e.g. counts 4 and 8): emit NO footprint for this count. */
  case Pause
  /** Active step count with an explicit stepping foot (from board edit or ML prediction). */
  case Stepping(foot: Foot)
  /** Active step count whose stepping foot is inferred from sole motion / FootstepRule. */
  case Auto

/** Foot markers (footprints, FootprintView) placed under the soles of the rendered SMPL-X feet instead of under the
  * mannequins' DSL feet. Pure.
  *
  * The sole centre of a foot is the ankle joint plus a fixed offset in the ankle's own frame (the bind pose has identity
  * joint rotations). The offsets are the centroids of the sole vertices (the lowest 12 mm) of the shoe meshes of the
  * clothed SMPL-X GLBs, and of the foot vertices of the bare SMPL-X GLBs, measured in the ankle frame of the bind pose
  * (numpy over the GLBs; the basic and crossbody GLBs agree within 2 mm).
  */
object MotionFootprints:
  /** Sole centre relative to the ankle joint, in the ankle frame: clothed (shoes) and bare feet. */
  val ClothedOffsets: Map[(Dancer, Foot), Vec3] = Map(
    (Dancer.Leader, Foot.Left)    -> Vec3(0.0338, -0.0910, 0.0760),
    (Dancer.Leader, Foot.Right)   -> Vec3(-0.0178, -0.0877, 0.0676),
    (Dancer.Follower, Foot.Left)  -> Vec3(0.0320, -0.0846, 0.0352),
    (Dancer.Follower, Foot.Right) -> Vec3(-0.0161, -0.0818, 0.0262)
  )
  val BareOffsets: Map[(Dancer, Foot), Vec3] = Map(
    (Dancer.Leader, Foot.Left)    -> Vec3(0.0442, -0.0797, 0.1152),
    (Dancer.Leader, Foot.Right)   -> Vec3(-0.0276, -0.0765, 0.1056),
    (Dancer.Follower, Foot.Left)  -> Vec3(0.0438, -0.0740, 0.1106),
    (Dancer.Follower, Foot.Right) -> Vec3(-0.0278, -0.0712, 0.1015)
  )

  def soleOffset(dancer: Dancer, foot: Foot, clothed: Boolean): Vec3 =
    (if clothed then ClothedOffsets else BareOffsets)((dancer, foot))

  private def yawQuat(yaw: Double): Quat = Quat(0, math.sin(yaw / 2), 0, math.cos(yaw / 2))

  /** The sole mark of a foot whose ankle is at ankle with world rotation ankleRotation. */
  def soleMark(ankle: Vec3, ankleRotation: Quat, offset: Vec3): SoleMark =
    val sole    = ankle + ankleRotation.rotate(offset)
    val forward = ankleRotation.rotate(Vec3(offset.x, 0, offset.z)) // ankle -> sole centre, turned with the foot
    SoleMark(Vec2(sole.x, sole.z), math.atan2(forward.x, forward.z), sole.y)

  /** The sole marks of both feet of a posed SMPL-X dancer standing at placement (world coordinates). */
  def soles(skeleton: SmplxSkeleton, placement: Placement, pose: SmplxPose, dancer: Dancer,
      clothed: Boolean): Map[Foot, SoleMark] =
    val j    = SmplxRetarget.joints(skeleton, pose)
    val turn = yawQuat(placement.yaw)
    Seq(Foot.Left, Foot.Right).map { foot =>
      val side  = if foot == Foot.Left then "Left" else "Right"
      val i     = skeleton.index(side + "Foot")
      val ankle = Vec3.toWorld(placement, j(i))
      foot -> soleMark(ankle, turn * j.rotations(i), soleOffset(dancer, foot, clothed))
    }.toMap

  /** The sole marks of the video-driven Basic Step at a count position (both dancers, feet grounded like the viewer). */
  def videoBasicStepSoles(steps: VideoBasicStep, position: Double, clothed: Boolean): Map[(Dancer, Foot), SoleMark] =
    val (l, f) = steps.frames(position)
    val ls = soles(SmplxNeutral.Leader, l.placement, SmplxGrounding.grounded(SmplxNeutral.Leader, l.pose), Dancer.Leader, clothed)
    val fs = soles(SmplxNeutral.Follower, f.placement, SmplxGrounding.grounded(SmplxNeutral.Follower, f.pose), Dancer.Follower, clothed)
    ls.map((k, v) => (Dancer.Leader, k) -> v) ++ fs.map((k, v) => (Dancer.Follower, k) -> v)

  /** The same footprints with every mark moved under the sole of its foot at its landing beat.
    * When a DSL-merged mark (e.g. counts 2 and 7) actually lands at distinct spots (>= SameSpot apart) in the real
    * motion, it is split so every count sits accurately under the rendered shoe instead of inheriting another count's
    * spot; marks within SameSpot stay merged and snap to the landed/stance beat's sole when active.
    */
  def relocate(
      prints: Vector[Footprint],
      soleAt: (Dancer, Foot, Int) => Option[SoleMark],
      landedBeat: Option[Int] = None
  ): Vector[Footprint] =
    prints.flatMap { fp =>
      if fp.beats.size <= 1 then
        val moved = fp.beats.headOption.flatMap(k => soleAt(fp.dancer, fp.foot, k)) match
          case Some(s) => fp.copy(center = s.center, yaw = s.yaw)
          case None    => fp
        Vector(moved)
      else
        val pairs = fp.beats.zip(fp.counts.padTo(fp.beats.size, fp.counts.headOption.getOrElse(1)))
        val resolved = pairs.flatMap { (k, cnt) =>
          soleAt(fp.dancer, fp.foot, k).map(s => (k, cnt, s))
        }
        if resolved.isEmpty then Vector(fp)
        else
          // cluster beats whose real soles are within SameSpot
          val clusters = resolved.foldLeft(Vector.empty[Vector[(Int, Int, SoleMark)]]) { (acc, item) =>
            acc.indexWhere(c => (c.head._3.center - item._3.center).length < SameSpot) match
              case -1 => acc :+ Vector(item)
              case i  => acc.updated(i, acc(i) :+ item)
          }
          if clusters.size == 1 then
            val chosen = landedBeat.flatMap(lb => resolved.find(_._1 == lb)).getOrElse(resolved.head)
            val orderedBeats = chosen._1 +: fp.beats.filterNot(_ == chosen._1)
            Vector(fp.copy(beats = orderedBeats, center = chosen._3.center, yaw = chosen._3.yaw))
          else
            val lb = landedBeat.getOrElse(fp.beats.head)
            val stanceBeat = if fp.stance then resolved.filter(_._1 <= lb).map(_._1).maxOption.orElse(Some(resolved.head._1)) else None
            val nextBeat   = if fp.next then resolved.filter(_._1 > lb).map(_._1).minOption else None
            clusters.map { cl =>
              val chosen = cl.find(_._1 == lb).getOrElse(cl.head)
              val beats  = chosen._1 +: cl.map(_._1).filterNot(_ == chosen._1)
              val counts = cl.map(_._2).distinct
              val isStance = stanceBeat.exists(beats.contains)
              val isNext   = nextBeat.exists(beats.contains)
              val status   = if beats.exists(_ <= lb) then FootprintStatus.Completed else FootprintStatus.Planned
              val keys = beats.map(k =>
                fp.keys.headOption.map(_.copy(cycleBeat = Math.floorMod(k, Counts)))
                  .getOrElse(FootprintKey("", Timing.On1, fp.dancer, Math.floorMod(k, Counts)))
              ).distinct
              fp.copy(
                counts = counts,
                beats = beats,
                center = chosen._3.center,
                yaw = chosen._3.yaw,
                status = status,
                keys = keys,
                stance = isStance,
                next = isNext
              )
            }
    }

  val Counts: Int = 8

  def countOf(beat: Int): Int = Math.floorMod(beat, Counts) + 1

  /** Distance (m) within which two marks of one foot are the same spot. */
  val SameSpot: Double = 0.04

  /** Opacity of the completed (danced) footprints of the current 8-count: filled and dark, less transparent than the
    * upcoming outlines.
    */
  val CompletedStrength: Double = 0.8

  /** Opacity of the outline of an upcoming step that is ahead counts in the future (1 = the next count): clearest for
    * the nearest step, fainter the further ahead.
    */
  def upcomingStrength(ahead: Int): Double = math.max(0.22, 0.95 - 0.10 * (ahead - 1))

  /** The beats of the 8-count (bar) on screen: the bar of the landed beat (beat < 0: the first bar). */
  def barBeats(beat: Double): Vector[Int] =
    val k     = math.max(0, Footprints.landedBeat(beat))
    val start = (k / Counts) * Counts
    Vector.range(start, start + Counts)

  /** A foot counts as moving to a new spot when its sole is at least this far (m) from where it stood on the count before. */
  val StepDistance: Double = 0.06

  /** Maximum height difference (m) above the lower foot for an active stepping foot to still count as grounded stance
    * (accommodating forefoot/ball landings on counts 1 & 5 and heeled shoes).
    */
  val GroundedStanceTolerance: Double = 0.02

  /** Is a board/ML category string a pause / neutral count (no footprint should be drawn)? */
  def isPauseCategory(category: String): Boolean =
    val norm = category.trim.toLowerCase
    norm == "pause" || norm == "neutral" || norm == "hold"

  /** Default Salsa count-grid step classification: pause on counts 4 and 8 (no footprint), Auto on active counts. */
  val defaultCountStep: (Dancer, Int) => CapturedCountStep = (_, k) =>
    if FootstepRule.numberOfCount(countOf(k)).isEmpty then CapturedCountStep.Pause
    else CapturedCountStep.Auto

  /** Resolves the per-count step rule for (dancer, beat) using:
    *   1. User board edits (LeaderboardEdits / FollowerboardEdits) — highest priority
    *   2. ML predictions (StepClassifierBundle) — second priority
    *   3. Default Salsa count-grid rule (Pause on counts 4 & 8, Auto on active counts)
    */
  def countStepResolver(
      figure: String,
      leaderEdits: LeaderboardEdits = LeaderboardEdits.Empty,
      followerEdits: LeaderboardEdits = LeaderboardEdits.Empty,
      mlBundle: StepClassifierBundle = StepClassifierBundle.Empty
  ): (Dancer, Int) => CapturedCountStep =
    val leaderMl   = mlBundle.forFigure(figure, Dancer.Leader)
    val followerMl = mlBundle.forFigure(figure, Dancer.Follower)
    (dancer, beat) =>
      val bar   = math.max(0, beat) / Counts + 1
      val count = countOf(beat)
      val key   = LeaderboardRowKey(bar, count)
      val edits = if dancer == Dancer.Leader then leaderEdits else followerEdits
      val ml    = if dancer == Dancer.Leader then leaderMl else followerMl
      val edit  = edits.get(figure, key)
      val pred  = ml.get((bar, count))

      edit.flatMap(_.category) match
        case Some(cat) if isPauseCategory(cat) => CapturedCountStep.Pause
        case Some(_) =>
          edit.flatMap(_.foot) match
            case Some(Some(f)) => CapturedCountStep.Stepping(f)
            case Some(None)    => CapturedCountStep.Pause
            case None =>
              pred.flatMap(_.foot)
                .map(CapturedCountStep.Stepping.apply)
                .getOrElse(CapturedCountStep.Auto)
        case None =>
          edit.flatMap(_.foot) match
            case Some(None)    => CapturedCountStep.Pause
            case Some(Some(f)) => CapturedCountStep.Stepping(f)
            case None =>
              pred match
                case Some(p) if isPauseCategory(p.category) || p.foot.isEmpty => CapturedCountStep.Pause
                case Some(p) => CapturedCountStep.Stepping(p.foot.get)
                case None    => defaultCountStep(dancer, beat)

  /** Footprints of a captured motion without a DSL step list (the Crossbody Lead / Spot Turn captures): only the
    * footprints of the one 8-count (bar) on screen. Pause / Neutral counts (such as 4 and 8) emit no footprint at all.
    * Every non-pause count emits at most ONE stepping foot per dancer (and strictly one on Count 1), chosen from the
    * board/ML classification when available, otherwise from which foot moved more since the previous count (with
    * FootstepRule as tie-breaker). Counts up to and including the landed count are Completed (danced), later counts
    * Planned (upcoming). Marks of one foot on the same spot are merged into one footprint with all its counts.
    */
  def captured(
      figure: String,
      beat: Double,
      soleAt: (Dancer, Foot, Int) => SoleMark,
      timing: Timing = Timing.On1,
      countStep: (Dancer, Int) => CapturedCountStep = defaultCountStep,
      steppingSoleAt: Option[(Dancer, Foot, Int, SoleMark) => SoleMark] = None
  ): Vector[Footprint] =
    def resolvedSole(dancer: Dancer, foot: Foot, k: Int): SoleMark =
      steppingSoleAt match
        case Some(fn) if k > 0 => fn(dancer, foot, k, soleAt(dancer, foot, k - 1))
        case _                 => soleAt(dancer, foot, k)
    def mark(k: Int, dancer: Dancer, foot: Foot, status: FootprintStatus): Footprint =
      val s = resolvedSole(dancer, foot, k)
      Footprint(dancer, foot, Vector(countOf(k)), Vector(k), s.center, s.yaw, FootContact.Whole, status,
        Vector(FootprintKey(figure, timing, dancer, k)))
    val landed = Footprints.landedBeat(beat)
    val bar    = barBeats(beat)
    Dancer.values.toVector.flatMap { dancer =>
      val feet = Vector(Foot.Left, Foot.Right)
      def movedDistance(k: Int, foot: Foot): Double =
        if k <= 0 then 0.0
        else (soleAt(dancer, foot, k).center - soleAt(dancer, foot, k - 1).center).length
      def expectedOrLeft(k: Int): Foot =
        FootstepRule.numberOfCount(countOf(k)).map(n => FootstepRule.expectedFoot(dancer, n)).getOrElse(Foot.Left)
      // sequence decoding over all step counts up to the end of the bar on screen (rule prior + alternation)
      lazy val decoded: Map[Int, Foot] = FootStepDecoder.decode(dancer, bar.last, (f, k) => soleAt(dancer, f, k))
      def autoSteppingFoot(k: Int): Option[Foot] =
        decoded.get(k).orElse(legacyAutoSteppingFoot(k))
      def legacyAutoSteppingFoot(k: Int): Option[Foot] =
        val dL = movedDistance(k, Foot.Left)
        val dR = movedDistance(k, Foot.Right)
        val best = math.max(dL, dR)
        if k == bar.head then
          if k > 0 && best >= StepDistance && math.abs(dL - dR) > 1e-4 then Some(if dL > dR then Foot.Left else Foot.Right)
          else Some(expectedOrLeft(k))
        else
          if best >= StepDistance && math.abs(dL - dR) > 1e-4 then Some(if dL > dR then Foot.Left else Foot.Right)
          else Some(expectedOrLeft(k))

      val marks = bar.flatMap { k =>
        val chosenFoot: Option[Foot] = countStep(dancer, k) match
          case CapturedCountStep.Pause          => None
          case CapturedCountStep.Stepping(foot) => Some(foot)
          case CapturedCountStep.Auto           => autoSteppingFoot(k)
        chosenFoot.map { foot =>
          if k <= landed then mark(k, dancer, foot, FootprintStatus.Completed).copy(strength = CompletedStrength)
          else mark(k, dancer, foot, FootprintStatus.Planned).copy(strength = upcomingStrength(k - landed))
        }
      }
      // one mark per foot and spot: a spot that is danced and later planned again in the bar is drawn as danced
      val merged = marks.foldLeft(Vector.empty[Footprint]) { (acc, m) =>
        acc.indexWhere(o => o.foot == m.foot && (o.center - m.center).length < SameSpot) match
          case -1 => acc :+ m
          case i =>
            val o = acc(i)
            val keep = if o.status == FootprintStatus.Completed then o else m
            acc.updated(i, keep.copy(counts = (o.counts ++ m.counts).distinct.sorted, beats = (o.beats ++ m.beats).distinct,
              keys = (o.keys ++ m.keys).distinct))
      }
      // the next upcoming step of the dancer: the first planned count of the bar
      val nextBeat = merged.filter(_.status == FootprintStatus.Planned).flatMap(_.beats.filter(_ > landed)).minOption
      val withNext = merged.map(fp => if nextBeat.exists(fp.beats.contains) && fp.status == FootprintStatus.Planned then fp.copy(next = true) else fp)
      if landed < 0 then withNext
      else
        val isPause    = countStep(dancer, landed) == CapturedCountStep.Pause
        val lower      = feet.minBy(f => soleAt(dancer, f, landed).soleY)
        val lowerSoleY = soleAt(dancer, lower, landed).soleY
        val s          = mark(landed, dancer, lower, FootprintStatus.Completed)
        val activeIdx  = if isPause then -1 else withNext.indexWhere(_.beats.contains(landed))
        if activeIdx >= 0 && resolvedSole(dancer, withNext(activeIdx).foot, landed).soleY <= lowerSoleY + GroundedStanceTolerance then
          val o  = withNext(activeIdx)
          val os = resolvedSole(dancer, o.foot, landed)
          withNext.updated(activeIdx, o.copy(beats = landed +: o.beats.filterNot(_ == landed), stance = true,
            status = FootprintStatus.Completed, strength = Footprints.StanceStrength, center = os.center, yaw = os.yaw))
        else
          withNext.indexWhere(fp => fp.foot == lower && fp.beats.exists(_ <= landed) && (fp.center - s.center).length < SameSpot) match
            case i if i >= 0 =>
              val o = withNext(i)
              val nextBeats = if isPause then o.beats else landed +: o.beats.filterNot(_ == landed)
              withNext.updated(i, o.copy(beats = nextBeats, stance = true, status = FootprintStatus.Completed,
                strength = Footprints.StanceStrength, center = s.center, yaw = s.yaw))
            case _ if isPause =>
              val latestIdx = withNext.zipWithIndex
                .filter(_._1.beats.exists(_ <= landed))
                .maxByOption(_._1.beats.filter(_ <= landed).max)
                .map(_._2)
              latestIdx match
                case Some(i) =>
                  val o = withNext(i)
                  withNext.updated(i, o.copy(stance = true, status = FootprintStatus.Completed, strength = Footprints.StanceStrength))
                case None => withNext
            case _ =>
              if activeIdx >= 0 then
                val o  = withNext(activeIdx)
                val os = resolvedSole(dancer, o.foot, landed)
                withNext.updated(activeIdx, o.copy(beats = landed +: o.beats.filterNot(_ == landed), stance = true,
                  status = FootprintStatus.Completed, strength = Footprints.StanceStrength, center = os.center, yaw = os.yaw))
              else
                val latestIdx = withNext.zipWithIndex
                  .filter(_._1.beats.exists(_ <= landed))
                  .maxByOption(_._1.beats.filter(_ <= landed).max)
                  .map(_._2)
                latestIdx match
                  case Some(i) =>
                    val o = withNext(i)
                    withNext.updated(i, o.copy(stance = true, status = FootprintStatus.Completed, strength = Footprints.StanceStrength))
                  case None => withNext :+ s.copy(stance = true, strength = Footprints.StanceStrength)
    }
  /** Footprints of one foot on the same spot become one mark with all their counts. */
  def merge(prints: Vector[Footprint]): Vector[Footprint] =
    prints.foldLeft(Vector.empty[Footprint]) { (acc, p) =>
      acc.indexWhere(o => o.dancer == p.dancer && o.foot == p.foot && (o.center - p.center).length < SameSpot) match
        case -1 => acc :+ p
        case i =>
          val o = acc(i)
          acc.updated(i, o.copy(counts = (o.counts ++ p.counts).distinct, beats = (o.beats ++ p.beats).distinct,
            keys = (o.keys ++ p.keys).distinct))
    }

  /** Horizontal speed threshold (m/s) above which a foot at a beat instant is considered still in transit
    * towards its landing rather than already planted in stance.
    */
  val TransitSpeedThreshold: Double = 0.15

  /** Weight (seconds) converting horizontal foot speed (m/s) to equivalent height penalty (m) when scoring
    * ground-contact stance frames.
    */
  val StanceSpeedWeight: Double = 0.15

  /** Estimates the rendered sole mark (floor center, heel-to-toe yaw in Three.js rotation.y convention, and minimum Y)
    * from the world-space vertices of a foot/shoe mesh.
    *
    * Uses 2D XZ PCA over all foot vertices to find the shoe's true longitudinal axis (eliminating the systematic
    * ~15-21 deg lateral skew of the SMPL-X ankle->toe bone vector), disambiguates heel->toe sign using ankle->toe,
    * and computes the bounding-box midpoint along that true axis.
    */
  def footSoleMarkFromVertices(
      pts: IndexedSeq[(Double, Double, Double)],
      ankle: Option[Vec3],
      toe: Option[Vec3]
  ): SoleMark =
    val refDir: Option[(Double, Double)] = (ankle, toe) match
      case (Some(a), Some(t)) =>
        val dx = t.x - a.x
        val dz = t.z - a.z
        val l  = math.hypot(dx, dz)
        if l > 1e-6 then Some((dx / l, dz / l)) else None
      case _ => None

    if pts.isEmpty then
      (ankle, toe) match
        case (Some(a), Some(t)) =>
          val (fx, fz) = refDir.getOrElse((0.0, 1.0))
          SoleMark(Vec2((a.x + t.x) * 0.5, (a.z + t.z) * 0.5), math.atan2(fx, fz), math.min(a.y, t.y))
        case (Some(a), None) => SoleMark(Vec2(a.x, a.z), 0.0, a.y)
        case _               => SoleMark(Vec2(0.0, 0.0), 0.0, 0.0)
    else
      val n = pts.size
      var mx = 0.0
      var mz = 0.0
      var minY = Double.PositiveInfinity
      var i = 0
      while i < n do
        val (x, y, z) = pts(i)
        mx += x
        mz += z
        if y < minY then minY = y
        i += 1
      mx /= n
      mz /= n

      var cxx = 0.0
      var czz = 0.0
      var cxz = 0.0
      i = 0
      while i < n do
        val (x, _, z) = pts(i)
        val dx = x - mx
        val dz = z - mz
        cxx += dx * dx
        czz += dz * dz
        cxz += dx * dz
        i += 1

      val (fx, fz) =
        if math.hypot(cxx - czz, 2.0 * cxz) > 1e-10 then
          val theta = 0.5 * math.atan2(2.0 * cxz, cxx - czz)
          var vx = math.cos(theta)
          var vz = math.sin(theta)
          refDir.foreach { (rx, rz) =>
            if vx * rx + vz * rz < 0.0 then
              vx = -vx
              vz = -vz
          }
          (vx, vz)
        else refDir.getOrElse((0.0, 1.0))

      var minAlong = Double.PositiveInfinity
      var maxAlong = Double.NegativeInfinity
      var minAcross = Double.PositiveInfinity
      var maxAcross = Double.NegativeInfinity
      i = 0
      while i < n do
        val (x, _, z) = pts(i)
        val along  = x * fx + z * fz
        val across = x * -fz + z * fx
        if along < minAlong then minAlong = along
        if along > maxAlong then maxAlong = along
        if across < minAcross then minAcross = across
        if across > maxAcross then maxAcross = across
        i += 1

      val am = 0.5 * (minAlong + maxAlong)
      val cm = 0.5 * (minAcross + maxAcross)
      val cx = am * fx + cm * -fz
      val cz = am * fz + cm * fx
      SoleMark(Vec2(cx, cz), math.atan2(fx, fz), minY)

  /** Resolves the grounded stance pose of one foot for a beat at beatTime (seconds into the clip).
    *
    * When a foot is still in transit at the nominal beat tick (common on Salsa closing steps 3 & 7), searches forward
    * into the landing window [beatTime, beatTime + 0.90 * spc] so it never snaps back to the previous step's stance.
    * When already planted at the beat, searches [-0.20 * spc, +0.50 * spc]. Picks the lowest-height, lowest-speed
    * ground-contact frame and averages over its immediate stationary plateau (circular mean for yaw).
    */
  def stanceSoleAtBeat(
      samples: IndexedSeq[SoleMark],
      fps: Double,
      beatTime: Double,
      secondsPerCount: Double
  ): SoleMark =
    val n = samples.size
    if n == 0 then return SoleMark(Vec2(0.0, 0.0), 0.0, 0.0)
    if n == 1 || fps <= 0.0 then return samples(0)

    val spc = if secondsPerCount > 0.0 then secondsPerCount else 0.31
    def speedAt(idx: Int): Double =
      if idx <= 0 then (samples(1).center - samples(0).center).length * fps
      else if idx >= n - 1 then (samples(n - 1).center - samples(n - 2).center).length * fps
      else (samples(idx + 1).center - samples(idx - 1).center).length * (fps * 0.5)

    val fBeat = math.max(0, math.min(n - 1, math.round(beatTime * fps).toInt))
    val vBeat = speedAt(fBeat)
    val (f0, f1) =
      if vBeat > TransitSpeedThreshold then
        (fBeat, math.min(n - 1, math.round((beatTime + 0.90 * spc) * fps).toInt))
      else
        (
          math.max(0, math.round((beatTime - 0.20 * spc) * fps).toInt),
          math.min(n - 1, math.round((beatTime + 0.50 * spc) * fps).toInt)
        )

    var floorRef = Double.PositiveInfinity
    var f = f0
    while f <= f1 do
      val y = samples(f).soleY
      if y < floorRef then floorRef = y
      f += 1

    var bestF = fBeat
    var bestScore = Double.PositiveInfinity
    f = f0
    while f <= f1 do
      val score = (samples(f).soleY - floorRef) + StanceSpeedWeight * speedAt(f)
      if score < bestScore then
        bestScore = score
        bestF = f
      f += 1

    val vBest = speedAt(bestF)
    val yBest = samples(bestF).soleY
    val vLim  = math.max(0.08, vBest * 1.5)
    val yLim  = yBest + 0.008
    val p0    = math.max(f0, bestF - 2)
    val p1    = math.min(f1, bestF + 2)

    var sumX = 0.0
    var sumZ = 0.0
    var sumSin = 0.0
    var sumCos = 0.0
    var sumY = 0.0
    var count = 0
    f = p0
    while f <= p1 do
      if speedAt(f) <= vLim && samples(f).soleY <= yLim then
        val s = samples(f)
        sumX += s.center.x
        sumZ += s.center.z
        sumSin += math.sin(s.yaw)
        sumCos += math.cos(s.yaw)
        sumY += s.soleY
        count += 1
      f += 1

    if count == 0 then samples(bestF)
    else SoleMark(Vec2(sumX / count, sumZ / count), math.atan2(sumSin, sumCos), sumY / count)

  /** Minimum peak horizontal speed (m/s) for a late-departing stepping foot to count as an actual step rather than jitter. */
  val LateStepPeakSpeed: Double = 0.25

  /** Minimum landing displacement (m) from the previous count's sole for a late-departing step to replace the pre-step stance. */
  val LateStepMinDisplacement: Double = 0.08

  /** Stepping-foot-aware landed stance pose at beatTime.
    *
    * When a foot is known to step on this count (e.g. from FootStepDecoder), its nominal beat tick may still catch the
    * foot resting on the previous count's spot just before lift-off. If stanceSoleAtBeat lands within StepDistance of
    * prevMark while the foot actually accelerates (>= LateStepPeakSpeed) and settles at a new grounded spot
    * (>= LateStepMinDisplacement away) within [beatTime, beatTime + 0.85 * spc], returns the post-step landed plateau
    * instead of the stale pre-step spot.
    */
  def steppingStanceSoleAtBeat(
      samples: IndexedSeq[SoleMark],
      fps: Double,
      beatTime: Double,
      secondsPerCount: Double,
      prevMark: Option[SoleMark]
  ): SoleMark =
    val cur = stanceSoleAtBeat(samples, fps, beatTime, secondsPerCount)
    val n   = samples.size
    if prevMark.isEmpty || n < 2 || fps <= 0.0 then cur
    else
      val prev = prevMark.get
      if (cur.center - prev.center).length >= StepDistance then cur
      else
        val spc = if secondsPerCount > 0.0 then secondsPerCount else 0.31
        def speedAt(idx: Int): Double =
          if idx <= 0 then (samples(1).center - samples(0).center).length * fps
          else if idx >= n - 1 then (samples(n - 1).center - samples(n - 2).center).length * fps
          else (samples(idx + 1).center - samples(idx - 1).center).length * (fps * 0.5)

        val fBeat = math.max(0, math.min(n - 1, math.round(beatTime * fps).toInt))
        val fEnd  = math.min(n - 1, math.round((beatTime + 0.85 * spc) * fps).toInt)
        if fEnd <= fBeat then cur
        else
          var peakF = fBeat
          var peakV = 0.0
          var f     = fBeat
          while f <= fEnd do
            val v = speedAt(f)
            if v > peakV then
              peakV = v
              peakF = f
            f += 1
          if peakV < LateStepPeakSpeed then cur
          else
            var floorRef = Double.PositiveInfinity
            f = peakF
            while f <= fEnd do
              val y = samples(f).soleY
              if y < floorRef then floorRef = y
              f += 1

            var bestF     = -1
            var bestScore = Double.PositiveInfinity
            f = peakF
            while f <= fEnd do
              if (samples(f).center - prev.center).length >= LateStepMinDisplacement then
                val score = (samples(f).soleY - floorRef) + StanceSpeedWeight * speedAt(f)
                if score < bestScore then
                  bestScore = score
                  bestF = f
              f += 1

            if bestF < 0 || speedAt(bestF) > math.max(LateStepPeakSpeed, peakV * 0.7) then cur
            else
              val vBest = speedAt(bestF)
              val yBest = samples(bestF).soleY
              val vLim  = math.max(0.08, vBest * 1.5)
              val yLim  = yBest + 0.008
              val p0    = math.max(peakF, bestF - 2)
              val p1    = math.min(fEnd, bestF + 2)
              var sumX   = 0.0
              var sumZ   = 0.0
              var sumSin = 0.0
              var sumCos = 0.0
              var sumY   = 0.0
              var count  = 0
              f = p0
              while f <= p1 do
                if (samples(f).center - prev.center).length >= LateStepMinDisplacement &&
                  speedAt(f) <= vLim && samples(f).soleY <= yLim
                then
                  val s = samples(f)
                  sumX += s.center.x
                  sumZ += s.center.z
                  sumSin += math.sin(s.yaw)
                  sumCos += math.cos(s.yaw)
                  sumY += s.soleY
                  count += 1
                f += 1
              if count == 0 then samples(bestF)
              else SoleMark(Vec2(sumX / count, sumZ / count), math.atan2(sumSin, sumCos), sumY / count)
