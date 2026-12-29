package salsa.engine

import salsa.dsl.{Dancer, Hand, HandHold, Position}

/** Thresholds and temporal stability settings for live 3D handhold & embrace detection from uncorrected source poses.
  *
  * All distances are in metres, measured on the pre-magnet, pre-spacing rig (source pose) so magnets can never latch
  * onto their own IK pull.
  */
final case class LiveHoldConfig(
    /** Enter / exit palm-to-palm contact thresholds (metres) for Open holds. */
    palmEnterM: Double = 0.28,
    palmExitM: Double = 0.38,
    /** Slightly wider Left-Right palm thresholds when both dancers are already in a Closed / HalfOpen embrace. */
    embraceLeftRightEnterM: Double = 0.36,
    embraceLeftRightExitM: Double = 0.46,
    /** Enter / exit thresholds for Follower Left Palm -> Leader Right Shoulder. */
    shoulderEnterM: Double = 0.24,
    shoulderExitM: Double = 0.32,
    /** Enter / exit thresholds for Leader Right Palm -> Follower Left Shoulder Blade. */
    scapulaEnterM: Double = 0.30,
    scapulaExitM: Double = 0.38,
    /** Relaxed scapula thresholds when Follower's left palm is tightly seated on Leader's right shoulder. */
    strongShoulderM: Double = 0.18,
    scapulaEmbraceBonusEnterM: Double = 0.36,
    scapulaEmbraceBonusExitM: Double = 0.44,
    /** Enter / exit thresholds for the mutual elbow / upper-arm embrace pair (requires both embrace palm contacts). */
    elbowEnterM: Double = 0.36,
    elbowExitM: Double = 0.44,
    /** Score bonus (metres) favouring currently-active pairs in one-to-one matching to prevent border chatter. */
    hysteresisBonusM: Double = 0.04,
    /** Minimum continuous time (seconds) a pair must stay wanted before engaging during playback. */
    enterDebounceSec: Double = 0.08,
    /** Minimum continuous time (seconds) a pair must stay unwanted before releasing during playback. */
    exitDebounceSec: Double = 0.10,
    /** Separation speed (m/s) above which an active palm-to-palm pair counts as being released. */
    releaseSpeedMps: Double = 0.35,
    /** A velocity release only counts once the pair is at least this far apart (metres), so contact jitter never releases. */
    releaseMinSeparationM: Double = 0.20,
    /** Separation must continue for this long (seconds) before the velocity release switches the pair off. */
    releaseSustainSec: Double = 0.05,
    /** When BothHands (LR + RL) and CrossHands (RR + LL) are both valid, prefer BothHands unless the crossed pairing is
      * closer in total by more than this margin (metres). All four hands clustered together is an open BothHands hold.
      */
    bothHandsPreferenceM: Double = 0.06,
    /** Wider Follower-Left -> Leader shoulder enter distance when the scapula and elbow contacts show a closed-side
      * embrace but the shoulder anchor sits on the outer back shoulder, farther from a palm that is still in contact.
      */
    halfOpenShoulderEnterM: Double = 0.36,
    halfOpenShoulderExitM: Double = 0.40,
    /** Elbow distance that, together with a close scapula, allows the wider shoulder threshold. */
    halfOpenElbowAssistM: Double = 0.28
)

object LiveHoldConfig:
  val Default: LiveHoldConfig = LiveHoldConfig()

/** Result of classifying the current uncorrected 3D skeleton pose into active magnet pairs and semantic hold labels. */
final case class LiveHoldDetection(
    valid: Boolean,
    pairs: Set[MagnetPair],
    position: Option[Position],
    handHold: Option[HandHold],
    distances: Map[MagnetPair, Double]
)

object LiveHoldDetection:
  val Invalid: LiveHoldDetection = LiveHoldDetection(valid = false, pairs = Set.empty, position = None, handHold = None, distances = Map.empty)

/** Stateful, hysteresis- and debounce-stabilized live 3D handhold & embrace detector.
  *
  * Solves an exact one-to-one bipartite matching across the 6 contact pairs (2 embrace palm-to-body pairs +
  * 4 palm-to-palm pairs) so no physical hand can ever be assigned to two targets at once, then derives ElbowUpperArm
  * from active embrace contacts and applies short temporal debouncing during continuous playback.
  */
final case class LiveHoldTracker(
    activePairs: Set[MagnetPair] = Set.empty,
    pendingTimers: Map[MagnetPair, Double] = Map.empty,
    /** Source-pose pair distances of the previous evaluated frame (for separation velocity). */
    lastDistances: Map[MagnetPair, Double] = Map.empty,
    /** Accumulated time (seconds) an active pair has been separating faster than releaseSpeedMps. */
    separationTimers: Map[MagnetPair, Double] = Map.empty,
    /** Pairs switched off by a velocity release; they may only re-engage after coming back within enter distance. */
    releasedPairs: Set[MagnetPair] = Set.empty
):
  /** Immediately classifies `sites` without temporal debounce (use on clip load, seek, pause, or manual step). */
  def snap(
      sites: Map[AttractorSite, Vec3],
      preferredEmbracePosition: Option[Position] = None,
      config: LiveHoldConfig = LiveHoldConfig.Default,
      knownPosition: Option[Position] = None
  ): (LiveHoldTracker, LiveHoldDetection) =
    LiveHoldDetector.evaluate(this, sites, dtSeconds = 0.0, preferredEmbracePosition, config, snap = true, knownPosition)

  /** Advances the detector by `dtSeconds` on the current uncorrected `sites`. */
  def step(
      sites: Map[AttractorSite, Vec3],
      dtSeconds: Double,
      preferredEmbracePosition: Option[Position] = None,
      config: LiveHoldConfig = LiveHoldConfig.Default,
      knownPosition: Option[Position] = None
  ): (LiveHoldTracker, LiveHoldDetection) =
    val shouldSnap = dtSeconds <= 0.0 || dtSeconds.isNaN || dtSeconds.isInfinite
    LiveHoldDetector.evaluate(this, sites, if shouldSnap then 0.0 else dtSeconds, preferredEmbracePosition, config, snap = shouldSnap, knownPosition)

object LiveHoldTracker:
  val Empty: LiveHoldTracker = LiveHoldTracker()

object LiveHoldDetector:
  /** The 6 mutually-competing hand-contact pairs (each uses 1 or 2 hands). ElbowUpperArm is derived from embrace. */
  val ContactPairs: Vector[MagnetPair] = Vector(
    MagnetPair.LeaderRightToFollowerScapula,
    MagnetPair.FollowerLeftToLeaderShoulder,
    MagnetPair.LeftRight,
    MagnetPair.RightLeft,
    MagnetPair.RightRight,
    MagnetPair.LeftLeft
  )

  private def finite(v: Vec3): Boolean =
    !(v.x.isNaN || v.y.isNaN || v.z.isNaN || v.x.isInfinite || v.y.isInfinite || v.z.isInfinite)

  private def armsUsed(pair: MagnetPair): Set[(Dancer, Hand)] =
    Set(pair.a.armKey, pair.b.armKey).flatten

  private val PairArms: Map[MagnetPair, Set[(Dancer, Hand)]] =
    ContactPairs.map(p => p -> armsUsed(p)).toMap

  private def conflicts(a: MagnetPair, b: MagnetPair): Boolean =
    a != b && PairArms.getOrElse(a, Set.empty).exists(PairArms.getOrElse(b, Set.empty).contains)

  /** Computes finite Euclidean distances for all magnet pairs whose endpoints exist in `sites`. */
  def pairDistances(sites: Map[AttractorSite, Vec3]): Map[MagnetPair, Double] =
    MagnetPair.All.flatMap { pair =>
      for
        pa <- sites.get(pair.a) if finite(pa)
        pb <- sites.get(pair.b) if finite(pb)
      yield pair -> pa.distance(pb)
    }.toMap

  /** Stateless single-frame classification (equivalent to `LiveHoldTracker.Empty.snap(...)`). */
  def classifyFrame(
      sites: Map[AttractorSite, Vec3],
      preferredEmbracePosition: Option[Position] = None,
      config: LiveHoldConfig = LiveHoldConfig.Default
  ): LiveHoldDetection =
    LiveHoldTracker.Empty.snap(sites, preferredEmbracePosition, config)._2

  /** Evaluates one frame of uncorrected source `sites` against the tracker state. */
  private[engine] def evaluate(
      state: LiveHoldTracker,
      sites: Map[AttractorSite, Vec3],
      dtSeconds: Double,
      preferredEmbracePosition: Option[Position],
      config: LiveHoldConfig,
      snap: Boolean,
      knownPosition: Option[Position]
  ): (LiveHoldTracker, LiveHoldDetection) =
    val distances = pairDistances(sites)
    val palmCount = AttractorSite.All.count(s => s.isPalm && sites.get(s).exists(finite))
    if palmCount < 4 then
      (if snap then LiveHoldTracker.Empty else state, LiveHoldDetection.Invalid.copy(distances = distances))
    else
      // Catalog defaults mark many unlabeled clips Open even when the pose is a genuine HalfOpen embrace
      // (Library of Dance Cross-Body Inside Turn). Embrace therefore follows the source geometry.
      // ElbowUpperArm still requires both embrace palm contacts, so it cannot engage on an Open hold.
      // knownPosition is kept for callers and for the Closed / HalfOpen label preference.
      val embraceAllowed = true
      val _ = knownPosition
      val currentActive =
        if snap then Set.empty[MagnetPair]
        else if embraceAllowed then state.activePairs
        else state.activePairs -- EmbracePairs
      val released0 = if snap then Set.empty[MagnetPair] else state.releasedPairs
      // Velocity release: an active palm pair that keeps separating (beyond the margin) is released promptly.
      val (velocityReleased, sepTimers) =
        if snap then (Set.empty[MagnetPair], Map.empty[MagnetPair, Double])
        else detectSeparating(currentActive, state.lastDistances, state.separationTimers, distances, dtSeconds, config)
      val released1 = (released0 ++ velocityReleased).filter { p =>
        val d = distances.getOrElse(p, Double.PositiveInfinity)
        d > enterDistance(p) && d <= exitDistance(p)
      }
      val matched = matchFrame(distances, currentActive, config, embraceAllowed)
      val wanted  = matched -- released1 -- velocityReleased

      val (debounced, nextTimers) =
        if snap then (wanted, Map.empty[MagnetPair, Double])
        else advanceDebounce(currentActive, state.pendingTimers, wanted, dtSeconds, config)
      val debouncedBoth =
        val scap = debounced.contains(MagnetPair.LeaderRightToFollowerScapula)
        val sh = debounced.contains(MagnetPair.FollowerLeftToLeaderShoulder)
        if scap == sh then debounced
        else debounced -- EmbracePairs
      val nextActive = debouncedBoth -- velocityReleased
      val released2  = released1 -- nextActive

      val (pos, hh) = summarizeHold(nextActive, sites, preferredEmbracePosition, knownPosition)
      val detection = LiveHoldDetection(
        valid = true,
        pairs = nextActive,
        position = pos,
        handHold = hh,
        distances = distances
      )
      (LiveHoldTracker(nextActive, nextTimers, distances, sepTimers, released2), detection)

  /** Finds the highest-scoring conflict-free subset of contact pairs + derived ElbowUpperArm. */
  val EmbracePairs: Set[MagnetPair] =
    Set(MagnetPair.LeaderRightToFollowerScapula, MagnetPair.FollowerLeftToLeaderShoulder, MagnetPair.ElbowUpperArm)

  val PalmPairs: Vector[MagnetPair] =
    Vector(MagnetPair.LeftRight, MagnetPair.RightLeft, MagnetPair.RightRight, MagnetPair.LeftLeft)

  private def enterDistance(pair: MagnetPair): Double = pair match
    case MagnetPair.FollowerLeftToLeaderShoulder => LiveHoldConfig.Default.shoulderEnterM
    case MagnetPair.LeaderRightToFollowerScapula => LiveHoldConfig.Default.scapulaEnterM
    case _                                       => LiveHoldConfig.Default.palmEnterM

  private def exitDistance(pair: MagnetPair): Double = pair match
    case MagnetPair.FollowerLeftToLeaderShoulder => LiveHoldConfig.Default.shoulderExitM
    case MagnetPair.LeaderRightToFollowerScapula => LiveHoldConfig.Default.scapulaExitM
    case _                                       => LiveHoldConfig.Default.palmExitM

  /** Active palm pairs whose source distance grows faster than releaseSpeedMps while already beyond the separation
    * margin, sustained for releaseSustainSec. */
  private def detectSeparating(
      active: Set[MagnetPair],
      prev: Map[MagnetPair, Double],
      timers: Map[MagnetPair, Double],
      distances: Map[MagnetPair, Double],
      dtSeconds: Double,
      config: LiveHoldConfig
  ): (Set[MagnetPair], Map[MagnetPair, Double]) =
    val released = Set.newBuilder[MagnetPair]
    val next     = Map.newBuilder[MagnetPair, Double]
    if dtSeconds > 0.0 then
      for pair <- PalmPairs if active.contains(pair) do
        (distances.get(pair), prev.get(pair)) match
          case (Some(d), Some(p)) =>
            val speed = (d - p) / dtSeconds
            if d >= config.releaseMinSeparationM && speed >= config.releaseSpeedMps then
              val acc = timers.getOrElse(pair, 0.0) + dtSeconds
              if acc + 1e-9 >= config.releaseSustainSec then released += pair else next += pair -> acc
            else if d >= config.releaseMinSeparationM && speed > 0.0 && timers.contains(pair) then
              // keep accumulating through a single slow frame only if still separating
              next += pair -> timers(pair)
           
          case _ => ()
    (released.result(), next.result())

  private def matchFrame(
      distances: Map[MagnetPair, Double],
      activePairs: Set[MagnetPair],
      config: LiveHoldConfig,
      embraceAllowed: Boolean = true
  ): Set[MagnetPair] =
    val shoulderDist   = distances.getOrElse(MagnetPair.FollowerLeftToLeaderShoulder, Double.PositiveInfinity)
    val strongShoulder = shoulderDist <= config.strongShoulderM

    val scapulaEnter = if strongShoulder then config.scapulaEmbraceBonusEnterM else config.scapulaEnterM
    val scapulaExit  = if strongShoulder then config.scapulaEmbraceBonusExitM else config.scapulaExitM

    val scapulaDist = distances.getOrElse(MagnetPair.LeaderRightToFollowerScapula, Double.PositiveInfinity)
    val elbowDist   = distances.getOrElse(MagnetPair.ElbowUpperArm, Double.PositiveInfinity)
    val shoulderOn  = activePairs.contains(MagnetPair.FollowerLeftToLeaderShoulder)
    val assistedShoulder =
      scapulaDist <= scapulaEnter && elbowDist <= config.halfOpenElbowAssistM
    val shoulderThresh =
      if shoulderOn then math.max(config.shoulderExitM, if assistedShoulder then config.halfOpenShoulderExitM else config.shoulderExitM)
      else if assistedShoulder then config.halfOpenShoulderEnterM
      else config.shoulderEnterM
    val scapulaThresh  = if activePairs.contains(MagnetPair.LeaderRightToFollowerScapula) then scapulaExit else scapulaEnter
    val embracePlausible =
      shoulderDist <= shoulderThresh && scapulaDist <= scapulaThresh

    def thresholdFor(pair: MagnetPair): Double =
      val isOn = activePairs.contains(pair)
      pair match
        case MagnetPair.FollowerLeftToLeaderShoulder => shoulderThresh
        case MagnetPair.LeaderRightToFollowerScapula => if isOn then scapulaExit else scapulaEnter
        case MagnetPair.LeftRight if embracePlausible =>
          if isOn then config.embraceLeftRightExitM else config.embraceLeftRightEnterM
        case _ =>
          if isOn then config.palmExitM else config.palmEnterM

    // Candidate contact pairs that pass their enter/exit threshold, with positive score.
    // A lone scapula or shoulder contact must not steal a hand from an Open handhold.
    // Embrace magnets engage only when both closed-side contacts are present.
    val candidates: Vector[(MagnetPair, Double, Double)] = ContactPairs.filter { p =>
      val embracePair = p == MagnetPair.LeaderRightToFollowerScapula || p == MagnetPair.FollowerLeftToLeaderShoulder
      (embraceAllowed || !embracePair) && (!embracePair || embracePlausible)
    }.flatMap { pair =>
      distances.get(pair).flatMap { d =>
        val th = thresholdFor(pair)
        if d <= th then
          val stick = if activePairs.contains(pair) then config.hysteresisBonusM else 0.0
          val score = (th - d) + stick
          Some((pair, score, d))
        else None
      }
    }

    // Exact search over all conflict-free subsets of the <= 6 candidates.
    var bestSet: Set[MagnetPair] = Set.empty
    var bestScore: Double        = 0.0
    var bestChanges: Int         = Int.MaxValue
    var bestDistSum: Double      = Double.PositiveInfinity

    def dfs(idx: Int, usedArms: Set[(Dancer, Hand)], chosen: Set[MagnetPair], score: Double, distSum: Double): Unit =
      if idx == candidates.length then
        val changes = (chosen -- activePairs).size + (activePairs.intersect(ContactPairs.toSet) -- chosen).size
        val better =
          score > bestScore + 1e-9 ||
          (math.abs(score - bestScore) <= 1e-9 && (
            changes < bestChanges ||
            (changes == bestChanges && (
              chosen.size > bestSet.size ||
              (chosen.size == bestSet.size && distSum < bestDistSum)
            ))
          ))
        if better then
          bestSet     = chosen
          bestScore   = score
          bestChanges = changes
          bestDistSum = distSum
      else
        val (pair, pScore, pDist) = candidates(idx)
        val pArms = PairArms(pair)
        if !pArms.exists(usedArms.contains) then
          dfs(idx + 1, usedArms ++ pArms, chosen + pair, score + pScore, distSum + pDist)
        dfs(idx + 1, usedArms, chosen, score, distSum)

    dfs(0, Set.empty, Set.empty, 0.0, 0.0)

    // BothHands vs CrossHands: when all four hands are close together, prefer the open BothHands pairing unless the
    // crossed pairing is clearly closer in total.
    val openDouble  = Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    val crossDouble = Set(MagnetPair.RightRight, MagnetPair.LeftLeft)
    val candSet     = candidates.map(_._1).toSet
    if bestSet == crossDouble && openDouble.subsetOf(candSet) then
      val openSum  = distances(MagnetPair.LeftRight) + distances(MagnetPair.RightLeft)
      val crossSum = distances(MagnetPair.RightRight) + distances(MagnetPair.LeftLeft)
      if openSum <= crossSum + config.bothHandsPreferenceM then bestSet = openDouble

    // Derive ElbowUpperArm when both embrace palm contacts are matched and upper-arm distance is in range.
    val hasFullEmbrace =
      bestSet.contains(MagnetPair.LeaderRightToFollowerScapula) &&
      bestSet.contains(MagnetPair.FollowerLeftToLeaderShoulder)
    val elbowThresh = if activePairs.contains(MagnetPair.ElbowUpperArm) then config.elbowExitM else config.elbowEnterM
    val elbowOk     = embraceAllowed && hasFullEmbrace && distances.get(MagnetPair.ElbowUpperArm).exists(_ <= elbowThresh)
    val withElbow = if elbowOk then bestSet + MagnetPair.ElbowUpperArm else bestSet
    // When both closed-side contacts are in range, keep that embrace instead of an Open pairing that
    // reuses the leader's right hand or the follower's left hand (Cross-Body Inside Turn, RL ~24 cm).
    if embracePlausible then
      val kept = withElbow.filterNot { p =>
        p == MagnetPair.RightLeft || p == MagnetPair.RightRight || p == MagnetPair.LeftLeft ||
          p == MagnetPair.LeaderRightToFollowerScapula || p == MagnetPair.FollowerLeftToLeaderShoulder ||
          p == MagnetPair.ElbowUpperArm
      }
      val elbow =
        if distances.getOrElse(MagnetPair.ElbowUpperArm, Double.PositiveInfinity) <= elbowThresh then
          Set(MagnetPair.ElbowUpperArm)
        else Set.empty[MagnetPair]
      kept + MagnetPair.LeaderRightToFollowerScapula + MagnetPair.FollowerLeftToLeaderShoulder ++ elbow
    else withElbow

  /** Applies per-pair enter/exit debouncing while preserving the one-to-one non-conflict invariant. */
  private def advanceDebounce(
      currentActive: Set[MagnetPair],
      timers: Map[MagnetPair, Double],
      wanted: Set[MagnetPair],
      dtSeconds: Double,
      config: LiveHoldConfig
  ): (Set[MagnetPair], Map[MagnetPair, Double]) =
    var nextActive = currentActive
    val nextTimers = scala.collection.mutable.Map.empty[MagnetPair, Double]

    // First process contact pairs so newly-confirmed pairs cleanly replace conflicting ones.
    for pair <- ContactPairs do
      val isOn   = nextActive.contains(pair)
      val wantOn = wanted.contains(pair)
      if isOn == wantOn then
        () // stable; timer resets to 0
      else
        val elapsed = timers.getOrElse(pair, 0.0) + dtSeconds
        val needed  = if wantOn then config.enterDebounceSec else config.exitDebounceSec
        if elapsed + 1e-9 >= needed then
          if wantOn then
            // Drop any currently active pair that shares a hand with the newly confirmed pair.
            nextActive = nextActive.filterNot(other => conflicts(pair, other)) + pair
          else
            nextActive = nextActive - pair
        else
          nextTimers(pair) = elapsed

    // Process ElbowUpperArm: immediately drop if full embrace is no longer active; otherwise debounce normally.
    val hasFullEmbrace =
      nextActive.contains(MagnetPair.LeaderRightToFollowerScapula) &&
      nextActive.contains(MagnetPair.FollowerLeftToLeaderShoulder)
    if !hasFullEmbrace then
      nextActive = nextActive - MagnetPair.ElbowUpperArm
    else
      val isOn   = nextActive.contains(MagnetPair.ElbowUpperArm)
      val wantOn = wanted.contains(MagnetPair.ElbowUpperArm)
      if isOn != wantOn then
        val elapsed = timers.getOrElse(MagnetPair.ElbowUpperArm, 0.0) + dtSeconds
        val needed  = if wantOn then config.enterDebounceSec else config.exitDebounceSec
        if elapsed + 1e-9 >= needed then
          nextActive = if wantOn then nextActive + MagnetPair.ElbowUpperArm else nextActive - MagnetPair.ElbowUpperArm
        else
          nextTimers(MagnetPair.ElbowUpperArm) = elapsed

    (nextActive, nextTimers.toMap)

  /** Maps the active magnet pairs to semantic (Position, HandHold) labels for the UI & diagnostics. */
  def summarizeHold(
      activePairs: Set[MagnetPair],
      sites: Map[AttractorSite, Vec3],
      preferredEmbracePosition: Option[Position] = None,
      knownPosition: Option[Position] = None
  ): (Option[Position], Option[HandHold]) =
    val hasEmbrace =
      activePairs.contains(MagnetPair.LeaderRightToFollowerScapula) &&
      activePairs.contains(MagnetPair.FollowerLeftToLeaderShoulder)
    val pos =
      if hasEmbrace then
        preferredEmbracePosition
          .filter(p => p == Position.Closed || p == Position.HalfOpen)
          .orElse(if knownPosition.contains(Position.Open) then Some(Position.HalfOpen) else Some(Position.Closed))
      else Some(Position.Open)

    val lr = activePairs.contains(MagnetPair.LeftRight)
    val rl = activePairs.contains(MagnetPair.RightLeft)
    val rr = activePairs.contains(MagnetPair.RightRight)
    val ll = activePairs.contains(MagnetPair.LeftLeft)

    val handHold: Option[HandHold] =
      if lr && rl then Some(HandHold.BothHands)
      else if rr && ll then
        val yRR = (for a <- sites.get(AttractorSite.LeaderRightPalm); b <- sites.get(AttractorSite.FollowerRightPalm) yield 0.5 * (a.y + b.y)).getOrElse(0.0)
        val yLL = (for a <- sites.get(AttractorSite.LeaderLeftPalm); b <- sites.get(AttractorSite.FollowerLeftPalm) yield 0.5 * (a.y + b.y)).getOrElse(0.0)
        Some(if yRR >= yLL then HandHold.CrossHandsRightUp else HandHold.CrossHandsLeftUp)
      else if lr then Some(HandHold.LeftRight)
      else if rl then Some(HandHold.RightLeft)
      else if rr then Some(HandHold.RightRight)
      else if ll then Some(HandHold.LeftLeft)
      else None

    (pos, handHold)

  /** When the board label is an Open hold, keep only the palm magnets that belong to that label.
    * A genuine live embrace (Closed / HalfOpen) is kept, so Cross-Body Inside Turn still engages
    * shoulder, scapula and elbow even though its catalog start label is Open, Left-Right.
    * Palm magnets that the live pose has already released stay off.
    */
  def alignWithTable(
      livePairs: Set[MagnetPair],
      livePosition: Option[Position],
      tablePosition: Option[Position],
      tableHandHold: Option[HandHold]
  ): Set[MagnetPair] =
    val openOrUnset = tablePosition.isEmpty || tablePosition.contains(Position.Open)
    if !openOrUnset || tableHandHold.isEmpty then livePairs
    else
      val allowed = HoldAttractors.pairsFor(Some(Position.Open), tableHandHold)
      val embraceLive =
        livePosition.exists(p => p == Position.Closed || p == Position.HalfOpen) &&
          livePairs.contains(MagnetPair.LeaderRightToFollowerScapula) &&
          livePairs.contains(MagnetPair.FollowerLeftToLeaderShoulder)
      val embrace = if embraceLive then livePairs.intersect(EmbracePairs) else Set.empty[MagnetPair]
      val palms = livePairs
        .intersect(allowed)
        .intersect(PalmPairs.toSet)
        .filterNot(p => embrace.nonEmpty && (p.usesArm(Dancer.Leader, Hand.Right) || p.usesArm(Dancer.Follower, Hand.Left)))
      palms ++ embrace

