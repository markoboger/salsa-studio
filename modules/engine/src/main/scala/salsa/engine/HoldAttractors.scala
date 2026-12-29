package salsa.engine

import salsa.dsl.{Dancer, Hand, HandHold, Position}

/** Local bone-space anchor of a body surface attractor ("magnet") on a dancer rig.
  *
  * Coordinates are in the bone's local frame (SMPL-X T-pose convention: +x = dancer's left, +y = up, +z = forward).
  * When the primary bone is absent (e.g. on the procedural mannequin), fallbackBone / fallbackOffset are used instead.
  */
final case class SurfaceAnchor(
    boneName: String,
    localOffset: Vec3,
    fallbackBoneName: String,
    fallbackOffset: Vec3
)

/** Body-surface magnetic attractors: Leader's right shoulder, Follower's left shoulder blade, all four palms, and the elbow / upper-arm pair. */
enum AttractorSite(val id: String, val dancer: Dancer, val label: String, val handSide: Option[Hand]):
  case LeaderRightShoulder
      extends AttractorSite("leader-right-shoulder", Dancer.Leader, "Leader Right Shoulder", None)
  case FollowerLeftShoulderBlade
      extends AttractorSite("follower-left-scapula", Dancer.Follower, "Follower Left Shoulder Blade", None)
  case LeaderLeftPalm
      extends AttractorSite("leader-left-palm", Dancer.Leader, "Leader Left Palm", Some(Hand.Left))
  case LeaderRightPalm
      extends AttractorSite("leader-right-palm", Dancer.Leader, "Leader Right Palm", Some(Hand.Right))
  case FollowerLeftPalm
      extends AttractorSite("follower-left-palm", Dancer.Follower, "Follower Left Palm", Some(Hand.Left))
  case FollowerRightPalm
      extends AttractorSite("follower-right-palm", Dancer.Follower, "Follower Right Palm", Some(Hand.Right))
  case LeaderRightUpperArmOuter
      extends AttractorSite("leader-right-upper-arm", Dancer.Leader, "Leader Right Upper Arm", None)
  case FollowerLeftUpperArmInner
      extends AttractorSite("follower-left-upper-arm", Dancer.Follower, "Follower Left Upper Arm", None)

  def isPalm: Boolean = handSide.isDefined
  def isUpperArm: Boolean = this == LeaderRightUpperArmOuter || this == FollowerLeftUpperArmInner
  def armKey: Option[(Dancer, Hand)] = handSide.map(s => (dancer, s))

object AttractorSite:
  val All: Vector[AttractorSite] = values.toVector

  def palmOf(dancer: Dancer, side: Hand): AttractorSite = (dancer, side) match
    case (Dancer.Leader, Hand.Left)    => LeaderLeftPalm
    case (Dancer.Leader, Hand.Right)   => LeaderRightPalm
    case (Dancer.Follower, Hand.Left)  => FollowerLeftPalm
    case (Dancer.Follower, Hand.Right) => FollowerRightPalm

  /** Canonical surface anchor offsets in SMPL-X local bone coordinates (metres), with mannequin fallbacks. */
  def anchorOf(site: AttractorSite): SurfaceAnchor = site match
    case LeaderRightShoulder =>
      // RightShoulder is the clavicle/shoulder girdle bone (moves with shrug/torso without spinning with arm twist).
      // RightArm sits at (-0.10, +0.055, -0.011) from RightShoulder; top-outer deltoid surface is ~4.5 cm above it.
      // Moved medially toward the neck and posteriorly onto the back slope of the shoulder (Marko: "zwischen Schulter
      // und Nacken, etwa in der Mitte, etwas weiter hinten als die Mitte der Schulter"). RightArm (shoulder joint) is at
      // x = -0.10, Neck at x = +0.05 in the RightShoulder frame, so x = -0.025 is about halfway; z = -0.045 lies behind
      // the middle of the shoulder depth (about z = -0.02) on the upper-back side of the trapezius ridge. y is the
      // clothed shoulder surface there (checked on the SMPL-X / FlowHMR / PromptHMR meshes, within ~1 cm of the skin).
      // Marko: about 10 cm further outward (toward the right shoulder tip, -x) and 5 cm further back (-z).
      // RightArm is at x ~= -0.10 and Neck at x ~= +0.05, so -x is outward. Keeping y = 0.132 would float
      // about 4 cm above the clothed back/outer shoulder; y = 0.055 sits on that surface (within ~1 cm on
      // the PromptHMR, FlowHMR and GVHMR clothed meshes). The Spine2 fallback follows the same world shift,
      // which lands near (-0.194, 0.110, -0.087) on the mannequin/clothed surface.
      SurfaceAnchor("RightShoulder", Vec3(-0.125, 0.055, -0.095), "Spine2", Vec3(-0.194, 0.110, -0.087))
    case FollowerLeftShoulderBlade =>
      // Upper-left back surface over the left scapula: 9 cm left (+x), 6 cm above Spine2 (+y), 11 cm behind (-z).
      SurfaceAnchor("Spine2", Vec3(0.09, 0.06, -0.11), "Spine", Vec3(0.09, 0.24, -0.11))
    case LeaderLeftPalm | FollowerLeftPalm =>
      // LeftHand -> LeftHandMiddle1 is (+0.111, -0.007, -0.004); palm surface center is ~6.5 cm out, 2 cm palmar (-y).
      SurfaceAnchor("LeftHand", Vec3(0.065, -0.02, 0.0), "LeftForeArm", Vec3(0.0, -(ArmProportions.Forearm + ArmProportions.HandLength * 0.5), 0.0))
    case LeaderRightPalm | FollowerRightPalm =>
      SurfaceAnchor("RightHand", Vec3(-0.065, -0.02, 0.0), "RightForeArm", Vec3(0.0, -(ArmProportions.Forearm + ArmProportions.HandLength * 0.5), 0.0))
    case LeaderRightUpperArmOuter =>
      SurfaceAnchor("RightForeArm", Vec3(0.0, 0.05, 0.0), "RightArm", Vec3(0.0, -0.20, 0.0))
    case FollowerLeftUpperArmInner =>
      SurfaceAnchor("LeftForeArm", Vec3(0.0, 0.05, 0.0), "LeftArm", Vec3(0.0, -0.20, 0.0))

/** A magnetic attraction pair between two body-surface attractors. */
enum MagnetPair(val id: String, val label: String, val a: AttractorSite, val b: AttractorSite):
  case LeaderRightToFollowerScapula
      extends MagnetPair("l-right-scapula", "L Right → F Scapula", AttractorSite.LeaderRightPalm, AttractorSite.FollowerLeftShoulderBlade)
  case FollowerLeftToLeaderShoulder
      extends MagnetPair("f-left-shoulder", "F Left → L Shoulder", AttractorSite.FollowerLeftPalm, AttractorSite.LeaderRightShoulder)
  case LeftRight
      extends MagnetPair("left-right", "L Left ↔ F Right", AttractorSite.LeaderLeftPalm, AttractorSite.FollowerRightPalm)
  case RightLeft
      extends MagnetPair("right-left", "L Right ↔ F Left", AttractorSite.LeaderRightPalm, AttractorSite.FollowerLeftPalm)
  case RightRight
      extends MagnetPair("right-right", "L Right ↔ F Right", AttractorSite.LeaderRightPalm, AttractorSite.FollowerRightPalm)
  case LeftLeft
      extends MagnetPair("left-left", "L Left ↔ F Left", AttractorSite.LeaderLeftPalm, AttractorSite.FollowerLeftPalm)
  case ElbowUpperArm
      extends MagnetPair("elbow-upper-arm", "L Elbow ↔ F Elbow", AttractorSite.LeaderRightUpperArmOuter, AttractorSite.FollowerLeftUpperArmInner)

  def isElbowPair: Boolean = this == ElbowUpperArm
  def isBodyContact: Boolean = !isElbowPair && (!a.isPalm || !b.isPalm)
  def isHandToHand: Boolean  = a.isPalm && b.isPalm
  def usesArm(dancer: Dancer, side: Hand): Boolean =
    a.armKey.contains((dancer, side)) || b.armKey.contains((dancer, side))

  /** Two hand-to-hand magnet pairs conflict when they share a Leader hand or a Follower hand
    * (one hand must never attract both of the partner's hands simultaneously).
    */
  def conflictsHandToHand(other: MagnetPair): Boolean =
    this != other && isHandToHand && other.isHandToHand &&
      (a == other.a || a == other.b || b == other.a || b == other.b)

object MagnetPair:
  val All: Vector[MagnetPair] = values.toVector

  def parse(id: String): Option[MagnetPair] = All.find(_.id == id)

  def handPair(leaderHand: Hand, followerHand: Hand): MagnetPair = (leaderHand, followerHand) match
    case (Hand.Left, Hand.Right)  => LeftRight
    case (Hand.Right, Hand.Left)  => RightLeft
    case (Hand.Right, Hand.Right) => RightRight
    case (Hand.Left, Hand.Left)   => LeftLeft

/** Visual state of one magnet pair button: auto-enabled pairs are turquoise, manually overridden pairs yellow. */
enum MagnetVisualState(val cssClass: String):
  /** Not active and not manually overridden. */
  case Off extends MagnetVisualState("")
  /** Active because Auto from hold turned it on (turquoise). */
  case AutoOn extends MagnetVisualState("active auto")
  /** Manually forced on, while Auto from hold would leave it off (yellow, filled). */
  case ManualOn extends MagnetVisualState("active overridden manual-on")
  /** Manually forced off, while Auto from hold would turn it on (yellow outline). */
  case ManualOff extends MagnetVisualState("overridden manual-off")

  def isManual: Boolean = this == ManualOn || this == ManualOff
  def isOn: Boolean     = this == AutoOn || this == ManualOn

/** User-controlled settings for the magnetic hold attractors. */
final case class MagnetSettings(
    enabled: Boolean = true,
    autoFromHold: Boolean = true,
    showMarkers: Boolean = false,
    strength: Double = 1.0,
    pairOverrides: Map[MagnetPair, Boolean] = Map.empty,
    autoSpacing: Boolean = true
):
  def clampedStrength: Double = math.max(0.0, math.min(MagnetSettings.MaxStrength, if strength.isNaN || strength.isInfinite then 1.0 else strength))

  def toggled: MagnetSettings = copy(enabled = !enabled)

  def withStrength(s: Double): MagnetSettings = copy(strength = math.max(0.0, math.min(MagnetSettings.MaxStrength, s)))

  def togglePair(pair: MagnetPair, autoPairs: Set[MagnetPair]): MagnetSettings =
    val effectiveNow = copy(enabled = true).effectivePairsFromAuto(autoPairs)
    val currentlyOn  = effectiveNow.contains(pair)
    val nextOn       = !currentlyOn
    val autoVal      = autoFromHold && autoPairs.contains(pair)
    var nextMap      = if nextOn == autoVal then pairOverrides.removed(pair) else pairOverrides.updated(pair, nextOn)
    if nextOn && pair.isHandToHand then
      for other <- MagnetPair.All if pair.conflictsHandToHand(other) do
        val otherAuto = autoFromHold && autoPairs.contains(other)
        nextMap = if otherAuto then nextMap.updated(other, false) else nextMap.removed(other)
    copy(pairOverrides = nextMap)

  /** Visual state of a pair button for the given auto-detected pairs. Uses the pair state as if magnets were
    * switched on, so the buttons keep showing which pairs are selected while the master switch is off.
    * A pair counts as manually overridden when its shown state differs from what Auto from hold alone would show
    * (a stored override that meanwhile agrees with the automatic state is not an override any more).
    */
  def visualState(pair: MagnetPair, autoPairs: Set[MagnetPair]): MagnetVisualState =
    val on      = copy(enabled = true).effectivePairsFromAuto(autoPairs).contains(pair)
    val autoVal = autoFromHold && autoPairs.contains(pair)
    if on && !autoVal then MagnetVisualState.ManualOn
    else if !on && autoVal then
      // off although Auto from hold wants it on: manual only if switched off by hand or displaced by a manual hand pair
      val displaced = pair.isHandToHand && MagnetPair.All.exists(o =>
        o.conflictsHandToHand(pair) && pairOverrides.get(o).contains(true) &&
          copy(enabled = true).effectivePairsFromAuto(autoPairs).contains(o))
      if pairOverrides.get(pair).contains(false) || displaced then MagnetVisualState.ManualOff else MagnetVisualState.Off
    else if on then MagnetVisualState.AutoOn
    else MagnetVisualState.Off

  def clearOverrides: MagnetSettings = copy(pairOverrides = Map.empty)

  /** Active magnet pairs for the given auto-detected pair set, applying user overrides with strict 1-to-1
    * palm-to-palm exclusivity (manual overrides take precedence over auto-detected pairs so one hand can
    * never pull both partner hands). Empty when disabled.
    */
  def effectivePairsFromAuto(autoPairs: Set[MagnetPair]): Set[MagnetPair] =
    if !enabled then Set.empty
    else
      val base = if autoFromHold then autoPairs else Set.empty[MagnetPair]
      val raw  = pairOverrides.foldLeft(base) { case (acc, (pair, on)) => if on then acc + pair else acc - pair }
      val nonHand = raw.filterNot(_.isHandToHand)
      val manualHand = MagnetPair.All.filter(p => p.isHandToHand && pairOverrides.get(p).contains(true) && raw.contains(p))
      val autoHand   = MagnetPair.All.filter(p => p.isHandToHand && !pairOverrides.get(p).contains(true) && raw.contains(p))
      val keptHand   = scala.collection.mutable.ArrayBuffer.empty[MagnetPair]
      for p <- manualHand ++ autoHand do
        if !keptHand.exists(k => k.conflictsHandToHand(p)) then keptHand += p
      nonHand ++ keptHand

  /** Active magnet pairs for the given recognized hold state. Empty when magnets are disabled. */
  def effectivePairs(position: Option[Position], handHold: Option[HandHold]): Set[MagnetPair] =
    effectivePairsFromAuto(HoldAttractors.pairsFor(position, handHold))

object MagnetSettings:
  /** Highest selectable magnet strength: 4.0 = 400 %. */
  val MaxStrength: Double = 4.0
  val Default: MagnetSettings = MagnetSettings()

object MagnetSettingsCodec:
  val StorageKey: String = "salsa-studio:hold-magnets:v2"

  def encode(s: MagnetSettings): String =
    val overrides = s.pairOverrides.toVector.sortBy(_._1.id).map { (p, on) => p.id -> Json.Bool(on) }
    Json.Obj(Vector(
      "version"       -> Json.Num(1),
      "enabled"       -> Json.Bool(s.enabled),
      "autoFromHold"  -> Json.Bool(s.autoFromHold),
      "showMarkers"   -> Json.Bool(s.showMarkers),
      "strength"      -> Json.Num(math.rint(s.clampedStrength * 1000.0) / 1000.0),
      "pairOverrides" -> Json.Obj(overrides),
      "autoSpacing"   -> Json.Bool(s.autoSpacing)
    )).render

  def decode(text: String): Either[String, MagnetSettings] =
    Json.parse(text).map { j =>
      val enabled      = j.field("enabled").collect { case Json.Bool(b) => b }.getOrElse(true)
      val autoFromHold = j.field("autoFromHold").collect { case Json.Bool(b) => b }.getOrElse(true)
      val showMarkers  = j.field("showMarkers").collect { case Json.Bool(b) => b }.getOrElse(false)
      val strength     = j.field("strength").flatMap(_.num).getOrElse(1.0)
      val overrides = j.field("pairOverrides") match
        case Some(Json.Obj(fields)) =>
          fields.flatMap { (k, v) =>
            for p <- MagnetPair.parse(k); on <- (v match { case Json.Bool(b) => Some(b); case _ => None }) yield p -> on
          }.toMap
        case _ => Map.empty[MagnetPair, Boolean]
      val autoSpacing = j.field("autoSpacing").collect { case Json.Bool(b) => b }.getOrElse(true)
      MagnetSettings(enabled, autoFromHold, showMarkers, math.max(0.0, math.min(MagnetSettings.MaxStrength, strength)), overrides, autoSpacing)
    }

/** Smooth transition weights per magnet pair so hands ramp in and out across bar/hold changes without snapping. */
final case class MagnetBlendState(rawWeights: Map[MagnetPair, Double] = Map.empty):
  /** Smoothstep-eased weight in [0, 1] for a pair. */
  def weightOf(pair: MagnetPair): Double =
    val t = math.max(0.0, math.min(1.0, rawWeights.getOrElse(pair, 0.0)))
    t * t * (3.0 - 2.0 * t)

  /** All pairs with non-negligible eased weight. */
  def effectiveWeights: Map[MagnetPair, Double] =
    rawWeights.flatMap { (p, _) =>
      val w = weightOf(p)
      if w > 1e-4 then Some(p -> w) else None
    }

  def isEmpty: Boolean = effectiveWeights.isEmpty

  /** Advances weights towards `active` over `dtSeconds`. If `dtSeconds <= 0` or `rampSeconds <= 0`, snaps immediately. */
  def step(active: Set[MagnetPair], dtSeconds: Double, rampSeconds: Double = HoldAttractors.DefaultRampSeconds): MagnetBlendState =
    if dtSeconds <= 0.0 || rampSeconds <= 0.0 || dtSeconds.isNaN || dtSeconds.isInfinite then snap(active)
    else
      val delta = math.min(1.0, dtSeconds / rampSeconds)
      val next = (rawWeights.keySet ++ active).flatMap { pair =>
        val cur    = rawWeights.getOrElse(pair, 0.0)
        val target = if active.contains(pair) then 1.0 else 0.0
        val moved =
          if cur < target then math.min(target, cur + delta)
          else math.max(target, cur - delta)
        if moved > 1e-6 then Some(pair -> moved) else None
      
      }.toMap
      MagnetBlendState(next)

  /** Sets weights immediately to 1.0 for active pairs and 0.0 for all others. */
  def snap(active: Set[MagnetPair]): MagnetBlendState =
    MagnetBlendState(active.map(_ -> 1.0).toMap)

object MagnetBlendState:
  val Empty: MagnetBlendState = MagnetBlendState()

/** Diagnostic summary for one magnetic pair after solving. */
final case class MagnetPairStat(
    pair: MagnetPair,
    weight: Double,
    beforeDistance: Double,
    afterDistance: Double,
    meetingPoint: Vec3,
    clamped: Boolean
)

/** Solved magnetic arm targets in world coordinates. */
final case class MagnetSolveResult(
    wristTargets: Map[(Dancer, Hand), Vec3],
    armOffsets: Map[(Dancer, Hand), Vec3],
    pairStats: Vector[MagnetPairStat]
):
  def isEmpty: Boolean = armOffsets.isEmpty
  def offsetFor(dancer: Dancer, side: Hand): Option[Vec3] = armOffsets.get((dancer, side))

object MagnetSolveResult:
  val Empty: MagnetSolveResult = MagnetSolveResult(Map.empty, Map.empty, Vector.empty)

/** Magnetic hold attractor mapping and reachability-safe attraction solver.
  *
  * Maps recognized Salsa positions (Closed, HalfOpen, Open) and handholds to active surface-magnet pairs, and solves
  * smooth, reach-clamped world-space wrist targets so the existing 2-bone arm IK (ArmIk) pulls palms onto shoulders,
  * shoulder blades, or partner palms with natural arm and elbow posture.
  */
object HoldAttractors:
  val DefaultRampSeconds: Double = 0.25
  /** Full attraction strength up to this separation (metres). */
  val DefaultSoftDistance: Double = 0.55
  /** Beyond this separation (metres), attraction tapers smoothly to zero so wide spins do not yank arms. */
  val DefaultMaxDistance: Double = 0.90
  /** Keep solved wrists at least this far inside full arm extension so elbows retain a natural micro-bend. */
  val DefaultReachMargin: Double = 0.015
  /** Reach margin at maximum boost (400 %): arms may straighten a little more to close a contact. */
  val BoostedReachMargin: Double = 0.005
  /** Master strength sanitized to [0, MaxStrength]; NaN / infinite fall back to 1.0. */
  def sanitizeStrength(strength: Double): Double =
    math.max(0.0, math.min(MagnetSettings.MaxStrength, if strength.isNaN || strength.isInfinite then 1.0 else strength))

  /** Boost factor in [1, MaxStrength]: 1.0 for every strength <= 100 %, growing linearly up to 4.0 at 400 %. */
  def strengthBoost(strength: Double): Double = math.max(1.0, sanitizeStrength(strength))

  /** 0.0 at boost 1 (strength <= 100 %), 1.0 at maximum boost (400 %). */
  private def boostFraction(boost: Double): Double =
    math.max(0.0, math.min(1.0, (boost - 1.0) / (MagnetSettings.MaxStrength - 1.0)))

  /** Hand-to-hand magnet pairs for a DSL HandHold. */
  def handPairsFor(hold: HandHold): Set[MagnetPair] =
    hold.pairs.map((l, f) => MagnetPair.handPair(l, f)).toSet

  /** Maps a recognized Position and optional HandHold to the magnetic pairs that should engage. */
  def pairsFor(position: Option[Position], handHold: Option[HandHold]): Set[MagnetPair] =
    position match
      case Some(Position.Closed) =>
        val embrace = Set(MagnetPair.LeaderRightToFollowerScapula, MagnetPair.FollowerLeftToLeaderShoulder, MagnetPair.ElbowUpperArm)
        val extra = handHold
          .map(handPairsFor)
          .getOrElse(Set(MagnetPair.LeftRight))
          .filterNot(p => p.usesArm(Dancer.Leader, Hand.Right) || p.usesArm(Dancer.Follower, Hand.Left))
        embrace ++ (if extra.isEmpty then Set(MagnetPair.LeftRight) else extra)
      case Some(Position.HalfOpen) =>
        val embrace = Set(MagnetPair.LeaderRightToFollowerScapula, MagnetPair.FollowerLeftToLeaderShoulder, MagnetPair.ElbowUpperArm)
        val extra = handHold
          .map(handPairsFor)
          .getOrElse(Set(MagnetPair.LeftRight))
          .filterNot(p => p.usesArm(Dancer.Leader, Hand.Right) || p.usesArm(Dancer.Follower, Hand.Left))
        embrace ++ extra
      case _ =>
        handHold.map(handPairsFor).getOrElse(Set.empty)

  /** Reads the active Position and HandHold at an arbitrary (bar, count) of the table. */
  def detectHoldAt(table: LeaderboardTable, bar: Int, count: Int): (Option[Position], Option[HandHold]) =
    if ClipHoldAnnotation.isFreeSpin(table.figureName, bar, count) then (table.barStartPosition(bar).orElse(Some(Position.Open)), None)
    else
      detectHoldAtCarried(table, bar, count)

  private def detectHoldAtCarried(table: LeaderboardTable, bar: Int, count: Int): (Option[Position], Option[HandHold]) =
    val pos = table.barStartPosition(bar)
    val c   = math.max(1, count)
    val rowHold =
      table.rows.find(r => r.bar == bar && r.count == c).flatMap(_.handHold)
        .orElse(
          table.rows
            .filter(r => r.bar == bar && r.count <= c && r.handHold.isDefined)
            .lastOption
            .flatMap(_.handHold)
        )
        .orElse(table.barStartHandHold(bar))
    (pos, rowHold)

  /** Reads the active Position and HandHold at the table's active bar/count. */
  def detectHold(table: LeaderboardTable): (Option[Position], Option[HandHold]) =
    detectHoldAt(table, table.activeBar, table.activeCount)

  /** Smoothstep distance falloff in [0, 1]: 1 within softDistance, 0 beyond maxDistance. */
  def distanceFalloff(distance: Double, softDistance: Double = DefaultSoftDistance, maxDistance: Double = DefaultMaxDistance): Double =
    if distance.isNaN || distance.isInfinite then 0.0
    else if distance <= softDistance then 1.0
    else if maxDistance <= softDistance || distance >= maxDistance then 0.0
    else
      val u = (distance - softDistance) / (maxDistance - softDistance)
      val s = u * u * (3.0 - 2.0 * u)
      1.0 - s

  /** Clamps a desired wrist position to the arm's reachable shell around the shoulder, reporting whether clamping occurred. */
  def clampWristToReach(chain: ArmChain, targetWrist: Vec3, reachMargin: Double = DefaultReachMargin): (Vec3, Boolean) =
    val upper = chain.upperLength
    val lower = chain.lowerLength
    if upper < 1e-6 || lower < 1e-6 then (chain.hand, true)
    else
      val maxR = math.max(upper + lower - reachMargin, 1e-3)
      val minR = math.min(math.abs(upper - lower) + 0.02, maxR)
      val d    = targetWrist - chain.shoulder
      val raw  = d.length
      if raw.isNaN || raw.isInfinite || raw < 1e-9 then (chain.shoulder + Vec3(0, -1, 0) * minR, true)
      else if raw > maxR then (chain.shoulder + d * (maxR / raw), true)
      else if raw < minR then (chain.shoulder + d * (minR / raw), true)
      else (targetWrist, false)

  private def finite(v: Vec3): Boolean =
    !(v.x.isNaN || v.y.isNaN || v.z.isNaN || v.x.isInfinite || v.y.isInfinite || v.z.isInfinite)

  /** Solves world-space wrist targets and offsets for all active magnetic pairs.
    *
    * @param sites       Current world positions of the surface attractors before magnetic pull.
    * @param arms        Current world-space ArmChain (shoulder, elbow, wrist) for each available arm.
    * @param pairWeights Effective [0, 1] weight per magnet pair (e.g. from MagnetBlendState.effectiveWeights).
    * @param strength    Master attraction strength in [0, MaxStrength] (0 %..400 %). Up to 1.0 it scales the pull
    *                    fraction exactly as before. Above 1.0 the excess acts as a boost: the distance falloff range
    *                    (softDistance, maxDistance) widens proportionally, partial pair weights are amplified, and the
    *                    reach margin tightens toward BoostedReachMargin, while the pull fraction itself never exceeds
    *                    1.0 so a hand never travels past its target.
    */
  /** Enforces strict 1-to-1 palm-to-palm exclusivity on pair weights (keeping the strongest pair whenever two
    * hand-to-hand pairs share a Leader or Follower hand, e.g. during a blend transition or conflicting overrides).
    */
  def exclusiveHandWeights(pairWeights: Map[MagnetPair, Double]): Map[MagnetPair, Double] =
    val nonHand = pairWeights.filter { case (p, w) => !p.isHandToHand && w > 1e-6 }
    val handCands = MagnetPair.All.zipWithIndex
      .flatMap { case (p, idx) =>
        if !p.isHandToHand then None
        else pairWeights.get(p).filter(_ > 1e-6).map(w => (p, w, idx))
      }
      .sortBy { case (_, w, idx) => (-w, idx) }
    val chosen = scala.collection.mutable.ArrayBuffer.empty[(MagnetPair, Double)]
    for (p, w, _) <- handCands do
      if !chosen.exists { case (k, _) => k.conflictsHandToHand(p) } then chosen += (p -> w)
    nonHand ++ chosen

  def solve(
      sites: Map[AttractorSite, Vec3],
      arms: Map[(Dancer, Hand), ArmChain],
      pairWeights: Map[MagnetPair, Double],
      strength: Double = 1.0,
      softDistance: Double = DefaultSoftDistance,
      maxDistance: Double = DefaultMaxDistance,
      reachMargin: Double = DefaultReachMargin
  ): MagnetSolveResult =
    val cleanWeights = exclusiveHandWeights(pairWeights)
    val masterAll = sanitizeStrength(strength)
    val master    = math.min(1.0, masterAll)
    val boost     = math.max(1.0, masterAll)
    if master <= 1e-6 || cleanWeights.isEmpty then MagnetSolveResult.Empty
    else
      val softEff  = if boost > 1.0 then softDistance * boost else softDistance
      val maxEff   = if boost > 1.0 then maxDistance * boost else maxDistance
      val reachEff =
        if boost > 1.0 then reachMargin + (math.min(reachMargin, BoostedReachMargin) - reachMargin) * boostFraction(boost)
        else reachMargin
      // Accumulate weighted wrist delta proposals per arm so multiple pairs touching the same hand blend cleanly.
      val accum = scala.collection.mutable.Map.empty[(Dancer, Hand), (Vec3, Double)]
      val stats = Vector.newBuilder[MagnetPairStat]

      def propose(armKey: (Dancer, Hand), delta: Vec3, weight: Double): Unit =
        if weight > 1e-6 && finite(delta) then
          val (sum, wSum) = accum.getOrElse(armKey, (Vec3.Zero, 0.0))
          accum(armKey) = (sum + delta * weight, wSum + weight)

      for pair <- MagnetPair.All do
        val rawW = cleanWeights.getOrElse(pair, 0.0)
        if rawW > 1e-6 && !pair.isElbowPair then
          (sites.get(pair.a), sites.get(pair.b)) match
            case (Some(posA), Some(posB)) if finite(posA) && finite(posB) =>
              val beforeDist = posA.distance(posB)
              val w          = math.max(0.0, math.min(1.0, rawW * masterAll * distanceFalloff(beforeDist, softEff, maxEff)))
              if w > 1e-6 then
                if pair.isBodyContact then
                  // Pull the palm site toward the stationary body-surface site.
                  val (palmSite, palmPos, surfacePos) =
                    if pair.a.isPalm then (pair.a, posA, posB) else (pair.b, posB, posA)
                  for
                    armKey <- palmSite.armKey
                    chain  <- arms.get(armKey)
                  do
                    val palmOffset            = palmPos - chain.hand
                    val desiredPalm           = palmPos.lerp(surfacePos, w)
                    val desiredWrist          = desiredPalm - palmOffset
                    val (clampedWrist, clamp) = clampWristToReach(chain, desiredWrist, reachEff)
                    val solvedPalm            = clampedWrist + palmOffset
                    propose(armKey, clampedWrist - chain.hand, w)
                    stats += MagnetPairStat(pair, w, beforeDist, solvedPalm.distance(surfacePos), surfacePos, clamp)
                else
                  // Hand-to-hand: pull both palms mutually toward a reachability-safe meeting point.
                  for
                    keyA   <- pair.a.armKey
                    keyB   <- pair.b.armKey
                    chainA <- arms.get(keyA)
                    chainB <- arms.get(keyB)
                  do
                    val offA = posA - chainA.hand
                    val offB = posB - chainB.hand
                    val rawMid = posA.lerp(posB, 0.5)
                    // Check reachability of the midpoint for both arms; if one arm is tighter, shift the meeting
                    // point toward what both arms can reach so neither arm hyperextends.
                    val (reachWristA, clampA0) = clampWristToReach(chainA, rawMid - offA, reachEff)
                    val (reachWristB, clampB0) = clampWristToReach(chainB, rawMid - offB, reachEff)
                    val reachPalmA = reachWristA + offA
                    val reachPalmB = reachWristB + offB
                    val meetingPoint =
                      if !clampA0 && !clampB0 then rawMid
                      else reachPalmA.lerp(reachPalmB, 0.5)

                    val desiredPalmA          = posA.lerp(meetingPoint, w)
                    val desiredPalmB          = posB.lerp(meetingPoint, w)
                    val (finalWristA, clampA) = clampWristToReach(chainA, desiredPalmA - offA, reachEff)
                    val (finalWristB, clampB) = clampWristToReach(chainB, desiredPalmB - offB, reachEff)
                    val solvedPalmA           = finalWristA + offA
                    val solvedPalmB           = finalWristB + offB
                    propose(keyA, finalWristA - chainA.hand, w)
                    propose(keyB, finalWristB - chainB.hand, w)
                    stats += MagnetPairStat(
                      pair,
                      w,
                      beforeDist,
                      solvedPalmA.distance(solvedPalmB),
                      meetingPoint,
                      clampA || clampB
                    )
            case _ => ()

      val wristTargets = Map.newBuilder[(Dancer, Hand), Vec3]
      val armOffsets   = Map.newBuilder[(Dancer, Hand), Vec3]
      for (armKey, (sumDelta, wSum)) <- accum; chain <- arms.get(armKey) if wSum > 1e-6 do
        val avgDelta        = sumDelta * (1.0 / wSum)
        val (clamped, _)    = clampWristToReach(chain, chain.hand + avgDelta, reachEff)
        val finalOffset     = clamped - chain.hand
        if finalOffset.length > 1e-6 then
          wristTargets += armKey -> clamped
          armOffsets   += armKey -> finalOffset

      MagnetSolveResult(wristTargets.result(), armOffsets.result(), stats.result())

  val ElbowMagnetProximal: Double = 0.20
  val UpperArmRadius: Double = 0.045
  val SpacingThreshold: Double = 0.08
  val SpacingMax: Double = 0.08
  val SpacingRamp: Double = 0.04
  val SpacingGain: Double = 0.40

  /** Surface point on the upper arm, slightly proximal to the elbow.
    * topSide true: outer / upper surface (Leader right upper arm).
    * topSide false: inner / underside (Follower left upper arm).
    */
  def upperArmSurfacePoint(
      shoulder: Vec3,
      elbow: Vec3,
      topSide: Boolean,
      proximal: Double = ElbowMagnetProximal,
      radius: Double = UpperArmRadius
  ): Vec3 =
    val axis = elbow - shoulder
    val along = if axis.length < 1e-9 then Vec3(0, -1, 0) else axis.normalized
    val center = elbow.lerp(shoulder, math.max(0.0, math.min(0.45, proximal)))
    val up = Vec3(0, 1, 0)
    var n = up - along * up.dot(along)
    if n.length < 1e-6 then
      val side = Vec3(0, 0, 1)
      n = side - along * side.dot(along)
    if n.length < 1e-6 then n = Vec3(1, 0, 0) - along * along.x
    n = n.normalized
    if !topSide then n = n * -1.0
    center + n * radius

  def leaderElbowMagnet(chain: ArmChain): Vec3 =
    upperArmSurfacePoint(chain.shoulder, chain.elbow, topSide = true)

  def followerElbowMagnet(chain: ArmChain): Vec3 =
    upperArmSurfacePoint(chain.shoulder, chain.elbow, topSide = false)

  private def rotateAround(v: Vec3, axis: Vec3, angle: Double): Vec3 =
    val k = axis.normalized
    val c = math.cos(angle)
    val sn = math.sin(angle)
    v * c + k.cross(v) * sn + k * (k.dot(v) * (1.0 - c))

  final case class ElbowSeat(
      followerElbow: Vec3,
      leaderSite: Vec3,
      followerSite: Vec3,
      beforeDistance: Double,
      afterDistance: Double,
      elbowAbove: Boolean,
      leaderElbow: Vec3 = Vec3.Zero
  )

  /** Rotates the follower left elbow around the shoulder-hand axis so her inner upper-arm magnet meets the
    * leader outer upper-arm magnet, preferring poses where her elbow is above his magnet point.
    */
  def seatFollowerElbow(leader: ArmChain, follower: ArmChain, weight: Double): ElbowSeat =
    seatMutualElbows(leader, follower, weight, leaderShare = 0.0)

  /** Largest swivel (radians) of the leader's right elbow around his shoulder-hand axis (~35 deg), so his dance frame stays natural. */
  val LeaderElbowSwivelMax: Double = 0.61
  /** Share of the elbow seating done by the leader's right elbow (the follower's left elbow does the larger share). */
  val LeaderElbowShare: Double = 0.35

  /** Circle of possible elbow positions around the shoulder-hand axis (swivel), or None if degenerate. */
  private final case class SwivelCircle(center: Vec3, axis: Vec3, radial: Vec3):
    def elbowAt(angle: Double): Vec3 = center + rotateAround(radial, axis, angle)

  private def swivelCircle(chain: ArmChain): Option[SwivelCircle] =
    val axisRaw = chain.hand - chain.shoulder
    if axisRaw.length < 1e-6 then None
    else
      val axis  = axisRaw.normalized
      val dist  = axisRaw.length
      val upper = chain.upperLength
      val lower = chain.lowerLength
      val a      = (upper * upper - lower * lower + dist * dist) / (2 * dist)
      val center = chain.shoulder + axis * a
      val radial = chain.elbow - center
      val perp   = radial - axis * radial.dot(axis)
      if perp.length < 1e-8 then None else Some(SwivelCircle(center, axis, perp))

  /** Mutual elbow seating for MagnetPair.ElbowUpperArm: swivels BOTH the leader's right elbow and the follower's left
    * elbow around their respective shoulder-hand axes (so both palm positions stay fixed). The follower's left elbow
    * does the larger share and seats above the leader's outer upper-arm magnet; the leader's right elbow swivels gently
    * (at most LeaderElbowShare of the follower's swivel, clamped to LeaderElbowSwivelMax) to meet her.
    * `weight` is the pair weight times strength; values above 1 act as the boost of strengths above 100 %.
    */
  def seatMutualElbows(
      leader: ArmChain,
      follower: ArmChain,
      weight: Double,
      leaderShare: Double = LeaderElbowShare
  ): ElbowSeat =
    val rawWeight = if weight.isNaN then 0.0 else weight
    val w = math.max(0.0, math.min(1.0, rawWeight))
    // Above 100 % the extra authority lets the search prefer the tightest contact over the smallest elbow rotation.
    val boost = math.max(1.0, math.min(MagnetSettings.MaxStrength, rawWeight))
    // Same search at every strength >= 100 % (the boost no longer changes the chosen swivel), so elbow seating and the
    // palm contacts it slightly influences stay monotonic from 100 % to 400 %.
    val anglePenalty = 0.004
    val leaderSite0 = leaderElbowMagnet(leader)
    val beforeSite = followerElbowMagnet(follower)
    val beforeDist = beforeSite.distance(leaderSite0)
    val unchanged =
      ElbowSeat(follower.elbow, leaderSite0, beforeSite, beforeDist, beforeDist, follower.elbow.y >= leaderSite0.y - 1e-6, leader.elbow)
    if w <= 1e-6 then unchanged
    else
      (swivelCircle(follower), swivelCircle(leader)) match
        case (None, _) => unchanged
        case (Some(fc), lcOpt) =>
          val share = math.max(0.0, math.min(1.0, leaderShare))
          def leaderAt(angle: Double): ArmChain = lcOpt.map(lc => leader.copy(elbow = lc.elbowAt(angle))).getOrElse(leader)
          def followerAt(angle: Double): ArmChain = follower.copy(elbow = fc.elbowAt(angle))
          def cost(la: Double, fa: Double): Double =
            val l = leaderAt(la)
            val f = followerAt(fa)
            val ls = leaderElbowMagnet(l)
            val fs = followerElbowMagnet(f)
            val below = math.max(0.0, (ls.y + 0.015) - f.elbow.y)
            fs.distance(ls) + below * 1.6 + math.abs(fa) * anglePenalty + math.abs(la) * anglePenalty * 2.0
          // Coarse-to-fine search over both swivel angles.
          var bestL = 0.0
          var bestF = 0.0
          var bestCost = cost(0.0, 0.0)
          def scan(lLo: Double, lHi: Double, fLo: Double, fHi: Double, n: Int): Unit =
            for i <- 0 to n; j <- 0 to n do
              val la = if lcOpt.isEmpty || share <= 0.0 then 0.0 else lLo + (lHi - lLo) * i / n
              val fa = fLo + (fHi - fLo) * j / n
              val laOk = math.abs(la) <= LeaderElbowSwivelMax + 1e-9 && math.abs(la) <= share * math.abs(fa) + 1e-9
              if laOk then
                val c = cost(la, fa)
                if c < bestCost - 1e-12 then
                  bestCost = c
                  bestL = la
                  bestF = fa
          scan(-LeaderElbowSwivelMax, LeaderElbowSwivelMax, -math.Pi, math.Pi, 48)
          val fStep = 2.0 * math.Pi / 48
          val lStep = 2.0 * LeaderElbowSwivelMax / 48
          scan(bestL - lStep, bestL + lStep, bestF - fStep, bestF + fStep, 12)
          val usedL = bestL * w
          val usedF = bestF * w
          val lSeated = leaderAt(usedL)
          val fSeated = followerAt(usedF)
          val ls = leaderElbowMagnet(lSeated)
          val fs = followerElbowMagnet(fSeated)
          ElbowSeat(fSeated.elbow, ls, fs, beforeDist, fs.distance(ls), fSeated.elbow.y + 1e-6 >= ls.y, lSeated.elbow)

  def maxHandDisplacement(result: MagnetSolveResult): Double =
    result.armOffsets.values.map(_.length).maxOption.getOrElse(0.0)

  /** Auto couple spacing. Deliberately independent of magnet strength: spacing only ever grows with the hand
    * displacement measured at the current strength, and is capped at SpacingMax, so raising the strength above
    * 100 % can never push the dancers farther apart than the unboosted spacing would.
    */
  def spacingDelta(handDisplacement: Double, autoSpacing: Boolean): Double =
    if !autoSpacing || handDisplacement.isNaN || handDisplacement.isInfinite || handDisplacement <= SpacingThreshold then 0.0
    else
      val raw = handDisplacement - SpacingThreshold
      val t = math.min(1.0, raw / SpacingRamp)
      val eased = t * t * (3.0 - 2.0 * t)
      math.min(SpacingMax, raw * eased * SpacingGain)

  // ---- Clavicle / shoulder-girdle follow-through -----------------------------------------------------------

  /** Gentle clavicle rotation for one arm: rotate the clavicle (shoulder girdle) by `angleRad` around the world `axis`,
    * which swings the shoulder joint toward the magnetic target.
    */
  final case class ClavicleFollow(axis: Vec3, angleRad: Double):
    def angleDeg: Double = math.toDegrees(angleRad)
    def isZero: Boolean = math.abs(angleRad) < 1e-9

  object ClavicleFollow:
    val None: ClavicleFollow = ClavicleFollow(Vec3(0, 1, 0), 0.0)

  /** Maximum clavicle rotation at 100 % strength (10 deg). */
  val ClavicleMaxAngle100: Double = math.toRadians(10.0)
  /** Maximum clavicle rotation at 400 % strength (18 deg). */
  val ClavicleMaxAngle400: Double = math.toRadians(18.0)
  /** Fraction of the geometrically needed clavicle swing that is actually used (gentle follow-through). */
  val ClavicleGain: Double = 0.6

  /** Anatomical clavicle limit for a magnet strength: 0 at 0 %, rising linearly to ClavicleMaxAngle100 at 100 %,
    * then smoothly (smoothstep) up to ClavicleMaxAngle400 at 400 %.
    */
  def clavicleLimit(strength: Double): Double =
    val s = sanitizeStrength(strength)
    if s <= 1.0 then ClavicleMaxAngle100 * s
    else
      val t = boostFraction(s)
      val e = t * t * (3.0 - 2.0 * t)
      ClavicleMaxAngle100 + (ClavicleMaxAngle400 - ClavicleMaxAngle100) * e

  /** Rotates vector `v` around unit-able `axis` by `angle` (Rodrigues). */
  def rotateVector(v: Vec3, axis: Vec3, angle: Double): Vec3 = rotateAround(v, axis, angle)

  /** Gentle clavicle follow-through for an arm pulled by a magnet.
    *
    * @param clavicle    world position of the clavicle bone (LeftShoulder / RightShoulder)
    * @param chain       current arm chain (shoulder = LeftArm / RightArm joint)
    * @param wristTarget desired wrist position after the magnetic pull
    * @param pull        effective pull in [0, 1] on this arm (0 = no magnet pulls it)
    * @param strength    master magnet strength in [0, 4]
    *
    * The clavicle turns around the axis perpendicular to the clavicle->shoulder and clavicle->target directions so the
    * shoulder joint swings toward the target. The swing grows with how far the target is relative to the arm's reach
    * (largest when the target is near or beyond the reach shell) and is clamped to the anatomical limit.
    */
  def clavicleFollow(
      clavicle: Vec3,
      chain: ArmChain,
      wristTarget: Vec3,
      pull: Double,
      strength: Double
  ): ClavicleFollow =
    val limit = clavicleLimit(strength)
    val p     = if pull.isNaN then 0.0 else math.max(0.0, math.min(1.0, pull))
    if limit <= 1e-9 || p <= 1e-6 || !finite(clavicle) || !finite(wristTarget) then ClavicleFollow.None
    else
      val c = chain.shoulder - clavicle
      val t = wristTarget - clavicle
      if c.length < 1e-4 || t.length < 1e-4 then ClavicleFollow.None
      else
        val cn = c.normalized
        val tn = t.normalized
        val cosA = math.max(-1.0, math.min(1.0, cn.dot(tn)))
        val needed = math.acos(cosA)
        val cross = cn.cross(tn)
        if needed < 1e-6 || cross.length < 1e-9 then ClavicleFollow.None
        else
          val reach = chain.upperLength + chain.lowerLength
          val demand = if reach < 1e-6 then 0.0 else math.max(0.0, math.min(1.0, (wristTarget - chain.shoulder).length / reach))
          // small follow-through even for easy targets, full (gentle) follow when the target is near / beyond reach
          val demandFactor = 0.35 + 0.65 * demand * demand
          // Above 100 % the extra clavicle authority is only granted as far as the target is near or beyond the reach
          // shell; when the arm already reaches comfortably the follow-through stays at its 100 % amount, so raising
          // the strength never rearranges an already closed contact.
          val s = sanitizeStrength(strength)
          val effLimit =
            if s <= 1.0 then limit
            else
              val beyond = math.max(0.0, math.min(1.0, (demand - 0.85) / 0.15))
              ClavicleMaxAngle100 + (limit - ClavicleMaxAngle100) * beyond
          val angle = math.min(effLimit, needed * ClavicleGain * demandFactor * p) * math.min(1.0, effLimit / ClavicleMaxAngle100)
          if angle < 1e-9 then ClavicleFollow.None else ClavicleFollow(cross.normalized, angle)

  // ---- Reach-driven auto couple spacing ---------------------------------------------------------------------

  /** Comfortable arm extension (fraction of full reach) that the handhold should allow. */
  val ComfortExtension: Double = 0.90
  /** Below this extension an arm holding a contact counts as cramped (couple too close). */
  val CrampedExtension: Double = 0.35
  /** Largest distance the couple may be brought closer together by reach-driven spacing (metres). */
  val MaxApproach: Double = 0.30
  /** Largest distance the couple may be pushed apart when actually cramped (metres). */
  val MaxSeparate: Double = 0.06

  /** Signed auto couple spacing driven by the handhold and arm comfort instead of by hand displacement.
    *
    * Positive = push apart, negative = bring closer, 0 = keep the captured / animated spacing.
    * For every active palm contact the distance from the pulling arm's shoulder to the full-strength contact point is
    * compared with that arm's comfortable reach (ComfortExtension * arm length):
    *  - if every contact is comfortably reachable, the spacing stays unchanged (0), so moving the strength slider never
    *    pushes the bodies apart when the spacing is already fine;
    *  - if a contact is beyond comfortable reach, the couple is brought closer by the excess so the arms are not
    *    overextended;
    *  - only if a contact arm is cramped (target closer than CrampedExtension * arm length) the couple is pushed
    *    slightly apart.
    * The result does not depend on magnet strength.
    */
  def reachSpacing(
      sites: Map[AttractorSite, Vec3],
      arms: Map[(Dancer, Hand), ArmChain],
      pairWeights: Map[MagnetPair, Double],
      autoSpacing: Boolean
  ): Double =
    if !autoSpacing then 0.0
    else
      var needClose = 0.0
      var needOpen  = 0.0
      def consider(armKey: (Dancer, Hand), palmSite: Vec3, target: Vec3): Unit =
        for chain <- arms.get(armKey) do
          val reach = chain.upperLength + chain.lowerLength
          if reach > 1e-6 && finite(palmSite) && finite(target) then
            val wristTarget = target - (palmSite - chain.hand)
            val d = (wristTarget - chain.shoulder).length
            val comfort = ComfortExtension * reach
            val cramped = CrampedExtension * reach
            if d > comfort then needClose = math.max(needClose, d - comfort)
            else if d < cramped then needOpen = math.max(needOpen, cramped - d)
      for pair <- MagnetPair.All do
        val w = pairWeights.getOrElse(pair, 0.0)
        if w > 1e-4 && !pair.isElbowPair then
          (sites.get(pair.a), sites.get(pair.b)) match
            case (Some(posA), Some(posB)) =>
              if pair.isBodyContact then
                val (palmSite, palmPos, surfacePos) = if pair.a.isPalm then (pair.a, posA, posB) else (pair.b, posB, posA)
                palmSite.armKey.foreach(k => consider(k, palmPos, surfacePos))
              else
                val mid = posA.lerp(posB, 0.5)
                pair.a.armKey.foreach(k => consider(k, posA, mid))
                pair.b.armKey.foreach(k => consider(k, posB, mid))
            case _ => ()
      val base =
        if needClose > 1e-5 then -math.min(MaxApproach, needClose)
        else if needOpen > 1e-5 then math.min(MaxSeparate, needOpen)
        else 0.0
      // Low open hand-to-hand holds: if the partners are too close for the hands to meet in front of the bodies,
      // push them apart (never pull closer than the reach-driven result would).
      val open = openHoldSeparation(sites, arms, pairWeights)
      if open > 1e-6 && open > base then open else base

  /** Desired horizontal distance from a held arm's shoulder to the hand-contact midpoint, measured toward the
    * partner, for a low open hand-to-hand hold (metres). Measured on good open holds of the captures (~0.29-0.32 m).
    */
  val OpenForwardReach: Double = 0.27
  /** Largest separation added for a too-close open handhold (metres). */
  val OpenSeparateMax: Double = 0.14
  /** Fraction of full arm reach a held arm may use toward the contact after open-hold separation. */
  val OpenReachLimit: Double = 0.98
  /** A hand contact whose midpoint is at least this far above the lower held shoulder counts as overhead
    * (e.g. Right-Right over the follower's head during a spot turn) and is never pushed apart.
    */
  val OverheadMargin: Double = 0.02
  /** Captured palm-site distance of a held hand pair up to which the hands already meet: no open-hold separation. */
  val OpenGapStart: Double = 0.18
  /** Captured palm-site distance of a held hand pair from which the open-hold separation applies fully. */
  val OpenGapFull: Double = 0.26

  /** Smooth 0..1 factor: 0 when the captured hands already meet (<= OpenGapStart), 1 when they are far apart
    * (>= OpenGapFull). Non-finite input yields 0.
    */
  def openGapFactor(gap: Double): Double =
    if !gap.isFinite || gap <= OpenGapStart then 0.0
    else if gap >= OpenGapFull then 1.0
    else
      val t = (gap - OpenGapStart) / (OpenGapFull - OpenGapStart)
      t * t * (3.0 - 2.0 * t)

  private def shoulderCenter(arms: Map[(Dancer, Hand), ArmChain], dancer: Dancer): Option[Vec3] =
    val pts = Seq(Hand.Left, Hand.Right).flatMap(h => arms.get((dancer, h)).map(_.shoulder))
    if pts.isEmpty then None else Some(pts.reduce(_ + _) * (1.0 / pts.size))

  /** Extra separation (>= 0) for open hand-to-hand holds where the partners are too close for the hands to meet
    * cleanly in front of the bodies.
    *
    * Only hand-to-hand pairs count, and only while no embrace / body-contact pair is active, so Closed, HalfOpen and
    * other embrace positions keep their reach-driven spacing. Overhead contacts (spot-turn Right-Right above the head)
    * are ignored. For every other active hand pair the separation grows when
    *  - the contact midpoint lies less than OpenForwardReach in front of a held shoulder toward the partner (the arm is
    *    folded beside or behind the body).
    * Each partner moves half of the separation, so a forward deficit d needs 2 d of separation. The push is limited so
    * neither held arm is stretched beyond OpenReachLimit of its reach toward the midpoint, capped at OpenSeparateMax, and scaled
    * by the pair weight so holds that fade in or out move the couple smoothly.
    */
  def openHoldSeparation(
      sites: Map[AttractorSite, Vec3],
      arms: Map[(Dancer, Hand), ArmChain],
      pairWeights: Map[MagnetPair, Double]
  ): Double =
    val bodyActive = MagnetPair.All.exists(p => p.isBodyContact && pairWeights.getOrElse(p, 0.0) > 1e-4)
    if bodyActive then 0.0
    else
      (shoulderCenter(arms, Dancer.Leader), shoulderCenter(arms, Dancer.Follower)) match
        case (Some(lc), Some(fc)) if finite(lc) && finite(fc) =>
          val axis         = separationAxis(lc, fc)
          var push         = 0.0
          for pair <- MagnetPair.All if pair.isHandToHand do
            val w = pairWeights.getOrElse(pair, 0.0)
            if w > 1e-4 && !w.isNaN then
              for
                posA <- sites.get(pair.a)
                posB <- sites.get(pair.b)
                keyA <- pair.a.armKey
                keyB <- pair.b.armKey
                armA <- arms.get(keyA)
                armB <- arms.get(keyB)
              do
                val (leaderArm, followerArm) = if keyA._1 == Dancer.Leader then (armA, armB) else (armB, armA)
                val mid = posA.lerp(posB, 0.5)
                val overhead = mid.y >= math.min(leaderArm.shoulder.y, followerArm.shoulder.y) + OverheadMargin
                if !overhead && finite(mid) && finite(leaderArm.shoulder) && finite(followerArm.shoulder) then
                  val fwdL = (mid - leaderArm.shoulder).dot(axis)
                  val fwdF = (followerArm.shoulder - mid).dot(axis)
                  val fwdPush =
                    2.0 * math.max(math.max(0.0, OpenForwardReach - fwdL), math.max(0.0, OpenForwardReach - fwdF))
                  var need = fwdPush
                  // Hands hang well below the shoulders in open holds, so the 3D shoulder-to-contact distance is already
                  // near ComfortExtension even when the couple is too close. Limit by the (almost) full reach instead.
                  def reachable(arm: ArmChain): Double =
                    val reach = arm.upperLength + arm.lowerLength
                    val cur   = (mid - arm.shoulder).length
                    math.max(0.0, (OpenReachLimit * reach - cur) * 2.0)
                  need = math.min(need, math.min(reachable(leaderArm), reachable(followerArm)))
                  // Only separate when the captured hands of this pair do not already meet. A comfortable open hold
                  // (e.g. Crossbody Lead BothHands, Outside Turn bar 1) keeps bent arms and hands close together even
                  // though the contact sits near the bodies; a too-close couple leaves the captured hands far apart.
                  val gap = (leaderArm.hand - followerArm.hand).length
                  need = math.min(OpenSeparateMax, need) * math.min(1.0, w) * openGapFactor(gap)
                  if need.isFinite then push = math.max(push, need)
          push
        case _ => 0.0

  def separationAxis(leader: Vec3, follower: Vec3): Vec3 =
    val d = Vec3(follower.x - leader.x, 0.0, follower.z - leader.z)
    if d.length < 1e-6 then Vec3(1, 0, 0) else d.normalized


  // ---- Wrist / palm follow-through --------------------------------------------------------------------------

  /** Gentle wrist rotation that turns an arm's palm site toward its magnetic target.
    * `axis` is a world axis, `angleRad` the swing applied around it.
    */
  final case class WristFollow(axis: Vec3, angleRad: Double):
    def angleDeg: Double = math.toDegrees(angleRad)
    def isZero: Boolean = math.abs(angleRad) < 1e-9

  object WristFollow:
    val None: WristFollow = WristFollow(Vec3(0, 1, 0), 0.0)

  /** Maximum wrist swing from the animated wrist pose at 100 % strength (35 deg). */
  val WristMaxAngle100: Double = math.toRadians(35.0)
  /** Maximum wrist swing from the animated wrist pose at 400 % strength (45 deg). */
  val WristMaxAngle400: Double = math.toRadians(45.0)
  /** Fraction of the geometrically needed wrist swing that is actually used. */
  val WristGain: Double = 0.85

  /** Anatomical wrist limit for a magnet strength: 0 at 0 %, linear up to WristMaxAngle100 at 100 %, then smoothstep up
    * to WristMaxAngle400 at 400 %.
    */
  def wristLimit(strength: Double): Double =
    // 0 at 0 %, linear up to WristMaxAngle100 at 100 %, then constant: boosting above 100 % never re-orients an
    // already seated palm or changes the elbow seating that depends on it.
    val s = sanitizeStrength(strength)
    WristMaxAngle100 * math.min(1.0, s)

  /** Wrist / palm follow-through: rotates the wrist so the palm site swings toward `target` and the palm can rest flush
    * on the target surface (shoulder, shoulder blade, or partner palm) instead of pointing stiffly away after the arm IK
    * or an elbow swivel.
    *
    * @param wrist    world position of the wrist joint (LeftHand / RightHand)
    * @param palm     world position of the palm surface site
    * @param target   world position the palm should meet
    * @param pull     effective pull in [0, 1] of the magnet pair on this palm
    * @param strength master magnet strength in [0, 4]
    */
  def wristPalmFollow(wrist: Vec3, palm: Vec3, target: Vec3, pull: Double, strength: Double): WristFollow =
    val limit = wristLimit(strength)
    val p     = if pull.isNaN then 0.0 else math.max(0.0, math.min(1.0, pull))
    if limit <= 1e-9 || p <= 1e-6 || !finite(wrist) || !finite(palm) || !finite(target) then WristFollow.None
    else
      val v = palm - wrist
      val t = target - wrist
      if v.length < 1e-4 || t.length < 1e-4 then WristFollow.None
      else
        val vn = v.normalized
        val tn = t.normalized
        val needed = math.acos(math.max(-1.0, math.min(1.0, vn.dot(tn))))
        val cross  = vn.cross(tn)
        if needed < 1e-6 || cross.length < 1e-9 then WristFollow.None
        else
          val angle = math.min(limit, needed * WristGain * p)
          if angle < 1e-9 then WristFollow.None else WristFollow(cross.normalized, angle)

  /** Palm position after applying a wrist follow-through rotation around the (fixed) wrist. */
  def palmAfterWristFollow(wrist: Vec3, palm: Vec3, follow: WristFollow): Vec3 =
    if follow.isZero then palm else wrist + rotateAround(palm - wrist, follow.axis, follow.angleRad)

  /** Wrist position that puts the palm site exactly on `target` while keeping the current palm offset (palm - wrist).
    * Used after an elbow swivel / wrist follow changed the palm offset, so the arm IK can re-anchor the palm.
    */
  def compensatedWristTarget(wrist: Vec3, palm: Vec3, target: Vec3): Vec3 =
    target - (palm - wrist)
