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
      SurfaceAnchor("RightShoulder", Vec3(-0.10, 0.10, 0.015), "Spine2", Vec3(-0.15, 0.18, 0.005))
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

object MagnetPair:
  val All: Vector[MagnetPair] = values.toVector

  def parse(id: String): Option[MagnetPair] = All.find(_.id == id)

  def handPair(leaderHand: Hand, followerHand: Hand): MagnetPair = (leaderHand, followerHand) match
    case (Hand.Left, Hand.Right)  => LeftRight
    case (Hand.Right, Hand.Left)  => RightLeft
    case (Hand.Right, Hand.Right) => RightRight
    case (Hand.Left, Hand.Left)   => LeftLeft

/** User-controlled settings for the magnetic hold attractors. */
final case class MagnetSettings(
    enabled: Boolean = false,
    autoFromHold: Boolean = true,
    showMarkers: Boolean = true,
    strength: Double = 1.0,
    pairOverrides: Map[MagnetPair, Boolean] = Map.empty,
    autoSpacing: Boolean = true
):
  def clampedStrength: Double = math.max(0.0, math.min(1.0, if strength.isNaN || strength.isInfinite then 1.0 else strength))

  def toggled: MagnetSettings = copy(enabled = !enabled)

  def withStrength(s: Double): MagnetSettings = copy(strength = math.max(0.0, math.min(1.0, s)))

  def togglePair(pair: MagnetPair, autoPairs: Set[MagnetPair]): MagnetSettings =
    val currentlyOn = pairOverrides.getOrElse(pair, autoFromHold && autoPairs.contains(pair))
    val nextOn      = !currentlyOn
    val autoVal     = autoFromHold && autoPairs.contains(pair)
    val nextMap     = if nextOn == autoVal then pairOverrides.removed(pair) else pairOverrides.updated(pair, nextOn)
    copy(pairOverrides = nextMap)

  def clearOverrides: MagnetSettings = copy(pairOverrides = Map.empty)

  /** Active magnet pairs for the given recognized hold state. Empty when magnets are disabled. */
  def effectivePairs(position: Option[Position], handHold: Option[HandHold]): Set[MagnetPair] =
    if !enabled then Set.empty
    else
      val base = if autoFromHold then HoldAttractors.pairsFor(position, handHold) else Set.empty[MagnetPair]
      pairOverrides.foldLeft(base) { case (acc, (pair, on)) => if on then acc + pair else acc - pair }

object MagnetSettings:
  val Default: MagnetSettings = MagnetSettings()

object MagnetSettingsCodec:
  val StorageKey: String = "salsa-studio:hold-magnets:v1"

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
      val enabled      = j.field("enabled").collect { case Json.Bool(b) => b }.getOrElse(false)
      val autoFromHold = j.field("autoFromHold").collect { case Json.Bool(b) => b }.getOrElse(true)
      val showMarkers  = j.field("showMarkers").collect { case Json.Bool(b) => b }.getOrElse(true)
      val strength     = j.field("strength").flatMap(_.num).getOrElse(1.0)
      val overrides = j.field("pairOverrides") match
        case Some(Json.Obj(fields)) =>
          fields.flatMap { (k, v) =>
            for p <- MagnetPair.parse(k); on <- (v match { case Json.Bool(b) => Some(b); case _ => None }) yield p -> on
          }.toMap
        case _ => Map.empty[MagnetPair, Boolean]
      val autoSpacing = j.field("autoSpacing").collect { case Json.Bool(b) => b }.getOrElse(true)
      MagnetSettings(enabled, autoFromHold, showMarkers, math.max(0.0, math.min(1.0, strength)), overrides, autoSpacing)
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

  /** Reads the active Position and HandHold at the table's active bar/count. */
  def detectHold(table: LeaderboardTable): (Option[Position], Option[HandHold]) =
    val bar = table.activeBar
    val pos = table.barStartPosition(bar)
    val rowHold =
      table.rows.find(table.isActive).flatMap(_.handHold)
        .orElse(
          table.rows
            .filter(r => r.bar == bar && r.count <= math.max(1, table.activeCount) && r.handHold.isDefined)
            .lastOption
            .flatMap(_.handHold)
        )
        .orElse(table.barStartHandHold(bar))
    (pos, rowHold)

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
    * @param strength    Master attraction strength in [0, 1].
    */
  def solve(
      sites: Map[AttractorSite, Vec3],
      arms: Map[(Dancer, Hand), ArmChain],
      pairWeights: Map[MagnetPair, Double],
      strength: Double = 1.0,
      softDistance: Double = DefaultSoftDistance,
      maxDistance: Double = DefaultMaxDistance,
      reachMargin: Double = DefaultReachMargin
  ): MagnetSolveResult =
    val master = math.max(0.0, math.min(1.0, if strength.isNaN || strength.isInfinite then 1.0 else strength))
    if master <= 1e-6 || pairWeights.isEmpty then MagnetSolveResult.Empty
    else
      // Accumulate weighted wrist delta proposals per arm so multiple pairs touching the same hand blend cleanly.
      val accum = scala.collection.mutable.Map.empty[(Dancer, Hand), (Vec3, Double)]
      val stats = Vector.newBuilder[MagnetPairStat]

      def propose(armKey: (Dancer, Hand), delta: Vec3, weight: Double): Unit =
        if weight > 1e-6 && finite(delta) then
          val (sum, wSum) = accum.getOrElse(armKey, (Vec3.Zero, 0.0))
          accum(armKey) = (sum + delta * weight, wSum + weight)

      for pair <- MagnetPair.All do
        val rawW = pairWeights.getOrElse(pair, 0.0)
        if rawW > 1e-6 && !pair.isElbowPair then
          (sites.get(pair.a), sites.get(pair.b)) match
            case (Some(posA), Some(posB)) if finite(posA) && finite(posB) =>
              val beforeDist = posA.distance(posB)
              val w          = math.max(0.0, math.min(1.0, rawW * master * distanceFalloff(beforeDist, softDistance, maxDistance)))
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
                    val (clampedWrist, clamp) = clampWristToReach(chain, desiredWrist, reachMargin)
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
                    val (reachWristA, clampA0) = clampWristToReach(chainA, rawMid - offA, reachMargin)
                    val (reachWristB, clampB0) = clampWristToReach(chainB, rawMid - offB, reachMargin)
                    val reachPalmA = reachWristA + offA
                    val reachPalmB = reachWristB + offB
                    val meetingPoint =
                      if !clampA0 && !clampB0 then rawMid
                      else reachPalmA.lerp(reachPalmB, 0.5)

                    val desiredPalmA          = posA.lerp(meetingPoint, w)
                    val desiredPalmB          = posB.lerp(meetingPoint, w)
                    val (finalWristA, clampA) = clampWristToReach(chainA, desiredPalmA - offA, reachMargin)
                    val (finalWristB, clampB) = clampWristToReach(chainB, desiredPalmB - offB, reachMargin)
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
        val (clamped, _)    = clampWristToReach(chain, chain.hand + avgDelta, reachMargin)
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
      elbowAbove: Boolean
  )

  /** Rotates the follower left elbow around the shoulder-hand axis so her inner upper-arm magnet meets the
    * leader outer upper-arm magnet, preferring poses where her elbow is above his magnet point.
    */
  def seatFollowerElbow(leader: ArmChain, follower: ArmChain, weight: Double): ElbowSeat =
    val w = math.max(0.0, math.min(1.0, if weight.isNaN then 0.0 else weight))
    val leaderSite = leaderElbowMagnet(leader)
    val beforeSite = followerElbowMagnet(follower)
    val beforeDist = beforeSite.distance(leaderSite)
    val unchanged = ElbowSeat(follower.elbow, leaderSite, beforeSite, beforeDist, beforeDist, follower.elbow.y >= leaderSite.y - 1e-6)
    if w <= 1e-6 then unchanged
    else
      val axisRaw = follower.hand - follower.shoulder
      if axisRaw.length < 1e-6 then unchanged
      else
        val axis = axisRaw.normalized
        val dist = axisRaw.length
        val upper = follower.upperLength
        val lower = follower.lowerLength
        val a = (upper * upper - lower * lower + dist * dist) / (2 * dist)
        val center = follower.shoulder + axis * a
        val radial = follower.elbow - center
        val radialPerp = radial - axis * radial.dot(axis)
        if radialPerp.length < 1e-8 then unchanged
        else
          var bestAngle = 0.0
          var bestCost = Double.PositiveInfinity
          val steps = 96
          for i <- 0 until steps do
            val angle = -math.Pi + (2.0 * math.Pi) * i / steps
            val elbow = center + rotateAround(radialPerp, axis, angle)
            val site = followerElbowMagnet(follower.copy(elbow = elbow))
            val d = site.distance(leaderSite)
            val below = math.max(0.0, (leaderSite.y + 0.015) - elbow.y)
            val cost = d + below * 1.6 + math.abs(angle) * 0.004
            if cost < bestCost then
              bestCost = cost
              bestAngle = angle
          val used = bestAngle * w
          val elbow = center + rotateAround(radialPerp, axis, used)
          val site = followerElbowMagnet(follower.copy(elbow = elbow))
          ElbowSeat(elbow, leaderSite, site, beforeDist, site.distance(leaderSite), elbow.y + 1e-6 >= leaderSite.y)

  def maxHandDisplacement(result: MagnetSolveResult): Double =
    result.armOffsets.values.map(_.length).maxOption.getOrElse(0.0)

  def spacingDelta(handDisplacement: Double, autoSpacing: Boolean): Double =
    if !autoSpacing || handDisplacement.isNaN || handDisplacement.isInfinite || handDisplacement <= SpacingThreshold then 0.0
    else
      val raw = handDisplacement - SpacingThreshold
      val t = math.min(1.0, raw / SpacingRamp)
      val eased = t * t * (3.0 - 2.0 * t)
      math.min(SpacingMax, raw * eased * SpacingGain)

  def separationAxis(leader: Vec3, follower: Vec3): Vec3 =
    val d = Vec3(follower.x - leader.x, 0.0, follower.z - leader.z)
    if d.length < 1e-6 then Vec3(1, 0, 0) else d.normalized
