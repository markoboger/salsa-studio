package salsa.engine

import salsa.dsl.*

/** Both arms of one dancer; None where the hand is not holding anything (the renderer keeps its rest pose). */
final case class ArmPair(left: Option[ArmPose], right: Option[ArmPose]):
  def apply(hand: Hand): Option[ArmPose] = if hand == Hand.Left then left else right

object ArmPair:
  val Free: ArmPair = ArmPair(None, None)

/** What a chosen hand plane did to one leader hand (only hands that have a plane and an arm are listed).
  * requested is the plane's height, actual the height the solved hand got (m). reachClamped: the plane was out of
  * reach of the arm (or arms, in a hand-to-hand hold), so the hand got the highest or lowest height it can reach at
  * the unchanged horizontal target (hands that are too far apart to meet at all, as in Open, point their straight
  * arms at the plane height instead). detachedContact: a body contact whose hand now lies further than
  * HoldSolver.ContactTolerance from its contact point on the partner's body.
  */
final case class PlaneAdjustment(
    hand: Hand,
    plane: HandPlane,
    requested: Double,
    actual: Double,
    reachClamped: Boolean,
    detachedContact: Boolean
)

final case class HoldArms(leader: ArmPair, follower: ArmPair, adjustments: List[PlaneAdjustment] = Nil):
  def of(d: Dancer): ArmPair = if d == Dancer.Leader then leader else follower
  def adjustment(hand: Hand): Option[PlaneAdjustment] = adjustments.find(_.hand == hand)

/** Where two hands meet; reachable is false if the shoulders are further apart than both arms together. */
final case class Meeting(point: Vec3, reachable: Boolean)

/** Turns the holds of a segment into arm poses: every held hand gets a world-space target (the meeting point of
  * two hands, or the contact anchor on the partner's body) and the arm IK reaches for it.
  */
object HoldSolver:
  /** Closed: the leader's hands are lowered by this much, to the lower part of her shoulder blades. */
  val LeaderHandLowering: Double = ArmProportions.ArmThickness / 2
  import ArmProportions.*

  /** How far below shoulder height two hands meet, at most. */
  val HoldDrop: Double = 0.25
  /** Arms are asked to stay below this fraction of full extension when there is room. */
  val Comfort: Double = 0.95
  /** Over/under: at crossed arms the over hand is lifted, the under hand lowered by this much. */
  val LayerLift: Double = 0.04
  /** HalfOpen, joined-hand side: the joined hands (leader's left, follower's right) meet at the Chest level
    * (HandPlaneHeights), below the shoulders. A lazy val: HandPlaneHeights itself reads LeaderHandLowering above.
    */
  /** Same height as the follower's left hand on the leader's right shoulder: the shoulder contact anchor plus
    * FollowerHandAboveShoulder (1.56 m). NeckShoulder is the shoulder joint itself (1.50 m), so it is not used.
    */
  lazy val RelaxedHoldHeight: Double =
    Proportions.PelvisHeight + BodyAnchors.contactOffset(BodyPart.Shoulder(Hand.Right)).y + BodyAnchors.FollowerHandAboveShoulder
  /** HalfOpen, joined-hand side: the elbow hint is straight down (dancer-local -y). With the joined hands at
    * chest height the upper arms then hang down and out and the forearms rise to the hands; an outward or upward
    * hint lifts the elbows towards shoulder height and makes the forearms drop to the hands.
    */
  /** World direction of the elbow hint on the joined side: out to the side of the joined hands (world -z), and
    * down. Both dancers get the same world direction (converted to their own frame).
    */
  val JoinedElbowPoleWorld: Vec3 = Vec3(0.26, -1.0, -0.97)


  /** A hand that has a plane may be this far from its contact point on the partner's body before it counts as having
    * left the body (shoulder-blade contacts are about a hand's width tall).
    */
  val ContactTolerance: Double = 0.10
  /** Planes are clamped to this much inside the full reach, so that the IK reports Reached. */
  private val ReachMargin: Double = 1e-6
  /** A hand further than this from its plane's height counts as clamped by reach. */
  val ReachTolerance: Double = 1e-3

  /** The height closest to y that every given shoulder can reach at the horizontal position (x, z): not further
    * away than the full reach, and not closer than the arm can fold (|upper arm - elbow-to-hand|, 7 cm). Returns the
    * height and whether it had to be clamped.
    */
  def clampToReach(y: Double, x: Double, z: Double, shoulders: List[Vec3]): (Double, Boolean) =
    val r    = Reach - ReachMargin
    val minR = math.abs(UpperArm - ElbowToHand) + ReachMargin
    def dh2(s: Vec3) = (x - s.x) * (x - s.x) + (z - s.z) * (z - s.z)
    val spans = shoulders.map { s =>
      val v = math.sqrt(math.max(0.0, r * r - dh2(s)))
      (s.y - v, s.y + v)
    }
    val lo = spans.map(_._1).max
    val hi = spans.map(_._2).min
    val inside = if lo > hi then (lo + hi) / 2 else math.min(math.max(y, lo), hi)
    // too close to a shoulder to fold the arm: move to the nearer edge of the forbidden band
    val c = shoulders.foldLeft(inside) { (cy, s) =>
      val d2 = dh2(s)
      if d2 >= minR * minR then cy
      else
        val w = math.sqrt(minR * minR - d2)
        if math.abs(cy - s.y) >= w then cy
        else if cy >= s.y then math.min(s.y + w, hi) else math.max(s.y - w, lo)
    }
    (c, math.abs(c - y) > 1e-9)

  /** The point where two hands meet: on the line between the two shoulders, split by the arms' reaches
    * (the midpoint for equal arms), lowered towards hold height as far as both arms stay comfortably bent.
    */
  def meetingPoint(a: Vec3, b: Vec3, reachA: Double, reachB: Double, drop: Double = HoldDrop): Meeting =
    val total = reachA + reachB
    val base  = a.lerp(b, reachA / total)
    if a.distance(b) > total + 1e-9 then Meeting(base, false)
    else
      val steps = 8
      val point = (steps to 0 by -1).iterator
        .map(k => base - Vec3(0, drop * k / steps, 0))
        .find(p => p.distance(a) <= reachA * Comfort && p.distance(b) <= reachB * Comfort)
        .getOrElse(base)
      Meeting(point, true)

  private def poleFor(side: Hand, part: Option[BodyPart], highArms: Boolean): Vec3 =
    if highArms then Vec3(side.lateralSign, 0.0, 0.0) // closed: elbow out to the side at shoulder height
    else
      part match
        case Some(BodyPart.BehindHead) => Vec3(side.lateralSign, 0.6, -0.2) // elbow up and out
        case _                         => ArmSolver.defaultPole(side)


  /** rule is the position's follower rule: it decides which hand holds cross each other. highArms holds the
    * joined hands at shoulder height and uses the higher contact points (closed position).
    */
  def solve(
      holds: Holds,
      rule: FollowerRule,
      leader: DancerPose,
      follower: DancerPose,
      highArms: Boolean = false,
      relaxedJoinedHold: Boolean = false,
      cuddle: Boolean = false,
      sweetheart: Boolean = false,
      sieteFollower: Boolean = false,
      /** Hand geometry of a position with its own hand pairs (the mirrored Siete variants, see PairGeometry). */
      pairGeometry: Option[PairGeometry] = None
  ): HoldArms =
    def layerOf(d: Dancer): Option[salsa.dsl.Layer] = holds.stack.map(_.layerOf(d))
    def pose(d: Dancer): DancerPose = if d == Dancer.Leader then leader else follower
    def shoulderWorld(r: HandRef): Vec3 = BodyAnchors.shoulderWorld(pose(r.dancer), r.hand)
    def joinedSide(r: HandRef): Boolean =
      relaxedJoinedHold && ((r.dancer == Dancer.Leader && r.hand == Hand.Left) || (r.dancer == Dancer.Follower && r.hand == Hand.Right))
    def arm(r: HandRef, targetWorld: Vec3, part: Option[BodyPart], layer: Option[salsa.dsl.Layer]): (HandRef, ArmPose) =
      val p = pose(r.dancer)
      // joined side: elbow down and out to the side (see JoinedElbowPoleWorld)
      val pole = if cuddle then Vec3.toLocal(p.placement.copy(anchor = Vec2.Zero), CuddleGeometry.poleWorld(r))
        else if sweetheart then Vec3.toLocal(p.placement.copy(anchor = Vec2.Zero), SweetheartGeometry.poleWorld(r))
        else if sieteFollower then Vec3.toLocal(p.placement.copy(anchor = Vec2.Zero), SieteFollowerGeometry.poleWorld(r))
        else if pairGeometry.isDefined then Vec3.toLocal(p.placement.copy(anchor = Vec2.Zero), pairGeometry.get.poleWorld(r))
        else if joinedSide(r) then Vec3.toLocal(p.placement.copy(anchor = Vec2.Zero), JoinedElbowPoleWorld)
        else poleFor(r.hand, part, highArms)
      val solved = ArmSolver.solve(
        BodyAnchors.shoulderLocal(p, r.hand),
        Vec3.toLocal(p.placement, targetWorld),
        r.hand,
        pole
      ).copy(layer = layer)
      val swung = if highArms && !joinedSide(r) then ArmSolver.swingInward(solved, r.hand, ArmSolver.ClosedInwardSwingDeg) else solved
      r -> swung
    // leader hand, plane, and for contacts the height of the contact point
    val planed = scala.collection.mutable.ListBuffer.empty[(Hand, HandPlane, Option[Double])]
    val fromHolds = holds.handholds.toList.sortBy(_.ordinal).flatMap { hh =>
      hh.pairs.flatMap { (lh, fh) =>
        val lr = HandRef(Dancer.Leader, lh)
        val fr = HandRef(Dancer.Follower, fh)
        val m  = meetingPoint(shoulderWorld(lr), shoulderWorld(fr), Reach, Reach)
        val lift = holds.layer(lh, rule) match
          case Some(Layer.Over)  => LayerLift
          case Some(Layer.Under) => -LayerLift
          case None              => 0.0
        val high = if highArms then m.point.copy(y = (shoulderWorld(lr).y + shoulderWorld(fr).y) / 2) else m.point
        val mid  = if cuddle then CuddleGeometry.joinedHand(lh, leader, follower)
          else if sweetheart then SweetheartGeometry.sideHand(lh, follower)
          else if sieteFollower then SieteFollowerGeometry.meeting(lh, leader, follower)
          else if pairGeometry.isDefined then pairGeometry.get.meeting(lh, leader, follower)
          else if relaxedJoinedHold then high.copy(y = RelaxedHoldHeight) else high
        val auto = if cuddle || sweetheart then mid else mid + Vec3(0, lift, 0)
        // a plane of the leader's hand sets the height of the meeting point (replacing hold height and layer lift),
        // clamped to what both arms reach; the follower's hand goes to the same point
        // Cuddle's hip pair is not joined: each hand has its own target and a chosen plane does not apply to it
        // Sweetheart's pairs are fixed at her sides too: a chosen plane does not apply to either of them
        val separateHips = (cuddle && lh == Hand.Right) || sweetheart
        val p = (if separateHips then None else holds.plane(lh)) match
          case Some(pl) =>
            planed += ((lh, pl, None))
            // hands too far apart to meet (Open): no reachable height exists, the arms just point at the plane
            if m.reachable then auto.copy(y = clampToReach(pl.height, auto.x, auto.z, List(shoulderWorld(lr), shoulderWorld(fr)))._1)
            else auto.copy(y = pl.height)
          case None => auto
        val followerTarget =
          if sweetheart then p else if separateHips then CuddleGeometry.followerHipHand(leader, follower) else p
        List(arm(lr, p, None, layerOf(lr.dancer)), arm(fr, followerTarget, None, layerOf(fr.dancer)))
      }
    }
    val fromContacts = holds.contacts.toList.sortBy(_.toString).map { c =>
      val anchor = BodyAnchors.world(pose(c.target.dancer), c.target.part, highArms, TorsoShape.of(c.target.dancer))
      // closed embrace: the leader's hands end just below her shoulders, her hands rest just above his
      val dy = if !highArms then 0.0
        else if c.hand.dancer == Dancer.Leader then -LeaderHandLowering
        else BodyAnchors.FollowerHandAboveShoulder
      val auto = anchor + Vec3(0, dy, 0)
      // a plane of the leader's hand overrides the contact height (the horizontal target stays)
      val target = holds.plane(c.hand.hand).filter(_ => c.hand.dancer == Dancer.Leader) match
        case Some(pl) =>
          planed += ((c.hand.hand, pl, Some(anchor.y)))
          auto.copy(y = clampToReach(pl.height, auto.x, auto.z, List(shoulderWorld(c.hand)))._1)
        case None => auto
      arm(c.hand, target, Some(c.target.part), layerOf(c.hand.dancer))
    }
    val solved = (fromHolds ++ fromContacts).toMap
    def pair(d: Dancer) = ArmPair(solved.get(HandRef(d, Hand.Left)), solved.get(HandRef(d, Hand.Right)))
    val adjustments = planed.toList.flatMap { (hand, pl, contactY) =>
      solved.get(HandRef(Dancer.Leader, hand)).map { a =>
        val actual = Vec3.toWorld(leader.placement, a.hand).y
        PlaneAdjustment(hand, pl, pl.height, actual, math.abs(actual - pl.height) > ReachTolerance,
          contactY.exists(cy => math.abs(actual - cy) > ContactTolerance))
      }
    }
    HoldArms(pair(Dancer.Leader), pair(Dancer.Follower), adjustments)
