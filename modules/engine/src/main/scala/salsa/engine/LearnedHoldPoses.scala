package salsa.engine

import salsa.dsl.{Dancer, Hand, HandHold, Position}

/** One arm of a learned hold: elbow and hand relative to the shoulder, in the dancer's upper-body frame. */
final case class LearnedArm(elbow: Vec3, hand: Vec3)

/** Where one hand touches the partner: the partner anchor ("left-hand", "right-hand", "left-shoulder", ...) and the
  * hand's offset from that anchor in the partner's upper-body frame, plus the distance at learning time.
  */
final case class PartnerContact(anchor: String, offset: Vec3, distance: Double)

/** A hold Marko taught by editing the arms: the four arms in dancer-local coordinates and the partner contacts. */
final case class LearnedHold(
    leaderLeft: LearnedArm,
    leaderRight: LearnedArm,
    followerLeft: LearnedArm,
    followerRight: LearnedArm,
    contacts: Map[ArmKey, PartnerContact],
    figure: String,
    beat: Double
):
  def arm(d: Dancer, s: Hand): LearnedArm = (d, s) match
    case (Dancer.Leader, Hand.Left)    => leaderLeft
    case (Dancer.Leader, Hand.Right)   => leaderRight
    case (Dancer.Follower, Hand.Left)  => followerLeft
    case (Dancer.Follower, Hand.Right) => followerRight

/** Key of a learned hold: position and, for positions with hand holds, the hand hold. */
final case class HoldKey(position: Position, handHold: Option[HandHold]):
  def id: String = position.toString + (handHold.map("/" + _.toString).getOrElse(""))
  def label: String = position.toString + handHold.map(h => " + " + HandHoldChoice.label(h)).getOrElse("")

object HoldKey:
  /** Positions whose arms depend on the chosen hand hold (Open); the others are keyed by position only. */
  def usesHandHold(p: Position): Boolean = p == Position.Open
  def of(p: Position, h: Option[HandHold]): HoldKey = HoldKey(p, if usesHandHold(p) then h else None)
  def parse(id: String): Option[HoldKey] =
    val parts = id.split("/").toList
    for
      p <- Position.values.find(_.toString == parts.head)
      h <- parts.drop(1).headOption match
        case None    => Some(None)
        case Some(s) => HandHoldChoice.parse(s).map(Some(_)) orElse HandHold.values.find(_.toString == s).map(Some(_))
    yield HoldKey(p, h)

/** The current arm geometry of one dancer, world coordinates, as needed to learn / apply a hold. */
final case class DancerArmSnapshot(
    frame: DancerFrame,
    leftShoulder: Vec3,
    rightShoulder: Vec3,
    left: ArmChain,
    right: ArmChain,
    anchors: Map[String, Vec3]
):
  def shoulder(s: Hand): Vec3 = if s == Hand.Left then leftShoulder else rightShoulder
  def chain(s: Hand): ArmChain = if s == Hand.Left then left else right

object LearnedHoldPoses:
  val ContactThreshold: Double = 0.15

  /** Learns the hold from the currently shown (edited) arms of both dancers. */
  def capture(leader: DancerArmSnapshot, follower: DancerArmSnapshot, figure: String, beat: Double): LearnedHold =
    def learned(d: DancerArmSnapshot, s: Hand): LearnedArm =
      val c = d.chain(s)
      LearnedArm(d.frame.dirToLocal(c.elbow - d.shoulder(s)), d.frame.dirToLocal(c.hand - d.shoulder(s)))
    val contacts = (for
      (d, own, partner) <- Seq((Dancer.Leader, leader, follower), (Dancer.Follower, follower, leader))
      s <- Seq(Hand.Left, Hand.Right)
      c <- nearestContact(own.chain(s).hand, partner)
    yield ArmKey(d, s) -> c).toMap
    LearnedHold(learned(leader, Hand.Left), learned(leader, Hand.Right), learned(follower, Hand.Left), learned(follower, Hand.Right), contacts, figure, beat)

  /** The nearest partner anchor to a hand, if closer than ContactThreshold. Partner hands win ties within 2 cm. */
  def nearestContact(hand: Vec3, partner: DancerArmSnapshot): Option[PartnerContact] =
    val candidates = partner.anchors.toVector.map((n, p) => (n, p, hand.distance(p)))
    if candidates.isEmpty then None
    else
      val best = candidates.minBy(_._3)
      val handBest = candidates.filter(_._1.endsWith("-hand")).minByOption(_._3)
      val pick = handBest.filter(_._3 <= best._3 + 0.02).getOrElse(best)
      if pick._3 <= ContactThreshold then Some(PartnerContact(pick._1, partner.frame.dirToLocal(hand - pick._2), pick._3)) else None

  /** The arm corrections that reproduce the learned hold on the current (animated) arms of a dancer. A hand with a
    * learned partner contact is placed relative to the partner's current anchor, so the contact stays when the
    * partner moves or turns.
    */
  def applyTo(
      hold: LearnedHold,
      d: Dancer,
      own: DancerArmSnapshot,
      partner: DancerArmSnapshot,
      source: Hand => ArmChain
  ): Map[Hand, ArmTarget] =
    Seq(Hand.Left, Hand.Right).map { s =>
      val src = source(s)
      val la  = hold.arm(d, s)
      val elbowTarget = own.shoulder(s) + own.frame.dirToWorld(la.elbow)
      val localHand   = own.shoulder(s) + own.frame.dirToWorld(la.hand)
      val handTarget = hold.contacts.get(ArmKey(d, s)).flatMap(c => partner.anchors.get(c.anchor).map(a => a + partner.frame.dirToWorld(c.offset))).getOrElse(localHand)
      s -> ArmTarget(Some(own.frame.dirToLocal(elbowTarget - src.elbow)), Some(own.frame.dirToLocal(handTarget - src.hand)))
    }.toMap

final case class LearnedHoldLibrary(holds: Map[HoldKey, LearnedHold] = Map.empty):
  def learn(k: HoldKey, h: LearnedHold): LearnedHoldLibrary = copy(holds = holds.updated(k, h))
  def remove(k: HoldKey): LearnedHoldLibrary = copy(holds = holds.removed(k))
  def get(k: HoldKey): Option[LearnedHold] = holds.get(k)
  def keys: Vector[HoldKey] = holds.keys.toVector.sortBy(_.id)

object LearnedHoldLibrary:
  val Empty: LearnedHoldLibrary = LearnedHoldLibrary()

object LearnedHoldCodec:
  val StorageKey: String = "salsa-studio:learned-hold-poses:v1"
  private def r(d: Double) = math.rint(d * 1e6) / 1e6
  private def vec(v: Vec3): Json = Json.Arr(Vector(Json.Num(r(v.x)), Json.Num(r(v.y)), Json.Num(r(v.z))))
  private def rv(j: Option[Json]): Option[Vec3] = j.flatMap(_.arr).filter(_.size == 3).flatMap(xs => for x <- xs(0).num; y <- xs(1).num; z <- xs(2).num yield Vec3(x, y, z))
  private def arm(a: LearnedArm): Json = Json.Obj(Vector("elbow" -> vec(a.elbow), "hand" -> vec(a.hand)))
  private def rarm(j: Option[Json]): Option[LearnedArm] = for o <- j; e <- rv(o.field("elbow")); h <- rv(o.field("hand")) yield LearnedArm(e, h)

  def encode(lib: LearnedHoldLibrary): String =
    val hs = lib.keys.map { k =>
      val h = lib.holds(k)
      val cs = h.contacts.toVector.sortBy(_._1.id).map((a, c) => a.id -> Json.Obj(Vector("anchor" -> Json.Str(c.anchor), "offset" -> vec(c.offset), "distance" -> Json.Num(r(c.distance)))))
      k.id -> Json.Obj(Vector(
        "leaderLeft" -> arm(h.leaderLeft), "leaderRight" -> arm(h.leaderRight),
        "followerLeft" -> arm(h.followerLeft), "followerRight" -> arm(h.followerRight),
        "contacts" -> Json.Obj(cs), "figure" -> Json.Str(h.figure), "beat" -> Json.Num(r(h.beat))))
    }
    Json.Obj(Vector("version" -> Json.Num(1), "holds" -> Json.Obj(hs))).render

  def decode(text: String): Either[String, LearnedHoldLibrary] =
    Json.parse(text).flatMap {
      _.field("holds") match
        case Some(Json.Obj(hs)) =>
          Right(LearnedHoldLibrary(hs.flatMap { (id, j) =>
            for
              k <- HoldKey.parse(id)
              ll <- rarm(j.field("leaderLeft")); lr <- rarm(j.field("leaderRight"))
              fl <- rarm(j.field("followerLeft")); fr <- rarm(j.field("followerRight"))
            yield
              val cs = j.field("contacts") match
                case Some(Json.Obj(c)) => c.flatMap { (aid, cj) =>
                  for a <- ArmKey.parse(aid); an <- cj.field("anchor").flatMap(_.str); o <- rv(cj.field("offset"))
                  yield a -> PartnerContact(an, o, cj.field("distance").flatMap(_.num).getOrElse(0.0))
                }.toMap
                case _ => Map.empty[ArmKey, PartnerContact]
              k -> LearnedHold(ll, lr, fl, fr, cs, j.field("figure").flatMap(_.str).getOrElse(""), j.field("beat").flatMap(_.num).getOrElse(0.0))
          }.toMap))
        case _ => Left("no holds")
    }
