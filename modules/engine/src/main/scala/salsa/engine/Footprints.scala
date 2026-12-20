package salsa.engine

import salsa.dsl.*

/** Whether the step of a footprint has been danced already or is still to come. */
enum FootprintStatus:
  case Completed, Planned

  /** German UI label. */
  def label: String = this match
    case Completed => "getanzt"
    case Planned   => "geplant"

/** Identifies one footprint of a figure across bars: the figure (timeline name), the timing, the figure variant ("" for
  * none, e.g. "LadyRightTurn" for the Damenrechtsdrehung), the dancer and the beat of the landing within one cycle of the
  * timeline (0 = count 1). The key of an edit (FootprintEdits). The position (Closed, Open, ...) is not part of the key: an
  * edit is a dancer-local delta and applies in every position the figure is danced in.
  */
final case class FootprintKey(figure: String, timing: Timing, dancer: Dancer, cycleBeat: Int, variant: String = "")

/** One footprint on the floor: a flat 2D mark where a foot lands (world floor coordinates, y = 0).
  *
  * counts / beats: the count(s) 1..8 and unwrapped beat(s) on which the foot lands there (several when one foot lands on
  * the same spot more than once, e.g. the rock on 2 and the step home on 7; then they are drawn as one mark "2·7").
  * center: the middle of the footprint (heel end to toe tip). yaw: the direction the foot points (world, Three.js
  * rotation.y: 0 = +z, pi/2 = +x), the dancer's facing plus a pivot of the foot. dancerYaw: the dancer's facing on that
  * beat (edits are stored dancer-local and turned with it). strength: how strongly it is drawn (0..1, Footprints).
  * stance: the foot standing here bears the weight now (drawn filled and dark). next: the next upcoming step of the
  * dancer (drawn as a glowing neon outline, a target). previous: the most recent print of the other foot (the
  * second-to-last step), a bit stronger than the older ones but still light (PreviousStrength), so both feet show.
  */
final case class Footprint(
    dancer: Dancer,
    foot: Foot,
    counts: Vector[Int],
    beats: Vector[Int],
    center: Vec2,
    yaw: Double,
    contact: FootContact,
    status: FootprintStatus,
    keys: Vector[FootprintKey],
    edited: Boolean = false,
    dancerYaw: Double = 0.0,
    strength: Double = 1.0,
    stance: Boolean = false,
    next: Boolean = false,
    previous: Boolean = false
):
  /** The step numbers written inside the footprint, e.g. "1" or "2·7". */
  def numbers: String = counts.mkString("·")

  /** The timing annotation drawn at the foot: the count(s) and the foot, e.g. "1 L" or "2·7 R". */
  def label: String = counts.mkString("\u00b7") + " " + Footprints.footLetter(foot)

  /** Is a floor point on this footprint (its outline box, plus margin metres)? */
  def contains(p: Vec2, margin: Double = 0.02): Boolean =
    val local = (p - center).rotated(-yaw)
    val size  = FootprintShape.of(dancer)
    math.abs(local.x) <= size.width / 2 + margin && math.abs(local.z) <= size.length / 2 + margin

  /** World floor coordinates of the center of the ball of this footprint (the pivot point). */
  def ballCenter: Vec2 = center + ShoeOutline.ballCenterLocal(dancer, foot).rotated(yaw)

  /** Rotates this footprint by deltaYaw (radians, Three.js rotation.y) around the center of the ball of the foot,
    * keeping ballCenter invariant in world coordinates.
    */
  def pivotedAroundBall(deltaYaw: Double): Footprint =
    if math.abs(deltaYaw) < 1e-9 then this
    else
      val ballLocal = ShoeOutline.ballCenterLocal(dancer, foot)
      val ballWorld = center + ballLocal.rotated(yaw)
      val newYaw    = yaw + deltaYaw
      val newCenter = ballWorld - ballLocal.rotated(newYaw)
      copy(center = newCenter, yaw = newYaw)

/** The outline sizes of a footprint (metres): the leader's foot is longer and wider with a large heel; the follower's is
  * daintier, with a small heel (the heel tip of her dance shoe).
  */
final case class FootprintShape(length: Double, width: Double, heelRadius: Double)

object FootprintShape:
  // Sized to the shoes of the SMPL-X Neutral models (web/public/mocap/salsa_basic_gvhmr_smplx_clothed.glb, measured in
  // Blender on the bind pose): the shoe meshes are leader 0.275 m long x 0.119 m wide, follower 0.253 x 0.109 m, but the
  // sole that touches the floor is narrower (leader ~0.106 m at the ball, ~0.064 m at the heel; follower ~0.102 m at the
  // ball). The earlier 0.135 / 0.131 m were the ankle/foot bounding boxes and too wide.
  val Leader: FootprintShape   = FootprintShape(length = 0.268, width = 0.108, heelRadius = 0.030)
  val Follower: FootprintShape = FootprintShape(length = 0.252, width = 0.100, heelRadius = 0.016)
  def of(d: Dancer): FootprintShape = if d == Dancer.Leader then Leader else Follower

/** The footprints of the figure on screen (pure model; the view is salsa.web.FootprintView).
  *
  * A rolling window, per dancer: the steps of the next 8 counts after the beat on screen are Planned, the last
  * DancedShown steps up to and including it are Completed. A count without a step (a pause) has no footprint; a rock
  * (weight change, the foot does not move) has one where that foot stands. Before the first dance beat (the lead-in from
  * the static pose, beat < 0) nothing is danced yet.
  *
  * Highlights (per dancer): the footprint under the foot bearing the weight now (stance, the weight foot of the landed
  * beat; on a Pause count still the foot of the last step) is filled and dark (StanceStrength); the next upcoming step is
  * a glowing neon outline (next). The other planned steps fade subtly (plannedStrength: 0.34, 0.28, 0.23, ... at least
  * 0.12); danced steps are fainter still (dancedStrength: 0.16, 0.12, 0.09, at least 0.08). Where a danced step and a
  * planned one lie on the same spot (every closed figure dances its spots again), they are one mark: the planned one,
  * with the stronger of the two strengths.
  *
  * Positions come from the solved scene pose on each landing beat (TimelinePlayer.poseAt): the footprints sit exactly where
  * the mannequins' feet land, including the travel of a Koordination, position shifts and pivots.
  */
object Footprints:
  /** Counts looked ahead: one 8-count. */
  val Window: Int = 8

  /** How many danced steps per dancer stay visible. */
  val DancedShown: Int = 3

  /** The middle of the footprint ahead of the ankle (heel end to toe tip, see FootModel). */
  val CentreAhead: Double = (FootModel.HeelZ + FootModel.ToeZ) / 2

  def footLetter(f: Foot): String = if f == Foot.Left then "L" else "R"

  /** German UI label of a contact: Step (whole foot), Tap (ball), Tipp (toe). */
  def contactLabel(c: FootContact): String = c match
    case FootContact.Whole => "Step"
    case FootContact.Ball  => "Tap"
    case FootContact.Toe   => "Tipp"

  /** The next contact when cycling with a double click in the edit mode: Step, Tap, Tipp, Step, ... */
  def nextContact(c: FootContact): FootContact = c match
    case FootContact.Whole => FootContact.Ball
    case FootContact.Ball  => FootContact.Toe
    case FootContact.Toe   => FootContact.Whole

  /** Strength of the planned step of rank r (0 = the immediately upcoming one), fading continuously. */
  def plannedStrength(rank: Int): Double = math.max(0.12, 0.34 * math.pow(0.82, rank))

  /** Strength of the footprint under the foot that bears the weight now: filled and dark. */
  val StanceStrength: Double = 0.9

  /** The beat (unwrapped) of the step whose footprint carries the weight at beat: the latest step, at or before the
    * landed beat, of the dancer's weight foot (on a Pause count the weight stays on the last step's foot). None before
    * the first dance beat or when that foot has not stepped in the last 8 counts.
    */
  def stanceBeat(timeline: Timeline, beat: Double, dancer: Dancer): Option[Int] =
    val k = landedBeat(beat)
    if k < 0 then None
    else
      val wf = timeline.frame(k).dancer(dancer).weight
      (k until (k - Window) by -1).find(j => timeline.frame(j).dancer(dancer).step.exists(_.foot == wf))

  /** Strength of the most recent print of the other foot (the second-to-last step): light shaded like the others, but
    * stronger than every older or planned print and clearly weaker than the stance print.
    */
  val PreviousStrength: Double = 0.5

  /** The beat (unwrapped) of the most recent step of the dancer's other foot (not bearing the weight), at or before the
    * landed beat; None before the first dance beat or when it has not stepped in the last 8 counts.
    */
  def previousBeat(timeline: Timeline, beat: Double, dancer: Dancer): Option[Int] =
    val k = landedBeat(beat)
    if k < 0 then None
    else
      val other = timeline.frame(k).dancer(dancer).weight.other
      (k until (k - Window) by -1).find(j => timeline.frame(j).dancer(dancer).step.exists(_.foot == other))

  /** The beat (unwrapped) of the dancer's next upcoming step after the landed beat (Pause counts skipped). */
  def nextStepBeat(timeline: Timeline, beat: Double, dancer: Dancer): Option[Int] =
    plannedBeats(beat).find(j => timeline.frame(j).dancer(dancer).step.isDefined)

  /** Strength of the danced step of age a (0 = the step just danced): faint, fading. */
  def dancedStrength(age: Int): Double = math.max(0.08, 0.16 * math.pow(0.75, age))

  /** The beat on screen as a whole landed beat (-1 before the first dance beat). */
  def landedBeat(beat: Double): Int = if beat < 0 then -1 else math.floor(beat + 1e-9).toInt

  /** The beats looked ahead: the next 8 counts after the landed beat. */
  def plannedBeats(beat: Double): Vector[Int] =
    val k = landedBeat(beat)
    Vector.range(k + 1, k + 1 + Window)

  /** The beats looked back (newest first): the landed beat and the 8 counts before it, none before beat 0. */
  def dancedBeats(beat: Double): Vector[Int] =
    val k = landedBeat(beat)
    Vector.range(math.max(0, k - Window + 1), k + 1).reverse

  /** The footprints at beat. pose gives the scene on an (integer) landing beat of the player; the player dances its
    * footprint edits (TimelinePlayer.withFootprintEdits), so the solved feet are already on the edited spots and the
    * footprints show exactly where the mannequins step. The edits only add their contact (Step, Tap, Tipp) and the edited
    * mark; the keys carry the player's footprint variant.
    */
  def at(player: TimelinePlayer, beat: Double, pose: Int => ScenePose): Vector[Footprint] =
    val timeline = player.timeline
    val edits    = player.footprintEdits
    val variant  = player.footprintVariant
    val poses    = scala.collection.mutable.Map.empty[Int, ScenePose]
    def print(k: Int, dancer: Dancer, status: FootprintStatus): Option[Footprint] =
      val frame = timeline.frame(k).dancer(dancer)
      frame.step.map { step =>
        val p      = poses.getOrElseUpdate(k, pose(k))
        val dp     = if dancer == Dancer.Leader then p.leader else p.follower
        val ankle  = if step.foot == Foot.Left then dp.leftLeg.ankle else dp.rightLeg.ankle
        val pivot  = if step.foot == Foot.Left then dp.leftFootYaw else dp.rightFootYaw
        val yaw    = dp.placement.yaw + pivot
        val center = dp.placement.toWorld(Vec2(ankle.x, ankle.z)) + Vec2(0, CentreAhead).rotated(yaw)
        val key    = FootprintKey(timeline.figureName, timeline.timing, dancer, Math.floorMod(k, timeline.beats), variant)
        edits.mark(Footprint(dancer, step.foot, Vector(timeline.frame(k).count), Vector(k), center, yaw, frame.contact, status,
          Vector(key), dancerYaw = dp.placement.yaw))
      }
    Dancer.values.toVector.flatMap { dancer =>
      val planned = merge(plannedBeats(beat).flatMap(print(_, dancer, FootprintStatus.Planned)))
        .zipWithIndex.map((fp, rank) => fp.copy(strength = plannedStrength(rank)))
      val danced = merge(dancedBeats(beat).iterator.flatMap(print(_, dancer, FootprintStatus.Completed)).take(DancedShown).toVector)
        .zipWithIndex.map((fp, age) => fp.copy(strength = dancedStrength(age)))
      val all = danced.foldLeft(planned) { (acc, d) =>
        acc.indexWhere(sameSpot(_, d)) match
          case -1 => acc :+ d
          case i =>
            val p = acc(i)
            acc.updated(i, p.copy(strength = math.max(p.strength, d.strength), keys = (p.keys ++ d.keys).distinct, edited = p.edited || d.edited))
      }
      // the stance mark: the footprint the weight foot stands on (added when it is older than the danced window)
      // (the mark on the spot of that step: a closed figure's planned step on the same spot is the same mark)
      val withStance = stanceBeat(timeline, beat, dancer).flatMap(j => print(j, dancer, FootprintStatus.Completed)).fold(all) { s =>
        val idx = all.indexWhere(fp => fp.keys.contains(s.keys.head) && sameSpot(fp, s))
        if idx >= 0 then all.updated(idx, all(idx).copy(stance = true, strength = StanceStrength))
        else all :+ s.copy(stance = true, strength = StanceStrength)
      }
      // the second-to-last step (the other foot's latest print): a bit stronger, still light
      val withPrevious = previousBeat(timeline, beat, dancer).flatMap(j => print(j, dancer, FootprintStatus.Completed)).fold(withStance) { s =>
        val idx = withStance.indexWhere(fp => fp.keys.contains(s.keys.head) && sameSpot(fp, s))
        if idx >= 0 then
          val fp = withStance(idx)
          if fp.stance then withStance else withStance.updated(idx, fp.copy(previous = true, strength = math.max(fp.strength, PreviousStrength)))
        else withStance :+ s.copy(previous = true, strength = PreviousStrength)
      }
      // the next upcoming step: a neon outline
      nextStepBeat(timeline, beat, dancer).fold(withPrevious) { j =>
        val idx = withPrevious.indexWhere(fp => fp.status == FootprintStatus.Planned && fp.beats.contains(j))
        if idx >= 0 then withPrevious.updated(idx, withPrevious(idx).copy(next = true)) else withPrevious
      }
    }

  private def sameSpot(a: Footprint, b: Footprint): Boolean =
    a.dancer == b.dancer && a.foot == b.foot && a.contact == b.contact &&
      (a.center - b.center).length < 0.01 && math.abs(angleDelta(a.yaw, b.yaw)) < 0.02

  /** Footprints of one foot that coincide (same spot, direction, contact and status) become one mark with all counts. */
  def merge(prints: Vector[Footprint]): Vector[Footprint] =
    prints.foldLeft(Vector.empty[Footprint]) { (acc, fp) =>
      acc.indexWhere(o => o.status == fp.status && sameSpot(o, fp)) match
        case -1 => acc :+ fp
        case i =>
          val o = acc(i)
          acc.updated(i, o.copy(counts = o.counts ++ fp.counts, beats = o.beats ++ fp.beats, keys = (o.keys ++ fp.keys).distinct, edited = o.edited || fp.edited))
    }

  /** The footprint under a floor point (the nearest centre among those whose outline contains it). */
  def pick(prints: Vector[Footprint], p: Vec2): Option[Footprint] =
    prints.filter(_.contains(p)).minByOption(fp => (fp.center - p).length)

  /** The yaw (Three.js rotation.y) of the direction from one floor point to another. */
  def yawTowards(from: Vec2, to: Vec2): Double = math.atan2(to.x - from.x, to.z - from.z)

  /** The signed difference b - a of two angles, in (-pi, pi]. */
  def angleDelta(a: Double, b: Double): Double =
    val d = (b - a) % (2 * math.Pi)
    if d > math.Pi then d - 2 * math.Pi else if d <= -math.Pi then d + 2 * math.Pi else d

  /** The turn (radians) for one wheel event over a footprint in the edit mode. deltaY, or deltaX when deltaY is 0 (macOS
    * turns a Shift+wheel into a horizontal scroll), in pixels (deltaMode 0), lines (1, ~33 px) or pages (2, ~800 px). One
    * mouse wheel notch (100 px) turns 7.5 degrees; small trackpad deltas turn smoothly; one event never more than 30 degrees.
    */
  def wheelTurn(deltaX: Double, deltaY: Double, deltaMode: Int): Double =
    val d     = if math.abs(deltaY) >= 1e-9 then deltaY else deltaX
    val scale = deltaMode match
      case 1 => 33.0
      case 2 => 800.0
      case _ => 1.0
    val turn = d * scale / 100.0 * math.Pi / 24
    math.max(-math.Pi / 6, math.min(math.Pi / 6, turn))

  /** The rotation handle of a footprint in the edit mode (like PowerPoint / Google Slides): a small ball on a short stem
    * beyond the toe, HandleGap ahead of the toe tip along the foot.
    */
  val HandleGap: Double = 0.07

  /** Radius (metres) around the handle's centre that picks it (the ball is drawn smaller). */
  val HandlePickRadius: Double = 0.035

  /** Where the rotation handle of a footprint is (floor point). */
  def handlePosition(fp: Footprint): Vec2 =
    fp.center + Vec2(0, FootprintShape.of(fp.dancer).length / 2 + HandleGap).rotated(fp.yaw)

  /** Is a floor point on the footprint's rotation handle? */
  def onHandle(fp: Footprint, p: Vec2): Boolean = (handlePosition(fp) - p).length <= HandlePickRadius

  /** The footprint whose rotation handle is under a floor point, among those showing one (the hovered or selected marks);
    * picked before the footprints themselves.
    */
  def pickHandle(withHandles: Seq[Footprint], p: Vec2): Option[Footprint] =
    withHandles.filter(onHandle(_, p)).minByOption(fp => (handlePosition(fp) - p).length)

  /** The turn (radians, Three.js rotation.y) of a handle drag from one floor point to another: the change of the direction
    * from the footprint centre to the pointer, so the toe follows the pointer around the centre.
    */
  def handleTurn(center: Vec2, from: Vec2, to: Vec2): Double =
    if (from - center).length < 1e-6 || (to - center).length < 1e-6 then 0.0
    else angleDelta(yawTowards(center, from), yawTowards(center, to))

  /** The yaw that points the toe at a floor point (a handle drag sets the direction absolutely: toe towards pointer). */
  def yawPointing(center: Vec2, at: Vec2): Double = yawTowards(center, at)

  /** Does a drag move turn the footprint (Shift held now, or the right button pressed) instead of moving it? */
  def dragRotates(shiftKey: Boolean, buttons: Int): Boolean = shiftKey || (buttons & 2) != 0

/** A manual change of one footprint in the edit mode: moved by offset, turned by yaw (radians), and optionally shown with
  * another contact (Step, Tap, Tipp). The offset is DANCER-LOCAL (metres, x = the dancer's left, z = forward), so it
  * survives the dancer's facing and placement (another position, a travelling figure).
  */
final case class FootprintEdit(
    offset: Vec2 = Vec2.Zero,
    yaw: Double = 0.0,
    contact: Option[FootContact] = None,
    pivotDeg: Option[Double] = None
):
  def isNeutral: Boolean =
    offset.length < 1e-12 && math.abs(yaw) < 1e-12 && contact.isEmpty && pivotDeg.isEmpty

  /** Step direction implied by the dancer-local footprint offset when moved at least StepDistance (6 cm). */
  def derivedDirection: Option[LeaderboardDirection] =
    if offset.length < MotionFootprints.StepDistance then None
    else if math.abs(offset.z) >= math.abs(offset.x) then
      Some(if offset.z > 0.0 then LeaderboardDirection.Forward else LeaderboardDirection.Backward)
    else
      Some(if offset.x > 0.0 then LeaderboardDirection.Left else LeaderboardDirection.Right)

/** The edit-mode overrides by FootprintKey (in memory; FootprintEditStore saves and loads them). They are deltas relative
  * to the position the figure computes, so an edit follows the couple when the figure travels and is the same on every bar.
  */
final case class FootprintEdits(byKey: Map[FootprintKey, FootprintEdit] = Map.empty):
  def size: Int        = byKey.size
  def isEmpty: Boolean = byKey.isEmpty

  /** A footprint with the display part of its edit: the contact and the edited mark (the edit of its first edited key; all
    * keys of a merged mark are edited together). Its position and turn come from the player dancing the edits.
    */
  def mark(fp: Footprint): Footprint =
    fp.keys.iterator.flatMap(byKey.get).nextOption().fold(fp) { e =>
      fp.copy(contact = e.contact.getOrElse(fp.contact), edited = true)
    }

  /** A footprint as an edit places it, computed from the unedited one: the centre moved by the offset (dancer-local), the
    * foot turned by the yaw about its centre. TimelinePlayer.withFootprintEdits makes the mannequin's foot land exactly here.
    */
  def placed(fp: Footprint): Footprint =
    fp.keys.iterator.flatMap(byKey.get).nextOption().fold(fp) { e =>
      fp.copy(center = fp.center + e.offset.rotated(fp.dancerYaw), yaw = fp.yaw + e.yaw, contact = e.contact.getOrElse(fp.contact), edited = true)
    }

  private def update(keys: Seq[FootprintKey])(f: FootprintEdit => FootprintEdit): FootprintEdits =
    FootprintEdits(keys.foldLeft(byKey) { (m, k) =>
      val e = f(m.getOrElse(k, FootprintEdit()))
      if e.isNeutral then m - k else m.updated(k, e)
    })

  /** Moves the footprint(s) by a WORLD floor delta; it is stored dancer-local (turned back by the dancer's facing). */
  def moveBy(keys: Seq[FootprintKey], worldDelta: Vec2, dancerYaw: Double = 0.0): FootprintEdits =
    val local = worldDelta.rotated(-dancerYaw)
    update(keys)(e => e.copy(offset = e.offset + local))

  /** Turns the footprint(s) by an angle (radians, Three.js rotation.y). */
  def rotateBy(keys: Seq[FootprintKey], angle: Double): FootprintEdits = update(keys)(e => e.copy(yaw = e.yaw + angle))

  /** Shows the footprint(s) with a contact (Step, Tap, Tipp) instead of the figure's own. */
  def withContact(keys: Seq[FootprintKey], contact: FootContact): FootprintEdits =
    update(keys)(e => e.copy(contact = Some(contact)))

  /** Sets (or with None clears) the supporting-foot floor pivot in degrees (+ CCW, - CW) for these footprint key(s). */
  def withPivot(keys: Seq[FootprintKey], pivotDeg: Option[Double]): FootprintEdits =
    update(keys)(e => e.copy(pivotDeg = pivotDeg.map(d => math.rint(d * 10.0) / 10.0)))

  /** The edited pivot angle in degrees for these footprint key(s), if any. */
  def pivotOf(keys: Seq[FootprintKey]): Option[Double] =
    keys.iterator.flatMap(byKey.get).flatMap(_.pivotDeg).nextOption()

  /** The figures that have edits. */
  def figures: Set[String] = byKey.keySet.map(_.figure)

  /** Only the edits of one figure (every timing and variant). */
  def forFigure(figure: String): FootprintEdits = FootprintEdits(byKey.filter((k, _) => k.figure == figure))

  /** The edits of one figure replaced by those given (only their keys of that figure are taken). */
  def replaceFigure(figure: String, edits: FootprintEdits): FootprintEdits =
    FootprintEdits(byKey.filterNot((k, _) => k.figure == figure) ++ edits.byKey.filter((k, _) => k.figure == figure))

  /** All edits of other figures stay; those of this figure (every timing and variant) are dropped. */
  def resetFigure(figure: String): FootprintEdits = replaceFigure(figure, FootprintEdits.Empty)

  def countFor(figure: String): Int = byKey.keys.count(_.figure == figure)

  def ++(other: FootprintEdits): FootprintEdits = FootprintEdits(byKey ++ other.byKey)

object FootprintEdits:
  val Empty: FootprintEdits = FootprintEdits()


/** A stationary circular-arc arrow drawn on the floor around a weighted supporting footprint's ball-of-foot pivot
  * center to visualize its Pivot rotation (pivotDeg > 0 = counter-clockwise / left, < 0 = clockwise / right).
  * The arc itself stays fixed in world position and orientation across the count while progress advances from 0 to 1
  * to drive the in-arc progress indicator and the footprint's ball-of-foot rotation.
  */
final case class PivotArc(
    dancer: Dancer,
    foot: Foot,
    center: Vec2,
    startYaw: Double,
    pivotDeg: Double,
    radius: Double,
    progress: Double = 0.0
):
  /** Clamped pivot progress in [0, 1] across the active count. */
  def clampedProgress: Double = math.max(0.0, math.min(1.0, progress))
  /** Swept angle in radians, clamped to +/- 330 deg so an arrow arc never collapses into an ambiguous full circle. */
  def sweepRad: Double = math.toRadians(math.max(-330.0, math.min(330.0, pivotDeg)))
  def endYaw: Double   = startYaw + sweepRad
  /** Current yaw along the pivot arc at the current progress in [0, 1]. */
  def currentYaw: Double = startYaw + sweepRad * clampedProgress
  def label: String    =
    val r   = math.rint(pivotDeg)
    val num = if math.abs(pivotDeg - r) < 1e-6 then r.toLong.toString else f"$pivotDeg%.1f"
    (if pivotDeg > 0 then "+" else "") + num + "\u00b0"

object PivotArc:
  /** Minimum absolute pivot angle (degrees) that draws a floor arc arrow. */
  val MinDegrees: Double = 1.0
  /** Radial clearance (m) beyond the ball-to-heel distance so the rotating shoe stays cleanly inside the arc. */
  val Clearance: Double = 0.035

  /** Radius around the ball-of-foot pivot center (ball is at v = +0.17, heel at v = -0.50 -> 0.67 * length + clearance). */
  def radiusFor(dancer: Dancer): Double = FootprintShape.of(dancer).length * 0.67 + Clearance

  /** Maximum distance (m) between an arc centre and the ball of the footprint it rotates. */
  val MatchDistance: Double = 0.15

  /** The footprint danced most recently at or before beat (none from the future). */
  def latestPast(prints: Vector[Footprint], beat: Int): Option[Footprint] =
    prints.filter(_.beats.exists(_ <= beat)).maxByOption(_.beats.filter(_ <= beat).max)

  private def otherFoot(f: Foot): Foot = if f == Foot.Left then Foot.Right else Foot.Left

  /** Builds the active stationary floor PivotArcs for Leader and/or Follower from their current board rows and
    * un-rotated base footprints.
    *
    * Rules:
    * - Only rows with an actual Pivot (|pivotDeg| >= MinDegrees) produce an arc; non-pivot / aerial Steps (even with
    *   non-zero Turn) never produce an arc.
    * - The arc is anchored strictly on the weighted supporting foot (opposite the stepping foot on Step counts, or the
    *   stance foot on Pause counts) — never on an aerial stepping foot.
    * - The arc center is the supporting foot's ball-of-foot center, and its anchor depends only on stationary
    *   integer-beat footprints / soles so the arc stays fixed while progress advances from 0 to 1.
    */
  def activeArcs(
      tables: Seq[LeaderboardTable],
      prints: Vector[Footprint],
      startSole: (Dancer, Foot, Int) => Option[SoleMark] = (_, _, _) => None,
      progress: Double = 0.0
  ): Vector[PivotArc] =
    val clamped = math.max(0.0, math.min(1.0, progress))
    tables.toVector.flatMap { table =>
      table.rows.find(table.isActive).flatMap { row =>
        row.pivot.filter(d => math.abs(d) >= MinDegrees).flatMap { deg =>
          val dPrints = prints.filter(_.dancer == table.dancer)
          val supportFoot: Option[Foot] = row.foot match
            case Some(stepping) => Some(otherFoot(stepping))
            case None           =>
              // Pause counts (4 / 8): the stance foot, else the foot of the latest footprint danced so far (Foot 3 / 7)
              dPrints.find(_.stance).map(_.foot)
                .orElse(latestPast(dPrints, row.beat).map(_.foot))
          supportFoot.flatMap { sf =>
            val supportPrint: Option[Footprint] =
              dPrints.find(p => p.foot == sf && p.stance)
                .orElse(latestPast(dPrints.filter(_.foot == sf), row.beat)) // never a future footprint
            val anchor: Option[(Vec2, Double)] = supportPrint match
              case Some(fp) =>
                val ballWorld = fp.ballCenter
                val startYaw =
                  if row.beat > 0 && fp.beats.forall(_ < row.beat - 1) then
                    startSole(table.dancer, sf, row.beat - 1).map(_.yaw).getOrElse(fp.yaw)
                  else fp.yaw
                Some((ballWorld, startYaw))
              case None =>
                val soleBeat = math.max(0, row.beat - 1)
                startSole(table.dancer, sf, soleBeat)
                  .orElse(startSole(table.dancer, sf, row.beat))
                  .map { s =>
                    val ballWorld = s.center + ShoeOutline.ballCenterLocal(table.dancer, sf).rotated(s.yaw)
                    (ballWorld, s.yaw)
                  }
            anchor.map { (ballWorld, startYaw) =>
              PivotArc(table.dancer, sf, ballWorld, startYaw, deg, radiusFor(table.dancer), clamped)
            }
          }
        }
      }
    }

  /** Rotates each active pivoting supporting footprint around the center of its ball of the foot according to the
    * matching PivotArc's current progress (0 -> 1). Non-pivoting and aerial stepping footprints are returned unchanged.
    */
  def applyToFootprints(prints: Vector[Footprint], arcs: Vector[PivotArc]): Vector[Footprint] =
    if arcs.isEmpty then prints
    else
      val arcByFoot = arcs.map(a => (a.dancer, a.foot) -> a).toMap
      val targetIndex: Map[(Dancer, Foot), Int] = arcs.flatMap { arc =>
        val candidates = prints.zipWithIndex.filter { (fp, _) => fp.dancer == arc.dancer && fp.foot == arc.foot }
        // only the footprint under the arc (its ball within MatchDistance): never a future footprint elsewhere
        val near = candidates.filter((fp, _) => (fp.ballCenter - arc.center).length < MatchDistance)
        val chosen =
          near.find(_._1.stance)
            .orElse(near.minByOption { (fp, _) => (fp.ballCenter - arc.center).length })
        chosen.map { (_, idx) => (arc.dancer, arc.foot) -> idx }
      }.toMap
      prints.zipWithIndex.map { (fp, idx) =>
        targetIndex.get((fp.dancer, fp.foot)) match
          case Some(i) if i == idx =>
            val arc       = arcByFoot((fp.dancer, fp.foot))
            val baseDelta = Footprints.angleDelta(fp.yaw, arc.startYaw)
            val deltaYaw  = baseDelta + arc.sweepRad * arc.clampedProgress
            fp.pivotedAroundBall(deltaYaw)
          case _ => fp
      }
