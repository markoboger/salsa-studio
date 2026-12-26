package salsa.engine

import salsa.dsl.{Dancer, Hand}

/** One arm: dancer and side. */
final case class ArmKey(dancer: Dancer, side: Hand):
  def id: String = dancer.toString.toLowerCase + "-" + side.toString.toLowerCase

object ArmKey:
  val All: Vector[ArmKey] = for d <- Vector(Dancer.Leader, Dancer.Follower); s <- Vector(Hand.Left, Hand.Right) yield ArmKey(d, s)
  def parse(id: String): Option[ArmKey] = All.find(_.id == id)

/** Manual elbow / hand corrections, per figure, per arm and per beat (timeline beat, e.g. 3.0 = the 4th count).
  * Between two edited beats of an arm the offsets are interpolated linearly; before the first and after the last
  * edited beat the nearest keyframe holds, so a single correction stays through the whole figure.
  */
final case class ArmEdits(figures: Map[String, Map[ArmKey, Vector[(Double, ArmTarget)]]] = Map.empty):
  def forFigure(figure: String): Map[ArmKey, Vector[(Double, ArmTarget)]] = figures.getOrElse(figure, Map.empty)

  def keysOf(figure: String): Vector[Double] =
    forFigure(figure).values.flatten.map(_._1).toVector.distinct.sorted

  def size: Int = figures.values.flatMap(_.values).map(_.size).sum

  def armAt(figure: String, arm: ArmKey): Vector[(Double, ArmTarget)] = forFigure(figure).getOrElse(arm, Vector.empty)

  /** The keyframe beat of this arm closest to `beat` within half a beat, if the arm has one there. */
  def keyframeNear(figure: String, arm: ArmKey, beat: Double): Option[Double] =
    armAt(figure, arm).map(_._1).filter(b => math.abs(b - beat) <= 0.5 + 1e-9).minByOption(b => math.abs(b - beat))

  /** Stores (or replaces) the correction of one arm at one beat. */
  def set(figure: String, arm: ArmKey, beat: Double, target: ArmTarget): ArmEdits =
    val kept = armAt(figure, arm).filterNot(k => math.abs(k._1 - beat) < ArmEdits.BeatTolerance)
    val next = (kept :+ (beat, target)).sortBy(_._1)
    copy(figures = figures.updated(figure, forFigure(figure).updated(arm, next)))

  /** The correction of one arm at a beat (interpolated). */
  def at(figure: String, arm: ArmKey, beat: Double): ArmTarget =
    ArmEdits.interpolate(armAt(figure, arm), beat)

  def at(figure: String, dancer: Dancer, side: Hand, beat: Double): ArmTarget = at(figure, ArmKey(dancer, side), beat)

  /** "Reset Count": every arm of the figure shows its animated pose at `beat` afterwards.
    *  - Keyframes within half a beat of `beat` are dropped.
    *  - A single keyframe holds through the whole figure, so on another count the arm is still corrected by a keyframe
    *    made elsewhere. If that single keyframe is the only one of the arm, it is dropped.
    *  - Otherwise, if the correction at `beat` is still not empty (held from the first / last keyframe, held into
    *    `beat` from a neighbour, or interpolated between two keyframes), an explicit "no correction" keyframe is stored
    *    at `beat`, so the other keyframes stay but this count is animated.
    */
  def resetBeat(figure: String, beat: Double): ArmEdits =
    val arms = forFigure(figure).map { (arm, keys) =>
      val near = keys.filter(k => math.abs(k._1 - beat) <= 0.5 + 1e-9)
      val kept = keys.filterNot(k => math.abs(k._1 - beat) <= 0.5 + 1e-9).sortBy(_._1)
      val next =
        if kept.isEmpty || ArmEdits.interpolate(kept, beat).isEmpty then kept
        else if near.isEmpty && kept.size == 1 then Vector.empty[(Double, ArmTarget)]
        else (kept :+ (beat, ArmTarget())).sortBy(_._1)
      arm -> next
    }.filter(_._2.nonEmpty)
    if arms.isEmpty then copy(figures = figures.removed(figure)) else copy(figures = figures.updated(figure, arms))

  /** True when any arm of the figure is corrected at `beat` (including corrections held from other counts). */
  def hasCorrectionAt(figure: String, beat: Double): Boolean =
    forFigure(figure).keys.exists(arm => !at(figure, arm, beat).isEmpty)

  /** Drops every arm correction of the figure ("Reset Figure"). */
  def resetFigure(figure: String): ArmEdits = copy(figures = figures.removed(figure))

  def hasBeat(figure: String, beat: Double): Boolean =
    forFigure(figure).values.exists(_.exists(k => math.abs(k._1 - beat) <= 0.5 + 1e-9))

object ArmEdits:
  val Empty: ArmEdits = ArmEdits()
  val BeatTolerance: Double = 1e-6

  def interpolate(keys: Vector[(Double, ArmTarget)], beat: Double): ArmTarget =
    if keys.isEmpty then ArmTarget()
    else
      val sorted = keys.sortBy(_._1)
      if beat <= sorted.head._1 then sorted.head._2
      else if beat >= sorted.last._1 then sorted.last._2
      else
        val i  = sorted.lastIndexWhere(_._1 <= beat)
        val (b0, t0) = sorted(i)
        val (b1, t1) = sorted(i + 1)
        if b1 - b0 < 1e-12 then t1 else t0.lerp(t1, (beat - b0) / (b1 - b0))

/** JSON codec of the arm edits (one document for all figures). */
object ArmEditCodec:
  val Version: Int = 1
  val StorageKey: String = "salsa-studio:arm-edits:v2"
  /** The first version stored world-space offsets; it is no longer read (offsets are dancer-local since v2). */
  val LegacyStorageKey: String = "salsa-studio:arm-edits:v1"

  private def vec(v: Vec3): Json = Json.Arr(Vector(Json.Num(round(v.x)), Json.Num(round(v.y)), Json.Num(round(v.z))))
  private def round(d: Double): Double = math.rint(d * 1e6) / 1e6
  private def readVec(j: Json): Option[Vec3] = j.arr.filter(_.size == 3).flatMap { xs =>
    for x <- xs(0).num; y <- xs(1).num; z <- xs(2).num yield Vec3(x, y, z)
  }

  def encode(edits: ArmEdits): String =
    val figs = edits.figures.toVector.sortBy(_._1).map { (fig, arms) =>
      val armJson = arms.toVector.sortBy(_._1.id).filter(_._2.nonEmpty).map { (h, keys) =>
        val ks = keys.sortBy(_._1).map { (b, t) =>
          val fs = Vector("beat" -> Json.Num(round(b))) ++ t.elbow.map(v => "elbow" -> vec(v)) ++ t.hand.map(v => "hand" -> vec(v))
          Json.Obj(fs)
        }
        h.id -> Json.Arr(ks)
      }
      fig -> Json.Obj(armJson)
    }
    Json.Obj(Vector("version" -> Json.Num(Version), "figures" -> Json.Obj(figs))).render

  def decode(text: String): Either[String, ArmEdits] =
    Json.parse(text).flatMap { j =>
      j.field("figures") match
        case Some(Json.Obj(figs)) =>
          val parsed = figs.map { (fig, armsJson) =>
            val arms = armsJson match
              case Json.Obj(as) =>
                as.flatMap { (id, ks) =>
                  ArmKey.parse(id).map { h =>
                    val keys = ks.arr.getOrElse(Vector.empty).flatMap { k =>
                      k.field("beat").flatMap(_.num).map { b =>
                        (b, ArmTarget(k.field("elbow").flatMap(readVec), k.field("hand").flatMap(readVec)))
                      }
                    }
                    h -> keys.sortBy(_._1)
                  }
                }.toMap
              case _ => Map.empty[ArmKey, Vector[(Double, ArmTarget)]]
            fig -> arms
          }.toMap
          Right(ArmEdits(parsed))
        case _ => Left("no figures")
    }

/** The Edit-mode on/off switch of the arm control spheres: same pattern as AlignGizmoToggle (OFF by default and on
  * every entry into / exit from Edit mode). Stored arm corrections stay applied either way.
  */
final case class ArmEditToggle(on: Boolean = ArmEditToggle.DefaultOn):
  def toggled: ArmEditToggle = copy(on = !on)
  def onEditModeChange: ArmEditToggle = ArmEditToggle.Off
  def spheresActive(editMode: Boolean): Boolean = on && editMode

object ArmEditToggle:
  val DefaultOn: Boolean = false
  val Off: ArmEditToggle = ArmEditToggle(false)
