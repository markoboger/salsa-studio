package salsa.engine

import salsa.dsl.{HandHold, Position}

/** The Position (and, for Open, the Handhold) that Learn Hold / Apply Hold assigned to one bar of a figure.
  * 'beat' is the timeline beat at which it was assigned, so "Reset Count" at that beat can undo it.
  * 'overridesHandHold' is true only for Open: then 'handHold' replaces the bar's handhold (None = no handhold).
  * For the other positions the bar keeps the handhold the board already shows.
  */
final case class BarHoldLabel(position: Position, overridesHandHold: Boolean, handHold: Option[HandHold], beat: Double)

/** Per-figure, per-bar Position / Handhold labels set from the Edit Arms panel, shown in the Leaderboard and
  * Followerboard bar headers ("<Position>, <Handhold>").
  */
final case class BarHoldLabels(byFigure: Map[String, Map[Int, BarHoldLabel]] = Map.empty):
  def get(figure: String, bar: Int): Option[BarHoldLabel] = byFigure.get(figure).flatMap(_.get(bar))

  def barsOf(figure: String): Map[Int, BarHoldLabel] = byFigure.getOrElse(figure, Map.empty)

  /** Assigns the chosen hold's Position (and Handhold when Open) to a bar. */
  def set(figure: String, bar: Int, key: HoldKey, beat: Double): BarHoldLabels =
    val label = BarHoldLabel(key.position, HoldKey.usesHandHold(key.position), key.handHold, beat)
    copy(byFigure = byFigure.updated(figure, barsOf(figure).updated(bar, label)))

  /** Learn Hold labels the bar only when the chosen hold differs from what the bar header shows now. */
  def learn(
      figure: String,
      bar: Int,
      key: HoldKey,
      beat: Double,
      shownPosition: Option[Position],
      shownHandHold: Option[HandHold]
  ): BarHoldLabels =
    if BarHoldLabels.differs(key, shownPosition, shownHandHold) then set(figure, bar, key, beat) else this

  /** Drops the labels of the figure that were assigned within half a beat of 'beat' ("Reset Count"). */
  def resetBeat(figure: String, beat: Double): BarHoldLabels =
    if !byFigure.contains(figure) then this
    else
      val kept = barsOf(figure).filterNot((_, l) => math.abs(l.beat - beat) <= 0.5 + 1e-9)
      if kept.isEmpty then copy(byFigure = byFigure.removed(figure)) else copy(byFigure = byFigure.updated(figure, kept))

  /** Drops every bar label of the figure ("Reset Figure"). */
  def resetFigure(figure: String): BarHoldLabels = copy(byFigure = byFigure.removed(figure))

  /** Applies the bar labels to a board table (Leaderboard and Followerboard alike). */
  def applyTo(t: LeaderboardTable): LeaderboardTable =
    byFigure.get(t.figureName) match
      case None => t
      case Some(labels) =>
        val pos = labels.foldLeft(t.barStartPositions) { case (m, (bar, l)) => m.updated(bar, Some(l.position)) }
        val hh = labels.foldLeft(t.barStartHandHolds) { case (m, (bar, l)) =>
          if l.overridesHandHold then m.updated(bar, l.handHold) else m
        }
        t.copy(barStartPositions = pos, barStartHandHolds = hh)

object BarHoldLabels:
  val Empty: BarHoldLabels = BarHoldLabels()

  /** True when the chosen hold would change the bar header: another Position, or (for Open) another Handhold. */
  def differs(key: HoldKey, shownPosition: Option[Position], shownHandHold: Option[HandHold]): Boolean =
    !shownPosition.contains(key.position) || (HoldKey.usesHandHold(key.position) && shownHandHold != key.handHold)

/** JSON codec of the bar hold labels (one document for all figures). */
object BarHoldLabelCodec:
  val StorageKey: String = "salsa-studio:bar-hold-labels:v1"

  private def r(d: Double) = math.rint(d * 1e6) / 1e6

  def encode(labels: BarHoldLabels): String =
    val figs = labels.byFigure.toVector.sortBy(_._1).map { (fig, bars) =>
      val bs = bars.toVector.sortBy(_._1).map { (bar, l) =>
        val fs = Vector("position" -> Json.Str(l.position.toString), "beat" -> Json.Num(r(l.beat))) ++
          (if l.overridesHandHold then Vector("handHold" -> l.handHold.fold[Json](Json.Null)(h => Json.Str(h.toString))) else Vector.empty)
        bar.toString -> Json.Obj(fs)
      }
      fig -> Json.Obj(bs)
    }
    Json.Obj(Vector("version" -> Json.Num(1), "figures" -> Json.Obj(figs))).render

  def decode(text: String): Either[String, BarHoldLabels] =
    Json.parse(text).flatMap { j =>
      j.field("figures") match
        case Some(Json.Obj(figs)) =>
          Right(figs.foldLeft(BarHoldLabels.Empty) { case (acc, (fig, barsJson)) =>
            barsJson match
              case Json.Obj(bs) =>
                bs.foldLeft(acc) { case (a, (barRaw, lj)) =>
                  (barRaw.toIntOption, lj.field("position").flatMap(_.str).flatMap(s => Position.values.find(_.toString == s))) match
                    case (Some(bar), Some(p)) if bar >= 1 =>
                      val hh = lj.field("handHold").flatMap(_.str).flatMap(HandHoldChoice.parse)
                      val key = HoldKey.of(p, hh)
                      a.set(fig, bar, key, lj.field("beat").flatMap(_.num).getOrElse(0.0))
                    case _ => a
                }
              case _ => acc
          })
        case _ => Left("no figures")
    }
