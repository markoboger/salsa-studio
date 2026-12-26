package salsa.engine

import salsa.dsl.*

/** One per-count prediction produced by the 8-count BarSequenceClassifier ML model. */
final case class StepPrediction(
    figure: String,
    role: Dancer,
    bar: Int,
    count: Int,
    category: String,
    foot: Option[Foot],
    direction: Option[LeaderboardDirection],
    confidence: Double,
    pivot: Option[Double] = None,
    handHold: Option[HandHold] = None,
    handLevel: Option[HandPlane] = None
)

/** Summary video-level cross-validation metrics exported by tools/ml/train.py. */
final case class StepClassifierMetrics(
    heuristicStepNeutralAcc: Double,
    sequenceStepNeutralAcc: Double,
    sequenceCategoryAcc: Double,
    sequenceFootAcc: Double,
    sequenceDirectionAcc: Double,
    activeLearningCorrections: Int,
    clipsCount: Int,
    sequencePivotAcc: Double = 0.0
):
  def accuracyPercent: Int = math.round(sequenceStepNeutralAcc * 100.0).toInt

/** Parsed ML predictions bundle loaded from mocap/step_classifier_predictions.json. */
final case class StepClassifierBundle(
    metrics: Option[StepClassifierMetrics] = None,
    predictions: Map[(String, Dancer, Int, Int), StepPrediction] = Map.empty
):
  def isEmpty: Boolean = predictions.isEmpty

  def forFigure(figureName: String, dancer: Dancer): Map[(Int, Int), StepPrediction] =
    val norm = figureName.trim.toLowerCase
    predictions.collect {
      case ((fig, role, bar, count), pred) if role == dancer && fig.trim.toLowerCase == norm =>
        (bar, count) -> pred
    }

object StepClassifierBundle:
  val Empty: StepClassifierBundle = StepClassifierBundle()

  private def parseFoot(raw: String): Option[Foot] = raw.trim.toLowerCase match
    case "left" | "l"  => Some(Foot.Left)
    case "right" | "r" => Some(Foot.Right)
    case _             => None

  private def parseRole(raw: String): Option[Dancer] = raw.trim.toLowerCase match
    case "leader"   => Some(Dancer.Leader)
    case "follower" => Some(Dancer.Follower)
    case _          => None

  /** Pure, zero-dependency parser for web/public/mocap/step_classifier_predictions.json (supports v1 & v2). */
  def parseJson(json: String): StepClassifierBundle =
    if json == null || json.trim.isEmpty then Empty
    else
      Json.parse(json) match
        case Left(_) => Empty
        case Right(root) =>
          val preds = Map.newBuilder[(String, Dancer, Int, Int), StepPrediction]
          for items <- root.field("predictions").flatMap(_.arr); item <- items do
            for
              fig  <- item.field("figure").flatMap(_.str)
              role <- item.field("role").flatMap(_.str).flatMap(parseRole)
              bar  <- item.field("bar").flatMap(_.num).map(_.toInt)
              cnt  <- item.field("count").flatMap(_.num).map(_.toInt)
              cat  <- item.field("category").flatMap(_.str)
              ft   <- item.field("foot").flatMap(_.str)
              dirS <- item.field("direction").flatMap(_.str)
            yield
              val foot = parseFoot(ft)
              val dir  = LeaderboardDirection.parse(dirS)
              val conf = item.field("confidence").flatMap(_.num).getOrElse(0.0)
              val piv  = item.field("pivot").flatMap(_.num)
              val hh   = item.field("handHold").orElse(item.field("hand_hold")).flatMap(_.str).flatMap(HandHoldChoice.parse)
              val hl   = item.field("handLevel").orElse(item.field("hand_level")).flatMap(_.str).flatMap(LeaderboardHandLevel.parse)
              preds += (fig, role, bar, cnt) -> StepPrediction(fig, role, bar, cnt, cat, foot, dir, conf, piv, hh, hl)

          val metrics = for
            mObj   <- root.field("metrics")
            hBlock <- mObj.field("heuristic_baseline")
            sBlock <- mObj.field("sequence_model")
            hSn    <- hBlock.field("step_vs_neutral_accuracy").flatMap(_.num)
            sSn    <- sBlock.field("step_vs_neutral_accuracy").flatMap(_.num)
            sCat   <- sBlock.field("category_accuracy").flatMap(_.num)
            sFoot  <- sBlock.field("foot_accuracy").flatMap(_.num)
            sDir   <- sBlock.field("direction_accuracy").flatMap(_.num)
          yield StepClassifierMetrics(
            heuristicStepNeutralAcc = hSn,
            sequenceStepNeutralAcc = sSn,
            sequenceCategoryAcc = sCat,
            sequenceFootAcc = sFoot,
            sequenceDirectionAcc = sDir,
            activeLearningCorrections = root.field("activeLearningCorrections").flatMap(_.num).map(_.toInt).getOrElse(0),
            clipsCount = root.field("clipsCount").flatMap(_.num).map(_.toInt).getOrElse(0),
            sequencePivotAcc = sBlock.field("pivot_accuracy").flatMap(_.num).getOrElse(0.0)
          )

          StepClassifierBundle(metrics = metrics, predictions = preds.result())

/** One ground-truth correction captured from Marko's Leaderboard, Followerboard, and/or 3D floor footprint & pivot edits. */
final case class ActiveLearningCorrection(
    figure: String,
    role: Dancer,
    bar: Int,
    count: Int,
    category: Option[String],
    foot: Option[Option[Foot]],
    direction: Option[Option[LeaderboardDirection]],
    turn: Option[Option[Double]],
    pivot: Option[Option[Double]],
    exception: Option[Boolean],
    note: Option[String],
    footprintEdit: Option[FootprintEdit] = None,
    source: String = "board"
)

/** Collects manual edits from Leaderboard, Followerboard, and 3D floor footprints/pivots into structured JSON
  * for active-learning retraining (POST /api/ml/retrain).
  */
object ActiveLearning:
  def collectFromEdits(
      role: Dancer,
      edits: LeaderboardEdits,
      currentTable: Option[LeaderboardTable] = None
  ): Vector[ActiveLearningCorrection] =
    val rowLookup: Map[(String, Int, Int), LeaderboardRow] = currentTable match
      case Some(t) if t.dancer == role =>
        t.rows.map(r => (t.figureName, r.bar, r.count) -> r).toMap
      case _ => Map.empty

    val out = Vector.newBuilder[ActiveLearningCorrection]
    for (fig, rowsMap) <- edits.byFigure.toVector.sortBy(_._1) do
      for (key, edit) <- rowsMap.toVector.sortBy(kv => (kv._1.bar, kv._1.count)) if !edit.isEmpty do
        val cur = rowLookup.get((fig, key.bar, key.count))
        out += ActiveLearningCorrection(
          figure = fig,
          role = role,
          bar = key.bar,
          count = key.count,
          category = edit.category.orElse(cur.map(_.category)),
          foot = edit.foot.orElse(cur.map(_.foot)),
          direction = edit.direction.orElse(cur.map(_.direction)),
          turn = edit.turn.orElse(cur.map(_.turn)),
          pivot = edit.pivot.orElse(cur.map(_.pivot)),
          exception = edit.exception.orElse(cur.map(_.exception)),
          note = edit.note.orElse(cur.map(_.note)),
          footprintEdit = None,
          source = "board"
        )
    out.result()

  def collectAll(
      leaderEdits: LeaderboardEdits,
      followerEdits: LeaderboardEdits,
      leaderTable: Option[LeaderboardTable] = None,
      followerTable: Option[LeaderboardTable] = None
  ): Vector[ActiveLearningCorrection] =
    collectFromEdits(Dancer.Leader, leaderEdits, leaderTable) ++
      collectFromEdits(Dancer.Follower, followerEdits, followerTable)

  /** Collects 3D floor footprint & pivot edits into structured ActiveLearningCorrection entries. */
  def collectFromFootprintEdits(edits: FootprintEdits): Vector[ActiveLearningCorrection] =
    edits.byKey.toVector
      .filterNot(_._2.isNeutral)
      .sortBy((k, _) => (k.figure, k.dancer.ordinal, k.cycleBeat))
      .map { (k, e) =>
        val bar     = math.max(0, k.cycleBeat) / 8 + 1
        val count   = Math.floorMod(k.cycleBeat, 8) + 1
        val cat = e.contact.map {
          case FootContact.Whole => "Step"
          case FootContact.Ball  => "Tap"
          case FootContact.Toe   => "Tipp"
        }
        val yawDeg  = math.rint(math.toDegrees(e.yaw) * 10.0) / 10.0
        val turnOpt = if math.abs(yawDeg) >= 1.0 then Some(Some(yawDeg)) else None
        val pivOpt  = e.pivotDeg.map(d => Some(d))
        val dirOpt  = e.derivedDirection.map(d => Some(d))
        ActiveLearningCorrection(
          figure = k.figure,
          role = k.dancer,
          bar = bar,
          count = count,
          category = cat,
          foot = None,
          direction = dirOpt,
          turn = turnOpt,
          pivot = pivOpt,
          exception = None,
          note = None,
          footprintEdit = Some(e),
          source = "footprint"
        )
      }

  /** Unifies board edits (Leaderboard + Followerboard) and 3D floor footprint/pivot edits by (figure, role, bar, count). */
  def collectUnified(
      leaderEdits: LeaderboardEdits,
      followerEdits: LeaderboardEdits,
      footprintEdits: FootprintEdits,
      leaderTable: Option[LeaderboardTable] = None,
      followerTable: Option[LeaderboardTable] = None
  ): Vector[ActiveLearningCorrection] =
    val boardCorrs = collectAll(leaderEdits, followerEdits, leaderTable, followerTable)
    val fpCorrs    = collectFromFootprintEdits(footprintEdits)
    val byKey      = scala.collection.mutable.LinkedHashMap.empty[(String, Dancer, Int, Int), ActiveLearningCorrection]
    for c <- boardCorrs do byKey((c.figure, c.role, c.bar, c.count)) = c
    for fc <- fpCorrs do
      val k = (fc.figure, fc.role, fc.bar, fc.count)
      byKey.get(k) match
        case None => byKey(k) = fc
        case Some(bc) =>
          byKey(k) = bc.copy(
            category = bc.category.orElse(fc.category),
            direction = bc.direction.orElse(fc.direction),
            turn = bc.turn.orElse(fc.turn),
            pivot = bc.pivot.orElse(fc.pivot),
            footprintEdit = fc.footprintEdit,
            source = "unified"
          )
    byKey.values.toVector.sortBy(c => (c.figure, c.role.ordinal, c.bar, c.count))

  private def jsonStr(s: String): String = Json.quote(s)

  private def footJson(f: Option[Foot]): String = f match
    case Some(Foot.Left)  => "\"Left\""
    case Some(Foot.Right) => "\"Right\""
    case None             => "\"None\""

  private def dirJson(d: Option[LeaderboardDirection]): String = d match
    case Some(dir) => jsonStr(dir.label)
    case None      => "\"None\""

  private def optDoubleJson(v: Option[Double]): String = v match
    case Some(d) => f"$d%.2f"
    case None    => "null"

  private def footprintEditJson(e: FootprintEdit): String =
    val yawDeg = math.rint(math.toDegrees(e.yaw) * 10.0) / 10.0
    val fs = Vector.newBuilder[String]
    fs += f"\"dx\":${e.offset.x}%.4f"
    fs += f"\"dz\":${e.offset.z}%.4f"
    fs += f"\"yawDeg\":$yawDeg%.2f"
    e.contact.foreach(c => fs += "\"contact\":" + jsonStr(c.toString))
    e.pivotDeg.foreach(p => fs += f"\"pivotDeg\":$p%.2f")
    "{" + fs.result().mkString(",") + "}"

  /** Serializes collected corrections to JSON compatible with tools/ml/active_learning.py and POST /api/ml/retrain. */
  def toJson(corrections: Vector[ActiveLearningCorrection]): String =
    val items = corrections.map { c =>
      val fields = Vector.newBuilder[String]
      fields += "\"figure\":" + jsonStr(c.figure)
      fields += "\"role\":" + jsonStr(if c.role == Dancer.Leader then "Leader" else "Follower")
      fields += "\"bar\":" + c.bar
      fields += "\"count\":" + c.count
      fields += "\"source\":" + jsonStr(c.source)
      c.category.foreach(v => fields += "\"category\":" + jsonStr(v))
      c.foot.foreach(v => fields += "\"foot\":" + footJson(v))
      c.direction.foreach(v => fields += "\"direction\":" + dirJson(v))
      c.turn.foreach(v => fields += "\"turn\":" + optDoubleJson(v))
      c.pivot.foreach(v => fields += "\"pivot\":" + optDoubleJson(v))
      c.exception.foreach(v => fields += "\"exception\":" + v)
      c.note.foreach(v => fields += "\"note\":" + jsonStr(v))
      c.footprintEdit.foreach(fe => fields += "\"footprintEdit\":" + footprintEditJson(fe))
      "{" + fields.result().mkString(",") + "}"
    }
    "{\"version\":2,\"corrections\":[" + items.mkString(",") + "]}"
