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
    confidence: Double
)

/** Summary video-level cross-validation metrics exported by tools/ml/train.py. */
final case class StepClassifierMetrics(
    heuristicStepNeutralAcc: Double,
    sequenceStepNeutralAcc: Double,
    sequenceCategoryAcc: Double,
    sequenceFootAcc: Double,
    sequenceDirectionAcc: Double,
    activeLearningCorrections: Int,
    clipsCount: Int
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

  private val PredObjRe =
    """\{\s*"figure"\s*:\s*"([^"]+)"\s*,\s*"role"\s*:\s*"([^"]+)"\s*,\s*"bar"\s*:\s*(\d+)\s*,\s*"count"\s*:\s*(\d+)\s*,\s*"category"\s*:\s*"([^"]+)"\s*,\s*"foot"\s*:\s*"([^"]+)"\s*,\s*"direction"\s*:\s*"([^"]+)"\s*,\s*"confidence"\s*:\s*([0-9.eE+-]+)\s*\}""".r

  private def extractNumber(block: String, key: String): Option[Double] =
    val re = (""""""" + key + """"\s*:\s*([0-9.eE+-]+)""").r
    re.findFirstMatchIn(block).flatMap(m => m.group(1).toDoubleOption)

  private def extractBlock(json: String, key: String): Option[String] =
    val idx = json.indexOf("\"" + key + "\"")
    if idx < 0 then None
    else
      val open = json.indexOf('{', idx)
      if open < 0 then None
      else
        val close = json.indexOf('}', open)
        if close < 0 then None else Some(json.substring(open, close + 1))

  private def parseFoot(raw: String): Option[Foot] = raw.trim.toLowerCase match
    case "left" | "l"  => Some(Foot.Left)
    case "right" | "r" => Some(Foot.Right)
    case _             => None

  private def parseRole(raw: String): Option[Dancer] = raw.trim.toLowerCase match
    case "leader"   => Some(Dancer.Leader)
    case "follower" => Some(Dancer.Follower)
    case _          => None

  /** Pure, zero-dependency parser for web/public/mocap/step_classifier_predictions.json. */
  def parseJson(json: String): StepClassifierBundle =
    if json == null || json.trim.isEmpty then Empty
    else
      val preds = Map.newBuilder[(String, Dancer, Int, Int), StepPrediction]
      for m <- PredObjRe.findAllMatchIn(json) do
        parseRole(m.group(2)).foreach { role =>
          val fig  = m.group(1)
          val bar  = m.group(3).toInt
          val cnt  = m.group(4).toInt
          val cat  = m.group(5)
          val foot = parseFoot(m.group(6))
          val dir  = LeaderboardDirection.parse(m.group(7))
          val conf = m.group(8).toDoubleOption.getOrElse(0.0)
          preds += (fig, role, bar, cnt) -> StepPrediction(fig, role, bar, cnt, cat, foot, dir, conf)
        }

      val metrics = for
        hBlock <- extractBlock(json, "heuristic_baseline")
        sBlock <- extractBlock(json, "sequence_model")
        hSn    <- extractNumber(hBlock, "step_vs_neutral_accuracy")
        sSn    <- extractNumber(sBlock, "step_vs_neutral_accuracy")
        sCat   <- extractNumber(sBlock, "category_accuracy")
        sFoot  <- extractNumber(sBlock, "foot_accuracy")
        sDir   <- extractNumber(sBlock, "direction_accuracy")
      yield StepClassifierMetrics(
        heuristicStepNeutralAcc = hSn,
        sequenceStepNeutralAcc = sSn,
        sequenceCategoryAcc = sCat,
        sequenceFootAcc = sFoot,
        sequenceDirectionAcc = sDir,
        activeLearningCorrections = extractNumber(json, "activeLearningCorrections").map(_.toInt).getOrElse(0),
        clipsCount = extractNumber(json, "clipsCount").map(_.toInt).getOrElse(0)
      )

      StepClassifierBundle(metrics = metrics, predictions = preds.result())

/** One ground-truth correction captured from Marko's Leaderboard or Followerboard edits. */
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
    note: Option[String]
)

/** Collects manual board edits from Leaderboard and Followerboard into structured JSON for active-learning retraining. */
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
          note = edit.note.orElse(cur.map(_.note))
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

  private def jsonStr(s: String): String =
    val sb = new StringBuilder("\"")
    for ch <- s do
      ch match
        case '"'  => sb.append("\\\"")
        case '\\' => sb.append("\\\\")
        case '\n' => sb.append("\\n")
        case '\r' => sb.append("\\r")
        case '\t' => sb.append("\\t")
        case c    => sb.append(c)
    sb.append('"').toString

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

  /** Serializes collected corrections to JSON compatible with tools/ml/active_learning.py and POST /api/ml/retrain. */
  def toJson(corrections: Vector[ActiveLearningCorrection]): String =
    val items = corrections.map { c =>
      val fields = Vector.newBuilder[String]
      fields += "\"figure\":" + jsonStr(c.figure)
      fields += "\"role\":" + jsonStr(if c.role == Dancer.Leader then "Leader" else "Follower")
      fields += "\"bar\":" + c.bar
      fields += "\"count\":" + c.count
      c.category.foreach(v => fields += "\"category\":" + jsonStr(v))
      c.foot.foreach(v => fields += "\"foot\":" + footJson(v))
      c.direction.foreach(v => fields += "\"direction\":" + dirJson(v))
      c.turn.foreach(v => fields += "\"turn\":" + optDoubleJson(v))
      c.pivot.foreach(v => fields += "\"pivot\":" + optDoubleJson(v))
      c.exception.foreach(v => fields += "\"exception\":" + v)
      c.note.foreach(v => fields += "\"note\":" + jsonStr(v))
      "{" + fields.result().mkString(",") + "}"
    }
    "{\"version\":1,\"corrections\":[" + items.mkString(",") + "]}"
