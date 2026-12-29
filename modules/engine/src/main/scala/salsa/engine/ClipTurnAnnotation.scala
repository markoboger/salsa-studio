package salsa.engine

import salsa.dsl.Dancer

/** One motion-detected turn event assigned to a Phrase of a captured clip. */
final case class PhraseTurn(
    dancer: Dancer,
    direction: String,
    amount: String,
    phrase: Int,
    endPhrase: Int,
    spansPhrases: Boolean,
    startCount: Int,
    rawStartCount: Double,
    degrees: Double,
    startSec: Double,
    endSec: Double
):
  def dancerLabel: String = dancer match
    case Dancer.Leader   => "Leader"
    case Dancer.Follower => "Follower"

  def directionLabel: String =
    if direction == "left" then "Left" else "Right"

  def amountLabel: String = amount match
    case "half"     => "Half Turn"
    case "full"     => "Full Turn"
    case "1.5"      => "1.5 Turns"
    case "multiple" => "Multiple Turns"
    case other      => other

  /** Short human-readable Phrase annotation, e.g. "Follower: Full Turn Right (on 3)"
    * or "Leader: Full Turn Right (on 7, →P3)" when the turn extends substantially into the next Phrase.
    */
  def label: String =
    val span = if spansPhrases && endPhrase > phrase then s", \u2192P$endPhrase" else ""
    s"$dancerLabel: $amountLabel $directionLabel (on $startCount$span)"

/** Per-clip motion-detected turn annotations loaded from /mocap/clip_turns.json. */
final case class ClipTurnEntry(
    clipId: String,
    doubtful: Boolean,
    turns: Vector[PhraseTurn]
)

final case class ClipTurnCatalog(entries: Map[String, ClipTurnEntry] = Map.empty):
  def entry(clipId: String): Option[ClipTurnEntry] = entries.get(clipId)

  def turnsForClip(clipId: String): Vector[PhraseTurn] =
    entries.get(clipId).map(_.turns).getOrElse(Vector.empty)

  def byPhrase(clipId: String): Map[Int, Vector[PhraseTurn]] =
    turnsForClip(clipId).groupBy(_.phrase).view.mapValues(_.sortBy(t => (t.startSec, t.dancer.ordinal))).toMap

  def phraseLabel(clipId: String, phrase: Int): String =
    byPhrase(clipId).getOrElse(phrase, Vector.empty).map(_.label).mkString(", ")

  /** Attaches motion-detected turn annotations to every Phrase of a LeaderboardTable,
    * keeping existing Move, Position, and Handhold annotations intact.
    */
  def applyTo(table: LeaderboardTable): LeaderboardTable =
    val cid = ClipTurnCatalog.clipIdOfFigureName(table.figureName)
    val bt  = byPhrase(cid)
    if bt.isEmpty then table else table.copy(barTurns = bt)

object ClipTurnCatalog:
  val Url: String = "mocap/clip_turns.json"
  val Empty: ClipTurnCatalog = ClipTurnCatalog()

  /** Resolves a LeaderboardTable.figureName to a clip_turns.json clipId.
    * YouTube clip boards use "yt:... · Author · Label"; built-in takes use their menu value ("Spot Turn", "BasicStep", ...).
    */
  def clipIdOfFigureName(figureName: String): String =
    if figureName == null || figureName.isEmpty then ""
    else if figureName.startsWith("yt:") then
      val sep = figureName.indexOf(" \u00b7 ")
      if sep >= 0 then figureName.substring(0, sep) else figureName
    else
      ClipTags.clipIdOfMenuValue(figureName)

  private val ClipBlockPattern =
    """"((?:yt|take):[^"]+)"\s*:\s*\{\s*"doubtful"\s*:\s*(true|false)\s*,\s*"turns"\s*:\s*\[([^\]]*)\]""".r
  private val TurnObjPattern   = """\{([^}]+)\}""".r
  private val DancerPattern    = """"dancer"\s*:\s*"(Leader|Follower)"""".r
  private val DirectionPattern = """"direction"\s*:\s*"(left|right)"""".r
  private val AmountPattern    = """"amount"\s*:\s*"([^"]+)"""".r
  private val PhrasePattern    = """"phrase"\s*:\s*(\d+)""".r
  private val EndPhrasePattern = """"endPhrase"\s*:\s*(\d+)""".r
  private val SpansPattern     = """"spansPhrases"\s*:\s*(true|false)""".r
  private val StartCntPattern  = """"startCount"\s*:\s*(\d+)""".r
  private val RawStartPattern  = """"rawStartCount"\s*:\s*(-?[0-9]+(?:\.[0-9]+)?)""".r
  private val DegreesPattern   = """"degrees"\s*:\s*(-?[0-9]+(?:\.[0-9]+)?)""".r
  private val StartSecPattern  = """"startSec"\s*:\s*(-?[0-9]+(?:\.[0-9]+)?)""".r
  private val EndSecPattern    = """"endSec"\s*:\s*(-?[0-9]+(?:\.[0-9]+)?)""".r

  def decode(json: String): ClipTurnCatalog =
    if json == null || json.trim.isEmpty then Empty
    else
      val parsed = ClipBlockPattern.findAllMatchIn(json).map { cm =>
        val cid      = cm.group(1)
        val doubtful = cm.group(2) == "true"
        val arrBody  = cm.group(3)
        val turns = TurnObjPattern.findAllMatchIn(arrBody).flatMap { tm =>
          val b = tm.group(1)
          for
            dM   <- DancerPattern.findFirstMatchIn(b)
            dirM <- DirectionPattern.findFirstMatchIn(b)
            amtM <- AmountPattern.findFirstMatchIn(b)
            pM   <- PhrasePattern.findFirstMatchIn(b)
            scM  <- StartCntPattern.findFirstMatchIn(b)
          yield
            val dancer = if dM.group(1) == "Leader" then Dancer.Leader else Dancer.Follower
            val phrase = pM.group(1).toInt
            val endPh  = EndPhrasePattern.findFirstMatchIn(b).map(_.group(1).toInt).getOrElse(phrase)
            val spans  = SpansPattern.findFirstMatchIn(b).exists(_.group(1) == "true")
            val sc     = scM.group(1).toInt
            val rawSc  = RawStartPattern.findFirstMatchIn(b).flatMap(_.group(1).toDoubleOption).getOrElse(sc.toDouble)
            val deg    = DegreesPattern.findFirstMatchIn(b).flatMap(_.group(1).toDoubleOption).getOrElse(0.0)
            val sSec   = StartSecPattern.findFirstMatchIn(b).flatMap(_.group(1).toDoubleOption).getOrElse(0.0)
            val eSec   = EndSecPattern.findFirstMatchIn(b).flatMap(_.group(1).toDoubleOption).getOrElse(sSec)
            PhraseTurn(dancer, dirM.group(1), amtM.group(1), phrase, endPh, spans, sc, rawSc, deg, sSec, eSec)
        }.toVector
        cid -> ClipTurnEntry(cid, doubtful, turns)
      }.toMap
      ClipTurnCatalog(parsed)
