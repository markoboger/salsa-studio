package salsa.engine

import salsa.dsl.*

/** A tiny JSON value model with a writer and a parser (enough for the stored footprint edits; no library needed). */
enum Json:
  case Null
  case Bool(value: Boolean)
  case Num(value: Double)
  case Str(value: String)
  case Arr(items: Vector[Json])
  case Obj(fields: Vector[(String, Json)])

  def field(name: String): Option[Json] = this match
    case Obj(fs) => fs.collectFirst { case (k, v) if k == name => v }
    case _       => None
  def str: Option[String] = this match
    case Str(s) => Some(s)
    case _      => None
  def num: Option[Double] = this match
    case Num(d) => Some(d)
    case _      => None
  def arr: Option[Vector[Json]] = this match
    case Arr(xs) => Some(xs)
    case _       => None

  def render: String = this match
    case Null     => "null"
    case Bool(b)  => b.toString
    case Num(d)   => if d.isNaN || d.isInfinite then "null" else if d == math.rint(d) && math.abs(d) < 1e15 then d.toLong.toString else d.toString
    case Str(s)   => Json.quote(s)
    case Arr(xs)  => xs.map(_.render).mkString("[", ",", "]")
    case Obj(fs)  => fs.map((k, v) => Json.quote(k) + ":" + v.render).mkString("{", ",", "}")

object Json:
  def quote(s: String): String =
    val b = StringBuilder("\"")
    s.foreach {
      case '"'  => b ++= "\\\""
      case '\\' => b ++= "\\\\"
      case '\n' => b ++= "\\n"
      case '\r' => b ++= "\\r"
      case '\t' => b ++= "\\t"
      case c if c < ' ' => b ++= "\\u" + ("000" + Integer.toHexString(c.toInt)).takeRight(4)
      case c    => b += c
    }
    b += '"'
    b.result()

  /** Parses a JSON text; Left with a message on any syntax error. */
  def parse(text: String): Either[String, Json] =
    var i = 0
    def ch(j: Int): Char = if j < text.length then text.charAt(j) else '\u0000'
    def fail(msg: String) = throw IllegalArgumentException(msg + " at " + i)
    def ws(): Unit = while i < text.length && ch(i).isWhitespace do i += 1
    def expect(c: Char): Unit = { ws(); if i < text.length && ch(i) == c then i += 1 else fail("expected '" + c + "'") }
    def value(): Json =
      ws()
      if i >= text.length then fail("unexpected end")
      ch(i) match
        case '{' =>
          i += 1; ws()
          val fs = Vector.newBuilder[(String, Json)]
          if ch(i) == '}' then i += 1
          else
            var more = true
            while more do
              ws(); val k = string(); expect(':'); fs += k -> value(); ws()
              if ch(i) == ',' then i += 1 else { expect('}'); more = false }
          Obj(fs.result())
        case '[' =>
          i += 1; ws()
          val xs = Vector.newBuilder[Json]
          if ch(i) == ']' then i += 1
          else
            var more = true
            while more do
              xs += value(); ws()
              if ch(i) == ',' then i += 1 else { expect(']'); more = false }
          Arr(xs.result())
        case '"' => Str(string())
        case 't' if text.startsWith("true", i)  => i += 4; Bool(true)
        case 'f' if text.startsWith("false", i) => i += 5; Bool(false)
        case 'n' if text.startsWith("null", i)  => i += 4; Null
        case c if c == '-' || c.isDigit =>
          val start = i
          while i < text.length && "+-0123456789.eE".contains(ch(i)) do i += 1
          text.substring(start, i).toDoubleOption.fold(fail("bad number"))(Num(_))
        case c => fail("unexpected '" + c + "'")
    def string(): String =
      if ch(i) != '"' then fail("expected string")
      i += 1
      val b = StringBuilder()
      while i < text.length && ch(i) != '"' do
        if ch(i) == '\\' then
          i += 1
          ch(i) match
            case 'n' => b += '\n'
            case 'r' => b += '\r'
            case 't' => b += '\t'
            case 'b' => b += '\b'
            case 'f' => b += '\f'
            case 'u' => b += (if i + 5 <= text.length then Integer.parseInt(text.substring(i + 1, i + 5), 16) else fail("bad escape")).toInt.toChar; i += 4
            case c   => b += c
        else b += ch(i)
        i += 1
      if i >= text.length then fail("unterminated string")
      i += 1
      b.result()
    try
      val v = value(); ws()
      if i != text.length then Left("trailing characters at " + i) else Right(v)
    catch case e: Exception => Left(Option(e.getMessage).getOrElse(e.toString))

/** The stored, versioned form of one figure's footprint edits (pure, serializable; also the input for a later write-back
  * of the edits into the Scala figure code):
  * {{{
  * {"format":"salsa-studio/footprint-edits","version":1,"figure":"BasicStep","offsets":"dancer-local",
  *  "edits":[{"timing":"On1","variant":"","dancer":"Leader","cycleBeat":0,"count":1,"dx":0.05,"dz":-0.02,"yaw":0.3,"contact":"Ball"}]}
  * }}}
  * dx / dz: the offset in metres, dancer-local (x = the dancer's left, z = forward); yaw: the extra turn of the foot in
  * radians (+ towards the dancer's left); contact: Whole (Step), Ball (Tap), Toe (Tipp) or null (the figure's own); count: the
  * count of cycleBeat (information only).
  */
object FootprintEditCodec:
  val Format: String  = "salsa-studio/footprint-edits"
  val Version: Int    = 1
  val Offsets: String = "dancer-local"

  def encode(figure: String, edits: FootprintEdits): String =
    val items = edits.forFigure(figure).byKey.toVector
      .sortBy((k, _) => (k.timing.ordinal, k.variant, k.dancer.ordinal, k.cycleBeat))
      .map { (k, e) =>
        Json.Obj(Vector(
          "timing" -> Json.Str(k.timing.toString),
          "variant" -> Json.Str(k.variant),
          "dancer" -> Json.Str(k.dancer.toString),
          "cycleBeat" -> Json.Num(k.cycleBeat),
          "bar" -> Json.Num(k.cycleBeat / 8 + 1),
          "count" -> Json.Num(Math.floorMod(k.cycleBeat, 8) + 1),
          "dx" -> Json.Num(round(e.offset.x)),
          "dz" -> Json.Num(round(e.offset.z)),
          "yaw" -> Json.Num(round(e.yaw)),
          "contact" -> e.contact.fold(Json.Null)(c => Json.Str(c.toString)),
          "pivotDeg" -> e.pivotDeg.fold(Json.Null)(d => Json.Num(round(d)))))
      }
    Json.Obj(Vector(
      "format" -> Json.Str(Format), "version" -> Json.Num(Version), "figure" -> Json.Str(figure),
      "offsets" -> Json.Str(Offsets), "edits" -> Json.Arr(items))).render

  private def round(d: Double): Double = math.rint(d * 1e6) / 1e6

  /** The figure and its edits, or why the text cannot be used (other format, unknown version, broken JSON). Single edits
    * with unknown values (a timing or dancer that does not exist) are skipped.
    */
  def decode(text: String): Either[String, (String, FootprintEdits)] =
    for
      json    <- Json.parse(text)
      _       <- Either.cond(json.field("format").flatMap(_.str).contains(Format), (), "not a footprint edit file")
      version <- json.field("version").flatMap(_.num).toRight("no version")
      _       <- Either.cond(version.toInt == Version, (), "unsupported version " + version.toInt)
      _       <- Either.cond(json.field("offsets").flatMap(_.str).forall(_ == Offsets), (), "unsupported offsets")
      figure  <- json.field("figure").flatMap(_.str).toRight("no figure")
      items   <- json.field("edits").flatMap(_.arr).toRight("no edits")
    yield
      val byKey = items.flatMap { it =>
        for
          timing <- it.field("timing").flatMap(_.str).flatMap(s => Timing.values.find(_.toString == s))
          dancer <- it.field("dancer").flatMap(_.str).flatMap(s => Dancer.values.find(_.toString == s))
          beat   <- it.field("cycleBeat").flatMap(_.num).map(_.toInt)
          variant = it.field("variant").flatMap(_.str).getOrElse("")
          contact = it.field("contact").flatMap(_.str).flatMap(s => FootContact.values.find(_.toString == s))
          dx      = it.field("dx").flatMap(_.num).getOrElse(0.0)
          dz      = it.field("dz").flatMap(_.num).getOrElse(0.0)
          yaw     = it.field("yaw").flatMap(_.num).getOrElse(0.0)
          piv     = it.field("pivotDeg").flatMap(_.num)
          edit    = FootprintEdit(Vec2(dx, dz), yaw, contact, piv)
          if !edit.isNeutral
        yield FootprintKey(figure, timing, dancer, beat, variant) -> edit
      }
      (figure, FootprintEdits(byKey.toMap))

/** Where footprint edits are kept between sessions, per figure. The web app uses LocalStorageFootprintEditStore; a later
  * store can write the edits back into the figure's Scala code from the same FootprintEditCodec format.
  */
trait FootprintEditStore:
  /** The stored edits of a figure (empty when nothing or nothing usable is stored). */
  def load(figure: String): FootprintEdits
  /** Stores the edits of a figure (only its own keys), replacing what was stored; no edits clears the entry. */
  def save(figure: String, edits: FootprintEdits): Unit
  /** Removes the stored entry of a figure. */
  def clear(figure: String): Unit

  /** The stored edits of several figures together. */
  def loadAll(figures: Iterable[String]): FootprintEdits = figures.foldLeft(FootprintEdits.Empty)(_ ++ load(_))

object FootprintEditStore:
  /** The storage key of a figure's entry (versioned with the format). */
  def key(figure: String): String = "salsa-studio:footprint-edits:v" + FootprintEditCodec.Version + ":" + figure

/** A store on a string key/value storage (localStorage in the browser, a map in tests), in FootprintEditCodec format. */
abstract class KeyValueFootprintEditStore extends FootprintEditStore:
  protected def get(key: String): Option[String]
  protected def set(key: String, value: String): Unit
  protected def remove(key: String): Unit

  def load(figure: String): FootprintEdits =
    get(FootprintEditStore.key(figure))
      .flatMap(t => FootprintEditCodec.decode(t).toOption)
      .collect { case (f, e) if f == figure => e }
      .getOrElse(FootprintEdits.Empty)

  def save(figure: String, edits: FootprintEdits): Unit =
    val own = edits.forFigure(figure)
    if own.isEmpty then clear(figure) else set(FootprintEditStore.key(figure), FootprintEditCodec.encode(figure, own))

  def clear(figure: String): Unit = remove(FootprintEditStore.key(figure))

/** A store in memory (tests, and a fallback when the browser has no usable localStorage). */
final class InMemoryFootprintEditStore extends KeyValueFootprintEditStore:
  val entries: scala.collection.mutable.Map[String, String] = scala.collection.mutable.Map.empty
  protected def get(key: String): Option[String]       = entries.get(key)
  protected def set(key: String, value: String): Unit  = entries(key) = value
  protected def remove(key: String): Unit              = entries.remove(key)
