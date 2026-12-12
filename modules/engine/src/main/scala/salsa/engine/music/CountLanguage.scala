package salsa.engine.music

/** The language of the count voice. Each language names its clip folder (under samples/, one file count-1.wav ...
  * count-8.wav per language) and its spoken words, so a voice can be swapped by changing one entry here.
  * The German voice is the default and keeps its count pattern and timing.
  */
enum CountLanguage(val code: String, val label: String, val folder: String, val words: Vector[String]):
  case German  extends CountLanguage("de", "DE", "count-de", Vector("eins", "zwei", "drei", "vier", "fünf", "sechs", "sieben", "acht"))
  case Spanish extends CountLanguage("es", "ES", "count-es", Vector("uno", "dos", "tres", "cuatro", "cinco", "seis", "siete", "ocho"))

  /** The spoken word of this count (1..8) in this language. */
  def word(count: Int): String =
    require(count >= 1 && count <= 8, s"count must be 1..8, was $count")
    words(count - 1)

  /** The clip file of this count (1..8), relative to the samples folder, e.g. count-de/count-3.wav. */
  def clipPath(count: Int): String =
    require(count >= 1 && count <= 8, s"count must be 1..8, was $count")
    s"$folder/count-$count.wav"

object CountLanguage:
  val Default: CountLanguage = German

  /** Every clip of this language, in count order (what the player preloads). */
  def clipPaths(language: CountLanguage): Vector[String] = (1 to 8).toVector.map(language.clipPath)

  /** Lenient lookup by stored code; anything unknown is None (the caller falls back to German). */
  def fromCode(code: String): Option[CountLanguage] = values.find(_.code == code.trim.toLowerCase)
