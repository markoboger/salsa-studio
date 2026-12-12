package salsa.engine.music

/** Silent test mode for browser checks and automated tests: when the page is opened with the query flag ?silent=1
  * (or localStorage['salsa-studio:silent'] is set to "1"), every audio output of the app (music, metronome and count
  * voice) is forced to gain 0, while scheduling and the transport keep running, so timing checks still work.
  *
  * The decision is pure and lives here; the web module reads the URL and storage and wires it into the audio graph
  * (salsa.web.SilentOutput). Silent mode is never written into the persisted SoundState ("salsa-studio:sound"), so the
  * user's own mute settings are unaffected.
  */
object SilentMode:
  val QueryFlag: String  = "silent"
  val StorageKey: String = "salsa-studio:silent"

  private val OnValues  = Set("1", "true", "on", "yes")
  private val OffValues = Set("0", "false", "off", "no")

  private def truthy(v: String): Boolean = OnValues.contains(v.trim.toLowerCase)

  /** The query flag in a location search string ("?a=1&silent=1"): Some(true) for silent, Some(false) for
    * silent=0, None when the flag is absent. A bare silent counts as on.
    */
  def fromQuery(search: String): Option[Boolean] =
    val query = Option(search).getOrElse("").stripPrefix("?")
    val flags = query.split("&").toList.filter(_.nonEmpty).flatMap { part =>
      part.split("=", 2) match
        case Array(k, v) if k == QueryFlag => Some(if OffValues.contains(v.trim.toLowerCase) then false else truthy(v))
        case Array(k) if k == QueryFlag    => Some(true)
        case _                             => None
    }
    if flags.isEmpty then None else Some(flags.contains(true))

  /** Silent mode for a page: the query flag decides when it is present (so ?silent=0 overrides a stored "1"),
    * otherwise the stored value localStorage['salsa-studio:silent'].
    */
  def enabled(search: String, stored: Option[String]): Boolean =
    fromQuery(search).getOrElse(stored.exists(truthy))

  /** The gain an output stage really gets: 0 in silent mode, otherwise the gain the sound settings ask for. */
  def outputGain(silent: Boolean, gain: Double): Double = if silent then 0.0 else gain
