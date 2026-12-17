package salsa.web

import org.scalajs.dom
import salsa.dsl.CapturedFigure
import salsa.engine.{BeatClock, CaptureAudioCursor, CaptureBeatSchedule, CapturePlayback}
import salsa.engine.music.*
import scala.collection.mutable
import scala.scalajs.js

/** Where the spoken counts come from. speak schedules count (1..8) so that its BEAT POINT (where the word is heard on
  * the beat: the vowel, see Onset.beatPoint) is at the click's audible time for the beat time t, into output, and
  * returns a function that stops it at a given time (for pause). The word therefore starts before t, by at most
  * Onset.MaxVoiceAdvance.
  */
trait VoiceSource:
  def load(c: dom.AudioContext): Unit
  def ready: Boolean
  def name: String
  def speak(c: dom.AudioContext, output: dom.AudioNode, count: Int, language: CountLanguage, t: Double)
      : Option[(Double => Unit, Double, Double)]

/** The count voice clips, one folder per CountLanguage (CC0 German recordings "eins" ... "acht" by Lingua Libre / Sebastian
  * Wallroth; the Spanish clips are cut from "Numbers in Spanish" by sergeeo, Freesound, CC BY 3.0). Every language is preloaded on load, so switching
  * the language at runtime never stalls: a word is simply taken from the buffers of the language it was scheduled with.
  * See web/public/samples/count-*  and ASSETS-LICENSES.md.
  */
final class SampleVoiceSource(base: String = "samples/") extends VoiceSource:
  private val buffers    = CountLanguage.values.map(l => l -> mutable.Map.empty[Int, dom.AudioBuffer]).toMap
  private val beatPoints = CountLanguage.values.map(l => l -> mutable.Map.empty[Int, Double]).toMap

  /** Clips loaded of this language (0..8). */
  def loadedFor(language: CountLanguage): Int = buffers(language).size

  /** Clips loaded in every language (8 = all languages are ready). */
  def loaded: Int = CountLanguage.values.map(loadedFor).min

  /** Measured beat point (vowel onset) of each word of this language in ms (debug hook and headless checks). */
  def beatPointsMs(language: CountLanguage): Map[Int, Double] = beatPoints(language).view.mapValues(_ * 1000).toMap

  def load(c: dom.AudioContext): Unit =
    for language <- CountLanguage.values.toSeq; count <- 1 to 8 do
      val url = base + language.clipPath(count)
      val onBuffer: js.Function1[dom.AudioBuffer, Unit] = b =>
        buffers(language)(count) = b
        val ch   = b.getChannelData(0)
        val data = new Array[Float](ch.length)
        var i    = 0
        while i < data.length do
          data(i) = ch(i); i += 1
        beatPoints(language)(count) = Onset.beatPoint(data, b.sampleRate)
      val onError: js.Function1[js.Any, Unit] = e => dom.console.warn(s"Salsa Studio: count voice $url not loaded", e)
      val toBuffer: js.Function1[js.Dynamic, js.Any] = r => r.arrayBuffer()
      val decode: js.Function1[js.typedarray.ArrayBuffer, js.Any] = ab => c.decodeAudioData(ab)
      js.Dynamic.global.fetch(url).`then`(toBuffer).`then`(decode).`then`(onBuffer).`catch`(onError)

  def ready: Boolean = loaded == 8
  def name: String   = "samples-" + CountLanguage.values.map(_.code).mkString("-")

  def speak(c: dom.AudioContext, output: dom.AudioNode, count: Int, language: CountLanguage, t: Double)
      : Option[(Double => Unit, Double, Double)] =
    buffers(language).get(count).map { b =>
      val src = c.createBufferSource()
      src.buffer = b
      src.connect(output)
      val now   = c.currentTime
      val start = Onset.voiceStart(t, beatPoints(language).getOrElse(count, 0.0))
      if start >= now then src.start(start)
      else src.start(now, math.min(now - start, b.duration)) // late: keep the beat point aligned by skipping into the word
      (src.stop(_), math.max(start, now), start + b.duration) // stop function, real start time, end time
    }

/** Schedules the count voice on the shared audio clock, on the same beat times as the metronome clicks
  * (CountVoiceSchedule uses ClickTrack.clicksBetweenBeats). Pumped by InstrumentPlayer together with the band, so pause,
  * stop, seek and tempo changes behave like the band. The master toggle fades the voice gain softly.
  */
final class CountVoicePlayer(audio: ClickPlayer, source: VoiceSource = SampleVoiceSource()):
  private var voice: CountVoice   = CountVoice.Default
  private var cursor: VoiceCursor = VoiceCursor()
  /** Capture mode: the words follow the captured figure's count clock (range, bar, once, phase). */
  private var captureCursor: CaptureAudioCursor = CaptureAudioCursor()
  private var lastCapture: Option[CapturedFigure] = None
  private var captureLock = 0
  /** Capture words whose count differed from the count shown at their time (0: locked). */
  def captureLockErrors: Int = captureLock
  /** Number of the current Play (restart increments it), so a new Play never inherits the previous run's schedule. */
  private var runId: Long = 0
  private var gainNode: Option[dom.GainNode] = None
  /** Words handed to the audio layer: stop function, end time, beat and start time (for a tempo change: Retime). */
  private val sources = mutable.ArrayBuffer.empty[(Double => Unit, Double, Retime.Scheduled)]
  private var lastClock: Option[BeatClock] = None
  private val listeners = mutable.ArrayBuffer.empty[CountVoice => Unit]
  /** Debug log of scheduled words: (count, beat, time, beat time on the clock). */
  val scheduled = mutable.ArrayBuffer.empty[js.Dictionary[js.Any]]

  def state: CountVoice = voice
  def onChange(f: CountVoice => Unit): Unit = listeners += f

  def setVoice(v: CountVoice): Unit =
    val masterChanged = v.masterOn != voice.masterOn
    voice = v
    if masterChanged then gainNode.foreach(g => softRamp(g.gain, audio.now, v.masterGain))
    listeners.foreach(_(v))

  def pump(clock: Option[BeatClock], capture: Option[CapturedFigure] = None): Unit =
    if audio.started then
      val c   = audio.context
      val g   = gainNode.getOrElse(build(c))
      val now = c.currentTime
      if capture != lastCapture then
        // another capture or the switch to or from capture mode: words still to come are dropped, both cursors start over
        cancelPending(now)
        cursor = VoiceCursor(None, runId)
        captureCursor = CaptureAudioCursor()
        lastCapture = capture
      val wasRunning = if capture.isDefined then captureCursor.running else cursor.running
      // a tempo change (the clock was re-anchored): words that have not started yet are scheduled again on the new clock
      if wasRunning && clock.exists(cl => lastClock.exists(_ != cl)) then retime(now)
      lastClock = clock
      val events: Vector[VoiceEvent] = capture match
        case None =>
          val (next, ev) = cursor.pump(clock, now, voice, playRun = runId)
          cursor = next
          ev
        case Some(captured) =>
          val playback = clock.map(CapturePlayback(captured, _))
          val (next, ticks) = captureCursor.pump(playback, now)
          captureCursor = next
          val words = CaptureBeatSchedule.voice(ticks, voice.language).filter(e => voice.speaks(e.count))
          playback.foreach(p => captureLock += words.count(w => p.countAt(w.time + 1e-6) != w.count))
          words
      if clock.isEmpty && wasRunning then
        val end = now + Fade.Seconds
        sources.foreach { (stop, _, _) => try stop(end) catch case _: Throwable => () }
        sources.clear()
      events.foreach { e =>
        source.speak(c, g, e.count, e.language, e.time).foreach { (stop, started, end) =>
          sources += ((stop, end, Retime.Scheduled(e.beat.toDouble, started)))
        }
        scheduled += js.Dictionary("count" -> e.count, "language" -> e.language.code, "beat" -> e.beat.toDouble, "time" -> e.time,
          "clickTime" -> clock.fold(Double.NaN)(_.timeOf(e.beat.toDouble)), "capture" -> capture.isDefined)
        if scheduled.size > 200 then scheduled.remove(0)
      }
      if sources.nonEmpty then sources.filterInPlace(_._2 > now)

  private def retime(now: Double): Unit =
    val cancelled = cancelPending(now)
    if lastCapture.isDefined then
      captureCursor = CaptureAudioCursor(Retime.resumeFrom(captureCursor.scheduledUntil, cancelled))
    else cursor = cursor.resume(Retime.resumeFrom(cursor.scheduledUntil, cancelled))

  private def cancelPending(now: Double): Vector[Retime.Scheduled] =
    val cancelled = sources.filter(_._3.start > now)
    cancelled.foreach { (stop, _, _) => try stop(0) catch case _: Throwable => () }
    sources.filterInPlace(_._3.start <= now)
    cancelled.map(_._3).toVector

  /** A new Play: forget the previous run completely. Words still scheduled from it are stopped (soft fade), the cursor
    * starts over, so the first word is the clock's start beat's count, on the same beat time as the click and the band.
    * Called with the click track's reset on every Play, before the first pump of the new clock.
    */
  def restart(): Unit =
    runId += 1
    lastClock = None
    val end = audio.now + Fade.Seconds
    sources.foreach { (stop, _, _) => try stop(end) catch case _: Throwable => () }
    sources.clear()
    cursor = VoiceCursor(None, runId)
    captureCursor = CaptureAudioCursor()

  def masterGain: Option[Double] = SilentOutput.stageGain(gainNode.map(_.gain.value))

  /** The language the next scheduled word is spoken in (switching it never touches the cursor, so beats are unchanged). */
  def language: CountLanguage = voice.language
  def setLanguage(l: CountLanguage): Unit = setVoice(voice.withLanguage(l))
  def loadedFor(l: CountLanguage): Int = source match
    case s: SampleVoiceSource => s.loadedFor(l)
    case _                    => if source.ready then 8 else 0
  def loaded: Int = source match
    case s: SampleVoiceSource => s.loaded
    case _                    => if source.ready then 8 else 0

  private def build(c: dom.AudioContext): dom.GainNode =
    val g = c.createGain()
    g.gain.value = voice.masterGain
    g.connect(SilentOutput.destination(c)) // silent test mode: a gain fixed at 0 before the output
    gainNode = Some(g)
    source.load(c)
    g

  private def softRamp(p: dom.AudioParam, now: Double, to: Double): Unit =
    val from = p.value
    p.cancelScheduledValues(now)
    p.setValueAtTime(from, now)
    p.linearRampToValueAtTime(to, now + SoundMutes.SoftFadeSeconds)
