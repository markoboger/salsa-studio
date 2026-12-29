package salsa.web

import org.scalajs.dom
import salsa.dsl.CapturedFigure
import salsa.engine.{BeatClock, CaptureAudioCursor, CaptureBeatSchedule, CapturePlayback}
import salsa.engine.music.*
import scala.collection.mutable
import scala.scalajs.js

/** Thin Web Audio layer of the rhythm section: one gain node per instrument (the mixer's fade targets, ramped over
  * Fade.Seconds), a transport gain that closes on pause, CC0 samples for the percussion and small synths for the
  * timbales shell, bass and piano. All timing and mixing decisions are in salsa.engine.music (pure, tested).
  *
  * It shares the AudioContext of the click track and does nothing before that context exists (first Play).
  */
final class InstrumentPlayer(audio: ClickPlayer, sampleBase: String = "samples/"):
  /** The sound settings as left before the last page load (localStorage), so a reload keeps them. */
  private val restored: SoundState = SoundStorage.load()
  private var mixerState: Mixer   = restored.mixer
  /** The count voice, pumped together with the band on the same clock. */
  val countVoice = CountVoicePlayer(audio)
  private var mutes: SoundMutes   = restored.mutes
  private var externalMusicActive: Boolean = false
  private val muteListeners = mutable.ArrayBuffer.empty[SoundMutes => Unit]
  private var cursor: MusicCursor = MusicCursor()
  /** Capture mode (a capture model in the main viewer): the band follows the captured figure's count clock instead. */
  private var captureCursor: CaptureAudioCursor = CaptureAudioCursor()
  private var lastCapture: Option[CapturedFigure] = None
  private var captureLock = 0
  private var captureHits = 0
  /** Capture hits whose count differed from the count shown at their time (0: audio and animation are locked). */
  def captureLockErrors: Int = captureLock
  /** Capture hits scheduled since the page loaded. */
  def captureScheduledHits: Int = captureHits
  private var graph: Option[InstrumentPlayer.Graph] = None
  private val buffers = mutable.Map.empty[Sound, dom.AudioBuffer]
  /** Measured audible onset (seconds into the file) of every loaded sample, see salsa.engine.music.Onset. */
  private val sampleOnsets = mutable.Map.empty[Sound, Double]
  /** Scheduled sources with their end times, so Pause can stop what is still to come, and with their beat and start
    * time, so a tempo change can cancel the ones that have not started yet and schedule them again (Retime).
    */
  private val sources = mutable.ArrayBuffer.empty[(Double => Unit, Double, Retime.Scheduled)]
  private var current = Retime.Scheduled(0, 0) // the event being played, for track()
  private var lastClock: Option[BeatClock] = None
  private var noise: Option[dom.AudioBuffer] = None
  private val listeners = mutable.ArrayBuffer.empty[Mixer => Unit]

  def mixer: Mixer = mixerState
  def soundMutes: SoundMutes = mutes

  def onMutesChange(f: SoundMutes => Unit): Unit = muteListeners += f

  private def effectiveMusicGain: Double =
    if externalMusicActive then 0.0 else mutes.musicMasterGain

  /** True while original video audio or an open salsa song replaces the built-in rhythm section. */
  def setExternalMusicActive(active: Boolean): Unit =
    if active != externalMusicActive then
      externalMusicActive = active
      graph.foreach(g => softRamp(g.master.gain, audio.now, effectiveMusicGain))

  /** New mute state: the music master gain ramps softly; the metronome gain follows through MetronomeBus. */
  def setMutes(m: SoundMutes): Unit =
    mutes = m
    graph.foreach(g => softRamp(g.master.gain, audio.now, effectiveMusicGain))
    MetronomeBus.setGain(m.metronomeGain)
    persist()
    muteListeners.foreach(_(m))

  def onChange(f: Mixer => Unit): Unit = listeners += f

  /** New mixer state: every channel gain ramps to its new target (no clicks). */
  def setMixer(m: Mixer): Unit =
    mixerState = m
    graph.foreach(g => applyGains(g, audio.now))
    persist()
    listeners.foreach(_(m))

  /** The current sound settings as one value (what is stored). */
  def soundState: SoundState = SoundState(mutes, countVoice.state, mixerState)

  private def persist(): Unit = SoundStorage.save(soundState)

  // Restore the stored settings before the first Play builds the audio graph, so the graph starts from them; the
  // metronome bus remembers its gain until the first click creates it.
  countVoice.setVoice(restored.voice)
  MetronomeBus.setGain(mutes.metronomeGain)
  countVoice.onChange(_ => persist())

  /** Call every ~25 ms with the running clock (None while paused or stopped). With a captured figure (capture mode of
    * the main viewer) the clock's beat is the capture's playback position, and band and count voice follow its count
    * range, bar, once/looped and phase (CaptureBeatSchedule) instead of the plain 8-count.
    */
  def pump(clock: Option[BeatClock], capture: Option[CapturedFigure] = None): Unit =
    countVoice.pump(clock, capture)
    if audio.started then
      val c = audio.context
      val g = graph.getOrElse(build(c))
      val now = c.currentTime
      if capture != lastCapture then
        // another capture (model, range, bar, ...) or the switch to or from capture mode: what is still to come is
        // dropped, both cursors start over at the current position (never a burst of old events)
        cancelPending(now)
        cursor = MusicCursor()
        captureCursor = CaptureAudioCursor()
        lastCapture = capture
      val wasRunning = if capture.isDefined then captureCursor.running else cursor.running
      // a tempo change (the clock was re-anchored): sources that have not started yet are scheduled again on the new clock
      if wasRunning && clock.exists(cl => lastClock.exists(_ != cl)) then retime(now)
      lastClock = clock
      val events: Vector[MusicEvent] = capture match
        case None =>
          val (next, ev) = cursor.pump(clock, now)
          cursor = next
          ev
        case Some(captured) =>
          val playback = clock.map(CapturePlayback(captured, _))
          val (next, ticks) = captureCursor.pump(playback, now)
          captureCursor = next
          playback.foreach(p => captureLock += CaptureBeatSchedule.lockErrors(p, ticks))
          val hits = CaptureBeatSchedule.hits(ticks, CaptureBeatSchedule.bandHits)
          captureHits += hits.size
          hits.map(h => MusicEvent(h.time, h.tick.position, h.hit))
      clock match
        case None =>
          if wasRunning then silence(g, now)
        case Some(cl) =>
          if !wasRunning then open(g, now)
          events.foreach(e => play(c, g, cl, e))
      if sources.nonEmpty then sources.filterInPlace(_._2 > now)

  private def retime(now: Double): Unit =
    val cancelled = cancelPending(now)
    if lastCapture.isDefined then
      captureCursor = CaptureAudioCursor(Retime.resumeFrom(captureCursor.scheduledUntil, cancelled))
    else cursor = cursor.resume(Retime.resumeFrom(cursor.scheduledUntil, cancelled))

  /** Stops the sources that have not started yet; returns their beats and start times. */
  private def cancelPending(now: Double): Vector[Retime.Scheduled] =
    val cancelled = sources.filter(_._3.start > now)
    cancelled.foreach { (stop, _, _) => try stop(0) catch case _: Throwable => () }
    sources.filterInPlace(_._3.start <= now)
    cancelled.map(_._3).toVector

  /** Current channel gains (for the strip's debug hook and headless checks); empty before the first Play. */
  def channelGains: Map[Instrument, Double] = graph.fold(Map.empty)(_.channels.view.mapValues(_.gain.value).toMap)

  def transportGain: Option[Double] = graph.map(_.transport.gain.value)

  /** Music master gain (None before the first Play) and metronome gain (None before the click bus exists). */
  def masterGain: Option[Double] = SilentOutput.masterGain(graph.map(_.master.gain.value))
  def metronomeGain: Option[Double] = SilentOutput.stageGain(MetronomeBus.gain)

  def loadedSamples: Int = buffers.size

  /** Debug log of the scheduled metronome clicks (count, beat, time, level, capture), for the headless checks. */
  def scheduledClicks: mutable.ArrayBuffer[js.Dictionary[js.Any]] = audio.scheduled

  /** Audible onset in ms of each loaded sample (debug hook and headless checks). */
  def onsetsMs: Map[String, Double] = sampleOnsets.view.map((s, o) => s.toString -> o * 1000).toMap

  // ---------- graph ----------

  private def build(c: dom.AudioContext): InstrumentPlayer.Graph =
    val transport = c.createGain()
    transport.gain.value = 0
    val master = c.createGain()
    transport.connect(master)
    master.connect(SilentOutput.destination(c)) // silent test mode: a gain fixed at 0 before the output
    master.gain.value = effectiveMusicGain
    val channels = Instrument.values.map { i =>
      val g = c.createGain()
      g.gain.value = mixerState.targetGain(i)
      g.connect(transport)
      i -> g
    }.toMap
    val gr = InstrumentPlayer.Graph(transport, master, channels)
    graph = Some(gr)
    noise = Some(makeNoise(c))
    loadSamples(c)
    gr

  private def ramp(p: dom.AudioParam, now: Double, to: Double): Unit =
    val from = p.value
    p.cancelScheduledValues(now)
    p.setValueAtTime(from, now)
    p.linearRampToValueAtTime(to, now + Fade.Seconds)

  private def softRamp(p: dom.AudioParam, now: Double, to: Double): Unit =
    val from = p.value
    p.cancelScheduledValues(now)
    p.setValueAtTime(from, now)
    p.linearRampToValueAtTime(to, now + SoundMutes.SoftFadeSeconds)

  private def applyGains(g: InstrumentPlayer.Graph, now: Double): Unit =
    Instrument.values.foreach(i => ramp(g.channels(i).gain, now, mixerState.targetGain(i)))

  private def open(g: InstrumentPlayer.Graph, now: Double): Unit = ramp(g.transport.gain, now, 1.0)

  /** Pause/Stop: fade the section out and cancel everything still scheduled. */
  private def silence(g: InstrumentPlayer.Graph, now: Double): Unit =
    ramp(g.transport.gain, now, 0.0)
    val end = now + Fade.Seconds + 0.005
    sources.foreach { (s, _, _) => try s(end) catch case _: Throwable => () }
    sources.clear()
    audio.cancelPending() // clicks within the look-ahead that have not sounded yet

  private def loadSamples(c: dom.AudioContext): Unit =
    Sound.samples.foreach { s =>
      val url = sampleBase + s.sampleFile.get
      val onBuffer: js.Function1[dom.AudioBuffer, Unit] = b =>
        buffers(s) = b
        val ch   = b.getChannelData(0)
        val data = new Array[Float](ch.length)
        var i    = 0
        while i < data.length do
          data(i) = ch(i); i += 1
        sampleOnsets(s) = Onset.audibleOnset(data, b.sampleRate)
      val onError: js.Function1[js.Any, Unit] = e => dom.console.warn(s"Salsa Studio: sample $url not loaded", e)
      val toBuffer: js.Function1[js.Dynamic, js.Any] = r => r.arrayBuffer()
      val decode: js.Function1[js.typedarray.ArrayBuffer, js.Any] = ab => c.decodeAudioData(ab)
      js.Dynamic.global.fetch(url)
        .`then`(toBuffer).`then`(decode).`then`(onBuffer).`catch`(onError)
    }

  private def makeNoise(c: dom.AudioContext): dom.AudioBuffer =
    val len = (c.sampleRate * 0.12).toInt
    val b   = c.createBuffer(1, len, c.sampleRate.toInt)
    val d   = b.getChannelData(0)
    var seed = 12345L
    for k <- 0 until len do
      seed = (seed * 1103515245L + 12345L) & 0x7fffffffL
      d(k) = (seed.toDouble / 0x7fffffffL * 2 - 1).toFloat
    b

  // ---------- voices ----------

  private def track(stop: Double => Unit, end: Double): Unit = sources += ((stop, end, current))

  private def envelope(c: dom.AudioContext, t: Double, peak: Double, attack: Double, decayTo: Double, end: Double): dom.GainNode =
    val g = c.createGain()
    g.gain.setValueAtTime(0.0001, t)
    g.gain.linearRampToValueAtTime(peak, t + attack)
    g.gain.exponentialRampToValueAtTime(math.max(decayTo, 0.0001), end)
    g

  private def play(c: dom.AudioContext, g: InstrumentPlayer.Graph, clock: BeatClock, e: MusicEvent): Unit =
    val out = g.channels(e.hit.instrument)
    val t   = math.max(e.time, c.currentTime)
    val v   = e.hit.velocity
    current = Retime.Scheduled(e.beat, t)
    // every sound is placed so that its AUDIBLE onset coincides with the click's (salsa.engine.music.Onset)
    val ts  = t + Onset.synthOnset(e.hit.sound).fold(0.0)(o => Onset.placement(o).delay)
    e.hit.sound match
      case Sound.TimbalesShell => shell(c, out, ts, v)
      case Sound.BassTone      => bass(c, out, ts, v, e.hit.notes, e.durationAt(clock))
      case Sound.PianoTone     => piano(c, out, ts, v, e.hit.notes, e.durationAt(clock))
      case s                   =>
        buffers.get(s).foreach(b => sample(c, out, t, v, b, Onset.placement(sampleOnsets.getOrElse(s, 0.0))))

  /** Starts the sample so that its first audible sound is at the click's audible time: the leading silence is skipped
    * (offset into the buffer), or the start is delayed a little when the file sounds before the click would.
    */
  private def sample(c: dom.AudioContext, out: dom.AudioNode, t: Double, v: Double, b: dom.AudioBuffer,
      p: Onset.Placement): Unit =
    val src = c.createBufferSource()
    src.buffer = b
    val g = c.createGain()
    g.gain.value = v
    src.connect(g)
    g.connect(out)
    src.start(t + p.delay, p.offset)
    track(src.stop(_), t + p.delay + b.duration - p.offset)

  /** Timbales shell (cáscara): a band-passed noise tick plus a short high triangle "ping". */
  private def shell(c: dom.AudioContext, out: dom.AudioNode, t: Double, v: Double): Unit =
    noise.foreach { nb =>
      val n = c.createBufferSource()
      n.buffer = nb
      val bp = c.createBiquadFilter()
      bp.`type` = "bandpass"
      bp.frequency.value = 3200
      bp.Q.value = 1.2
      val env = envelope(c, t, v, 0.001, 0.0001, t + 0.06)
      n.connect(bp); bp.connect(env); env.connect(out)
      n.start(t); n.stop(t + 0.08)
      track(n.stop(_), t + 0.08)
    }
    val o = c.createOscillator()
    o.`type` = "triangle"
    o.frequency.value = 1250
    val env = envelope(c, t, v * 0.5, 0.001, 0.0001, t + 0.035)
    o.connect(env); env.connect(out)
    o.start(t); o.stop(t + 0.05)
    track(o.stop(_), t + 0.05)

  /** Bass: sine + triangle through a low-pass, plucked envelope held for the note length. */
  private def bass(c: dom.AudioContext, out: dom.AudioNode, t: Double, v: Double, notes: Vector[Int], dur: Double): Unit =
    val end = t + math.max(0.12, dur)
    val lp  = c.createBiquadFilter()
    lp.`type` = "lowpass"
    lp.frequency.value = 700
    val env = envelope(c, t, v * 0.7, 0.008, v * 0.2, end - 0.03)
    env.gain.linearRampToValueAtTime(0.0001, end)
    lp.connect(env); env.connect(out)
    for n <- notes; (wave, mix) <- Seq(("sine", 1.0), ("triangle", 0.35)) do
      val o = c.createOscillator()
      o.`type` = wave
      o.frequency.value = RhythmPatterns.frequency(n)
      val m = c.createGain(); m.gain.value = mix
      o.connect(m); m.connect(lp)
      o.start(t); o.stop(end + 0.01)
      track(o.stop(_), end + 0.01)

  /** Piano placeholder: per chord note a triangle with a soft octave sine, fast attack, exponential decay. */
  private def piano(c: dom.AudioContext, out: dom.AudioNode, t: Double, v: Double, notes: Vector[Int], dur: Double): Unit =
    val end = t + math.min(0.6, math.max(0.15, dur)) + 0.12
    val env = envelope(c, t, v * 0.45 / math.max(1, notes.size / 2), 0.004, 0.0001, end)
    env.connect(out)
    for n <- notes; (wave, mult, mix) <- Seq(("triangle", 1.0, 1.0), ("sine", 2.0, 0.3)) do
      val o = c.createOscillator()
      o.`type` = wave
      o.frequency.value = RhythmPatterns.frequency(n) * mult
      val m = c.createGain(); m.gain.value = mix
      o.connect(m); m.connect(env)
      o.start(t); o.stop(end + 0.01)
      track(o.stop(_), end + 0.01)

object InstrumentPlayer:
  final case class Graph(transport: dom.GainNode, master: dom.GainNode, channels: Map[Instrument, dom.GainNode])
