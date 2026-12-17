package salsa.mocap

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.typedarray.Float32Array
import salsa.engine.{CaptureBeatSchedule, CaptureTick}
import salsa.engine.music.{CountLanguage, Onset}

/** Web Audio output of the spike viewer: the clave / conga / campana patterns and the spoken counts of the ticks that
  * CaptureAudioCursor takes from the viewer's CapturePlayback. Off until the user switches it on (autoplay policies);
  * in silent mode (?silent=1) everything is scheduled at gain 0. Event times come from the shared clock (performance time
  * in seconds); they are placed on the AudioContext clock relative to "now".
  */
final class SpikeAudio(samplesBase: String, silent: Boolean)(using ExecutionContext):
  private var ctx: js.Dynamic    = null
  private var master: js.Dynamic = null
  private val buffers            = mutable.Map.empty[String, js.Dynamic]
  private val onsets             = mutable.Map.empty[String, Double]
  private val beatPoints         = mutable.Map.empty[String, Double]
  private var pending            = List.empty[(Double, js.Dynamic)]
  var enabled: Boolean           = false
  var rhythm: Boolean            = true
  var voice: Boolean             = true
  var language: CountLanguage    = CountLanguage.Default
  var scheduledCount: Int        = 0
  var ready: Boolean             = false

  private def sampleFiles: Seq[String] =
    (0 until 16).flatMap(CaptureBeatSchedule.spikeHits).flatMap(_.sound.sampleFile).distinct ++
      CountLanguage.values.toSeq.flatMap(CountLanguage.clipPaths)

  def gain: Double = if master == null then 0.0 else master.gain.value.asInstanceOf[Double]

  /** Switch the output on (creates and resumes the AudioContext, loads the samples once). */
  def enable(): Future[Unit] =
    if ctx == null then
      val ctor = if !js.isUndefined(js.Dynamic.global.AudioContext) then js.Dynamic.global.AudioContext
                 else js.Dynamic.global.webkitAudioContext
      ctx = js.Dynamic.newInstance(ctor)()
      master = ctx.createGain()
      master.gain.value = if silent then 0.0 else 0.9
      master.connect(ctx.destination)
    enabled = true
    ctx.resume()
    if ready then Future.successful(())
    else Future.sequence(sampleFiles.map(load)).map(_ => ready = true)

  def disable(): Unit = { enabled = false; cancelPending() }

  private def load(file: String): Future[Unit] =
    val p = js.Dynamic.global.fetch(samplesBase + file).asInstanceOf[js.Promise[js.Dynamic]].toFuture
    p.flatMap(r => r.arrayBuffer().asInstanceOf[js.Promise[js.Any]].toFuture)
      .flatMap(ab => ctx.decodeAudioData(ab).asInstanceOf[js.Promise[js.Dynamic]].toFuture)
      .map { buf =>
        val data  = buf.getChannelData(0).asInstanceOf[Float32Array]
        val x     = Array.tabulate(data.length)(i => data(i))
        val rate  = buf.sampleRate.asInstanceOf[Double]
        buffers(file) = buf
        onsets(file) = Onset.audibleOnset(x, rate)
        beatPoints(file) = Onset.beatPoint(x, rate)
      }
      .recover { case _ => () }

  /** Stop everything scheduled that has not started yet (after a seek, a control change or a pause). */
  def cancelPending(): Unit =
    if ctx != null then
      val now = ctx.currentTime.asInstanceOf[Double]
      pending.filter(_._1 > now).foreach((_, src) => try src.stop() catch case _: Throwable => ())
      pending = pending.filter(_._1 <= now)

  /** Schedule the rhythm and voice of the ticks; returns (tick, sample file) of what was scheduled. */
  def schedule(ticks: Vector[CaptureTick], clockNow: Double): Vector[(CaptureTick, String)] =
    if !enabled || !ready || ctx == null then Vector.empty
    else
      val audioNow = ctx.currentTime.asInstanceOf[Double]
      def audioTime(t: Double) = audioNow + (t - clockNow)
      val drums =
        if !rhythm then Vector.empty
        else CaptureBeatSchedule.hits(ticks).flatMap { h =>
          h.hit.sound.sampleFile.map { f =>
            val place = Onset.placement(onsets.getOrElse(f, 0.0))
            play(f, audioTime(h.time) + place.delay, place.offset, h.hit.velocity * h.hit.instrument.level)
            h.tick -> f
          }
        }
      val words =
        if !voice then Vector.empty
        else CaptureBeatSchedule.voice(ticks, language).map { e =>
          val f = e.language.clipPath(e.count)
          play(f, Onset.voiceStart(audioTime(e.time), beatPoints.getOrElse(f, 0.0)), 0.0, 1.0)
          ticks.find(t => t.time == e.time && t.onCount).get -> f
        }
      scheduledCount += drums.size + words.size
      drums ++ words

  private def play(file: String, at: Double, offset: Double, level: Double): Unit =
    buffers.get(file).foreach { buf =>
      val now = ctx.currentTime.asInstanceOf[Double]
      if at >= now - 0.02 then
        val src = ctx.createBufferSource(); src.buffer = buf
        val g   = ctx.createGain(); g.gain.value = level
        src.connect(g); g.connect(master)
        src.start(math.max(at, now), offset)
        pending = (at, src) :: pending.filter(_._1 > now - 1.0)
    }
