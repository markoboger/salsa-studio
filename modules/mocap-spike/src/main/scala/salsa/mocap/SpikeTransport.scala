package salsa.mocap

import salsa.dsl.CapturedFigure
import salsa.engine.{CapturePlayback, Tempo}

/** Play/pause and tempo of the spike viewer around ONE CapturePlayback: the AnimationMixer of both dancers, the count
  * and bar display and the rhythm/count voice all read their position from it, so they cannot drift apart.
  *
  * pausedAt: the playback position while paused (None: playing). Changing the tempo keeps the position continuous,
  * changing the captured figure (count range, bar, once, phase, mirror) restarts at its first played count.
  */
final case class SpikeTransport(playback: CapturePlayback, pausedAt: Option[Double]):
  def captured: CapturedFigure = playback.captured
  def bpm: Double              = playback.clock.bpm
  def playing: Boolean         = pausedAt.isEmpty

  def positionAt(time: Double): Double = pausedAt.getOrElse(playback.countPositionAt(time))
  def clipTimeAt(time: Double): Double = captured.clipTimeAt(positionAt(time))
  def countAt(time: Double): Int       = captured.countAt(positionAt(time))
  def frameAt(time: Double): Int       = captured.clip.frameAt(clipTimeAt(time))
  def finishedAt(time: Double): Boolean = captured.isFinishedAt(positionAt(time))

  /** How many times the played range has started (1 = first pass); stays 1 for a range played once. */
  def passAt(time: Double): Int =
    val n = captured.playedCounts.length
    if !captured.controls.loop then 1
    else math.floor((positionAt(time) + captured.controls.phaseOffset + 1e-9) / n).toInt + 1

  /** The playback that drives the audio scheduling: only while playing. */
  def activePlayback: Option[CapturePlayback] = if playing then Some(playback) else None

  def pause(time: Double): SpikeTransport = if playing then copy(pausedAt = Some(positionAt(time))) else this

  def play(time: Double): SpikeTransport = pausedAt match
    case None    => this
    case Some(p) =>
      // a range played once that has ended starts again from its first count
      val from = if captured.isFinishedAt(p) then 0.0 else p
      SpikeTransport(CapturePlayback.resume(captured, bpm, from, time), None)

  def toggle(time: Double): SpikeTransport = if playing then pause(time) else play(time)

  def withBpm(newBpm: Double, time: Double): SpikeTransport =
    val b = Tempo.clamp(newBpm)
    if playing then copy(playback = playback.withBpm(b, time))
    else copy(playback = CapturePlayback.resume(captured, b, pausedAt.getOrElse(0.0), time))

  /** Seek to a playback position (pauses there). */
  def seek(position: Double, time: Double): SpikeTransport =
    SpikeTransport(CapturePlayback.resume(captured, bpm, position, time), Some(position))

  def withCaptured(next: CapturedFigure, time: Double): SpikeTransport =
    SpikeTransport(CapturePlayback.resume(next, bpm, 0.0, time), pausedAt.map(_ => 0.0))

object SpikeTransport:
  def start(captured: CapturedFigure, bpm: Double, time: Double, paused: Boolean = false): SpikeTransport =
    SpikeTransport(CapturePlayback.start(captured, time, Some(Tempo.clamp(bpm))), if paused then Some(0.0) else None)
