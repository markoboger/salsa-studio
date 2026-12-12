package salsa.engine.music

/** One hit of a pattern on the eighth-note grid of the 8-count: step 0 is count 1, step 1 "1-and", step 2 count 2, ...
  * step 15 "8-and". notes are MIDI note numbers (bass, piano); lengthSteps is how long a tone sounds, in eighths.
  */
final case class Hit(instrument: Instrument, step: Int, sound: Sound, velocity: Double, notes: Vector[Int] = Vector.empty,
    lengthSteps: Double = 0.5):
  require(step >= 0 && step < RhythmPatterns.Steps, s"step must be 0..${RhythmPatterns.Steps - 1}, was $step")
  require(velocity > 0 && velocity <= 1, s"velocity must be in (0, 1], was $velocity")
  /** Beat of this hit inside the 8-count (beat 0 = count 1). */
  def beat: Double = step.toDouble / RhythmPatterns.StepsPerBeat

/** Standard salsa patterns over one 8-count (two bars of 4/4), son clave 2-3. Own simple transcriptions of the
  * textbook patterns; nothing is taken from any other app.
  */
object RhythmPatterns:
  val StepsPerBeat: Int = 2
  val Beats: Int        = 8
  val Steps: Int        = Beats * StepsPerBeat

  /** Step of a count (1..8), optionally its "and". */
  def stepOf(count: Int, and: Boolean = false): Int =
    require(count >= 1 && count <= Beats, s"count must be 1..$Beats")
    (count - 1) * StepsPerBeat + (if and then 1 else 0)

  import Instrument.*
  import Sound.*

  /** Son clave 2-3: the two side on counts 2 and 3, the three side on 5, 6-and and 8. */
  val clave: Vector[Hit] =
    Vector(stepOf(2), stepOf(3), stepOf(5), stepOf(6, and = true), stepOf(8)).map(Hit(Clave, _, ClaveHit, 0.9))

  /** Conga tumbao (conga + tumba): heel-toe, slap on 2 and 6, open tones on 4 / 4-and and 8 / 8-and (tumba). */
  val conga: Vector[Hit] =
    def half(o: Int, lastDrum: Sound) = Vector(
      Hit(Conga, o + 0, CongaMuted, 0.35), Hit(Conga, o + 1, CongaMuted, 0.30),
      Hit(Conga, o + 2, CongaMuted, 0.85), Hit(Conga, o + 3, CongaMuted, 0.30),
      Hit(Conga, o + 4, CongaMuted, 0.35), Hit(Conga, o + 5, CongaMuted, 0.30),
      Hit(Conga, o + 6, CongaOpen, 0.90), Hit(Conga, o + 7, lastDrum, 0.85))
    half(0, CongaOpen) ++ half(8, TumbaOpen)

  /** Campana (cowbell): the mouth on every count, accent on 1 and 5, the neck on the "and" of 2, 3, 6 and 7. */
  val cowbell: Vector[Hit] =
    (1 to 8).map(c => Hit(Cowbell, stepOf(c), BellOpen, if c == 1 || c == 5 then 1.0 else 0.75)).toVector ++
      Vector(2, 3, 6, 7).map(c => Hit(Cowbell, stepOf(c, and = true), BellMuted, 0.5))

  /** Güiro: long scrape on every odd count, two short strokes on the even count and its "and". */
  val guiro: Vector[Hit] =
    Vector(1, 3, 5, 7).flatMap { c =>
      Vector(Hit(Guiro, stepOf(c), GuiroLong, 0.7), Hit(Guiro, stepOf(c + 1), GuiroShort, 0.6),
        Hit(Guiro, stepOf(c + 1, and = true), GuiroShort, 0.55))
    }

  /** Bongo martillo: eighth notes on the high drum (stronger on the counts), the open low drum on 4 and 8. */
  val bongos: Vector[Hit] =
    (0 until Steps).map { s =>
      if s == stepOf(4) || s == stepOf(8) then Hit(Bongos, s, BongoLow, 0.9)
      else Hit(Bongos, s, BongoHigh, if s % 2 == 0 then 0.75 else 0.4)
    }.toVector

  /** Cáscara 2-3 on the timbales shell: x.xx.x.x | x.x.xx.x */
  val timbalesSteps: Vector[Int] = Vector(0, 2, 3, 5, 7, 8, 10, 12, 13, 15)
  val timbales: Vector[Hit] =
    timbalesSteps.map(s => Hit(Timbales, s, TimbalesShell, if s == 0 || s == 8 then 0.9 else 0.65))

  /** Bass tumbao, I - V (C, G7): anticipated on the "and" of 2 and on 4 of each bar, notes held into the next bar. */
  val bass: Vector[Hit] = Vector(
    Hit(Bass, stepOf(2, and = true), BassTone, 0.9, Vector(36), 3.0), // C2
    Hit(Bass, stepOf(4), BassTone, 0.85, Vector(43), 5.0),            // G2, tied over count 5
    Hit(Bass, stepOf(6, and = true), BassTone, 0.9, Vector(43), 3.0), // G2
    Hit(Bass, stepOf(8), BassTone, 0.85, Vector(38), 5.0))            // D2, tied over count 1

  /** Piano montuno placeholder: off-beat chord stabs, C major then G7. */
  val CMajor: Vector[Int]     = Vector(60, 64, 67)
  val G7: Vector[Int]         = Vector(59, 62, 65, 67)
  val pianoSteps: Vector[Int] = Vector(1, 3, 4, 6, 9, 11, 12, 14)
  val piano: Vector[Hit] =
    pianoSteps.map(s => Hit(Piano, s, PianoTone, if s % 2 == 0 then 0.75 else 0.6, if s < 8 then CMajor else G7, 0.8))

  val all: Vector[Hit] = clave ++ conga ++ cowbell ++ guiro ++ bongos ++ timbales ++ bass ++ piano

  def of(instrument: Instrument): Vector[Hit] = all.filter(_.instrument == instrument)

  /** Hits by grid step, for fast scheduling. */
  val byStep: Vector[Vector[Hit]] = Vector.tabulate(Steps)(s => all.filter(_.step == s))

  /** Frequency in Hz of a MIDI note (A4 = 69 = 440 Hz). */
  def frequency(midi: Int): Double = 440.0 * math.pow(2.0, (midi - 69) / 12.0)
