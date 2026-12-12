package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import scala.scalajs.js
import scala.scalajs.js.typedarray.Uint8Array

/** The shipped sample files themselves (web/public/samples, read through Node's fs): every band sample's measured
  * onset is placed on the click's, and every German count word has its vowel (beat point) well inside the file and
  * within the voice's maximum advance. Cancelled when the files cannot be read (not run from the project root).
  */
class ShippedSamplesOnsetSpec extends AnyFunSuite with Matchers:
  private val root = "web/public/samples/"

  private def readWav(path: String): Option[(Array[Float], Double)] =
    try
      val fs  = js.Dynamic.global.require("fs")
      val buf = fs.readFileSync(path).asInstanceOf[Uint8Array]
      def u16(o: Int) = (buf(o) & 0xff) | ((buf(o + 1) & 0xff) << 8)
      def u32(o: Int) = u16(o) | (u16(o + 2) << 16)
      var o = 12
      var channels = 1; var sr = 44100; var bits = 16; var dataAt = -1; var dataLen = 0
      while o + 8 <= buf.length && dataAt < 0 do
        val id = (0 until 4).map(i => buf(o + i).toChar).mkString
        val sz = u32(o + 4)
        if id == "fmt " then { channels = u16(o + 10); sr = u32(o + 12); bits = u16(o + 22) }
        if id == "data" then { dataAt = o + 8; dataLen = sz }
        o += 8 + sz + (sz & 1)
      if bits != 16 || dataAt < 0 then None
      else
        val n = dataLen / 2 / channels
        val x = Array.tabulate(n) { i =>
          var s = 0.0
          for c <- 0 until channels do
            val v = u16(dataAt + (i * channels + c) * 2)
            s += (if v >= 32768 then v - 65536 else v) / 32768.0
          (s / channels).toFloat
        }
        Some((x, sr.toDouble))
    catch case _: Throwable => None

  private def ms(seconds: Double): String = (math.round(seconds * 10000) / 10.0).toString

  test("every band sample: leading silence under 15 ms, and its audible onset is placed on the click's") {
    for s <- Sound.samples do
      readWav(root + s.sampleFile.get) match
        case None => cancel("sample files not readable from this working directory")
        case Some((x, sr)) =>
          val onset = Onset.audibleOnset(x, sr)
          info(s.toString + " onset " + ms(onset) + " ms")
          onset should be < 0.015
          Onset.placement(onset).audibleAt(3.0, onset) shouldBe (3.0 + Onset.ClickOnset) +- 1e-9
  }

  test("every German count word: the vowel is inside the file and within the voice's maximum advance") {
    for count <- 1 to 8 do
      readWav(root + "count-de/count-" + count + ".wav") match
        case None => cancel("count voice files not readable from this working directory")
        case Some((x, sr)) =>
          val bp = Onset.beatPoint(x, sr)
          info(CountVoice.word(count) + ": first sound " + ms(Onset.audibleOnset(x, sr, 0.01)) + " ms, beat point " + ms(bp) + " ms")
          bp should be > 0.01
          bp should be <= Onset.MaxVoiceAdvance
          bp should be < x.length / sr
  }
