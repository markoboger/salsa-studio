package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** UiState.pause: what a beat button or the scrubber does to the panel model. */
class UiStatePauseSpec extends AnyFunSuite with Matchers:
  private val cuddle = UiState.selectPosition(UiState(figure = "BasicStep"), Some(Position.Cuddle))

  test("pause while playing keeps everything and stops playback") {
    val p = UiState.pause(UiState.play(cuddle))
    p.playing shouldBe false
    p.danceFrom shouldBe Some(Position.Cuddle)
    p.dropdownPosition shouldBe Some(Position.Cuddle)
    p.figure shouldBe "BasicStep"
  }

  test("pause from the static pose starts the dance from it, paused; Play then resumes") {
    val p = UiState.pause(cuddle)
    p.playing shouldBe false
    p.staticView shouldBe None
    p.danceFrom shouldBe Some(Position.Cuddle)
    UiState.play(p).playing shouldBe true
    UiState.play(p).danceFrom shouldBe Some(Position.Cuddle)
  }

  test("pause with no position, or when already paused, changes nothing; Stop still returns to the static pose") {
    val plain = UiState(figure = "BasicStep")
    UiState.pause(plain) shouldBe plain
    val paused = UiState.pause(cuddle)
    UiState.pause(paused) shouldBe paused
    UiState.stop(paused).staticView shouldBe Some(Position.Cuddle)
  }
