package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The panel selections survive Play, Stop, restart and plane changes. */
class UiStateSpec extends AnyFunSuite with Matchers:
  private val heels = CoupleHeels(FootHeels(HeelState.Raised, HeelState.Flat), FootHeels.Flat)
  private val planes = HandPlanes(Some(HandPlane.Chest), Some(HandPlane.Hip))

  private def cuddle: UiState =
    val s0 = UiState(figure = "BasicStep")
    val s1 = UiState.selectPosition(s0, Some(Position.Cuddle))
    val s2 = UiState.setPlane(UiState.setPlane(s1, Hand.Left, planes.left), Hand.Right, planes.right)
    UiState.setHeels(s2, Dancer.Leader, heels.leader)

  private def kept(s: UiState): Unit =
    s.position shouldBe Some(Position.Cuddle)
    s.dropdownPosition shouldBe Some(Position.Cuddle)
    s.figure shouldBe "BasicStep"
    s.planes shouldBe planes
    s.heels.leader shouldBe heels.leader

  test("Play from the static Cuddle pose keeps the position, figure, planes and heels; the dance starts from Cuddle") {
    val p = UiState.play(cuddle)
    kept(p)
    p.playing shouldBe true
    p.staticView shouldBe None
    p.danceFrom shouldBe Some(Position.Cuddle)
  }

  test("Pause keeps everything, and Play resumes") {
    val paused = UiState.play(UiState.play(cuddle))
    kept(paused)
    paused.playing shouldBe false
    paused.danceFrom shouldBe Some(Position.Cuddle)
    val resumed = UiState.play(paused)
    kept(resumed)
    resumed.playing shouldBe true
  }

  test("Stop returns to the static Cuddle pose and keeps the selections; Play starts again from Cuddle") {
    val stopped = UiState.stop(UiState.play(cuddle))
    kept(stopped)
    stopped.playing shouldBe false
    stopped.staticView shouldBe Some(Position.Cuddle)
    val again = UiState.play(stopped)
    kept(again)
    again.danceFrom shouldBe Some(Position.Cuddle)
  }

  test("a plane change during play keeps the position, figure and heels") {
    val playing = UiState.play(cuddle)
    val changed = UiState.setPlane(playing, Hand.Left, Some(HandPlane.NeckShoulder))
    changed.position shouldBe Some(Position.Cuddle)
    changed.dropdownPosition shouldBe Some(Position.Cuddle)
    changed.figure shouldBe "BasicStep"
    changed.planes.left shouldBe Some(HandPlane.NeckShoulder)
    changed.planes.right shouldBe planes.right
    changed.heels.leader shouldBe heels.leader
    changed.danceFrom shouldBe Some(Position.Cuddle)
  }

  test("heel, visibility, figure and timing changes during play keep the position") {
    val playing = UiState.play(cuddle)
    for s <- List(
      UiState.setHeels(playing, Dancer.Follower, FootHeels(HeelState.Raised, HeelState.Raised)),
      UiState.setVisibility(playing, DancerVisibility.values.last),
      UiState.selectFigure(playing, "BasicStep"),
      UiState.setTiming(playing, Timing.On2),
      UiState.setBpm(playing, 120)
    ) do s.dropdownPosition shouldBe Some(Position.Cuddle)
  }

  test("choosing \"Play figure\" leaves the static position; Play then dances the plain figure") {
    val none = UiState.selectPosition(UiState.play(cuddle), None)
    none.position shouldBe None
    none.danceFrom shouldBe None
    val p = UiState.play(none)
    p.danceFrom shouldBe None
    p.position shouldBe None
  }

  test("every position behaves the same") {
    for pos <- Position.values do
      val s = UiState.play(UiState.selectPosition(UiState(), Some(pos)))
      s.dropdownPosition shouldBe Some(pos)
      s.danceFrom shouldBe Some(pos)
      UiState.stop(s).staticView shouldBe Some(pos)
  }
