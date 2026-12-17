package salsa.mocap

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.engine.Tempo
import salsa.figures.{CapturedFigures, Figures}

class SpikeSettingsSpec extends AnyFunSuite with Matchers:
  private val basic = CapturedFigures.basicStepCapture

  test("without a query the first captured figure plays at the dancers' own tempo") {
    val s = SpikeSettings.fromQuery("")
    s.captured shouldBe basic
    s.bpm shouldBe basic.binding.sourceBpm
    s.heldCount shouldBe None
  }

  test("figure, bpm and count are read from the query") {
    val s = SpikeSettings.fromQuery("?figure=" + Figures.basicStep.name + "&bpm=150&count=5")
    s.captured shouldBe basic
    s.bpm shouldBe 150.0
    s.heldCount shouldBe Some(5.0)
  }

  test("bpm is clamped to the studio range and invalid counts are ignored") {
    SpikeSettings.fromQuery("?bpm=999").bpm shouldBe Tempo.Max
    SpikeSettings.fromQuery("?count=0").heldCount shouldBe None
    SpikeSettings.fromQuery("?count=42").heldCount shouldBe None
    SpikeSettings.fromQuery("?bpm=fast").bpm shouldBe basic.binding.sourceBpm
  }

  test("an unknown figure falls back to the first captured figure") {
    SpikeSettings.fromQuery("?figure=Unknown").captured shouldBe basic
  }

  test("query values are URL-decoded") {
    SpikeSettings.parseQuery("?figure=Basic%20Step&silent=1") shouldBe Map("figure" -> "Basic Step", "silent" -> "1")
  }

  test("the dancers' animations are picked in leader, follower order") {
    SpikeSettings.dancerAnimations(basic, Seq("FollowerCapture", "Other", "LeaderCapture")) shouldBe Seq("LeaderCapture", "FollowerCapture")
    SpikeSettings.dancerAnimations(basic, Seq("LeaderCapture")) shouldBe Seq("LeaderCapture")
  }
