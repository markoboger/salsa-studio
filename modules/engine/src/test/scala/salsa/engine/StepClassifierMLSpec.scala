package salsa.engine

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.OptionValues
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class StepClassifierMLSpec extends AnyFlatSpec with Matchers with OptionValues:

  private val sampleJson =
    """{
      |  "version": 1,
      |  "clipsCount": 4,
      |  "activeLearningCorrections": 2,
      |  "metrics": {
      |    "heuristic_baseline": { "step_vs_neutral_accuracy": 0.6295 },
      |    "sequence_model": {
      |      "step_vs_neutral_accuracy": 0.9732,
      |      "category_accuracy": 0.9420,
      |      "foot_accuracy": 0.9598,
      |      "direction_accuracy": 0.9062
      |    }
      |  },
      |  "predictions": [
      |    {"figure": "Crossbody Lead", "role": "Leader", "bar": 1, "count": 4, "category": "Pause", "foot": "None", "direction": "None", "confidence": 0.98},
      |    {"figure": "Crossbody Lead", "role": "Leader", "bar": 1, "count": 1, "category": "Step", "foot": "Left", "direction": "Forward", "confidence": 0.95},
      |    {"figure": "Crossbody Lead", "role": "Follower", "bar": 1, "count": 1, "category": "Step", "foot": "Right", "direction": "Backward", "confidence": 0.93}
      |  ]
      |}""".stripMargin

  "StepClassifierBundle.parseJson" should "parse metrics and separate Leader/Follower predictions" in:
    val bundle = StepClassifierBundle.parseJson(sampleJson)
    bundle.isEmpty shouldBe false
    val m = bundle.metrics.value
    m.heuristicStepNeutralAcc shouldBe 0.6295 +- 1e-4
    m.sequenceStepNeutralAcc shouldBe 0.9732 +- 1e-4
    m.accuracyPercent shouldBe 97
    m.activeLearningCorrections shouldBe 2
    m.clipsCount shouldBe 4

    val leaderPreds = bundle.forFigure("Crossbody Lead", Dancer.Leader)
    leaderPreds.keySet shouldBe Set((1, 1), (1, 4))
    leaderPreds((1, 4)).category shouldBe "Pause"
    leaderPreds((1, 4)).foot shouldBe None
    leaderPreds((1, 1)).foot shouldBe Some(Foot.Left)
    leaderPreds((1, 1)).direction shouldBe Some(LeaderboardDirection.Forward)

    val followerPreds = bundle.forFigure("Crossbody Lead", Dancer.Follower)
    followerPreds((1, 1)).foot shouldBe Some(Foot.Right)
    followerPreds((1, 1)).direction shouldBe Some(LeaderboardDirection.Backward)

  "LeaderboardTable.fromCaptured" should "use ML predictions as defaults while keeping manual edits authoritative" in:
    val bundle = StepClassifierBundle.parseJson(sampleJson)
    val ml     = bundle.forFigure("Crossbody Lead", Dancer.Leader)

    // Without user edits, ML sets count 4 to Pause / None and count 1 to Step / Left / Forward
    val tMl = LeaderboardTable.fromCaptured(
      figureName = "Crossbody Lead",
      totalCounts = 8,
      prints = Vector.empty,
      reviews = Vector.empty,
      dancer = Dancer.Leader,
      mlPredictions = ml
    )
    tMl.rows(0).category shouldBe "Step"
    tMl.rows(0).foot shouldBe Some(Foot.Left)
    tMl.rows(0).direction shouldBe Some(LeaderboardDirection.Forward)
    tMl.rows(3).category shouldBe "Pause"
    tMl.rows(3).foot shouldBe None

    // User edit overrides ML prediction
    val edits = LeaderboardEdits.Empty.set(
      "Crossbody Lead",
      LeaderboardRowKey(1, 1),
      LeaderboardRowEdit(category = Some("Turn"), direction = Some(Some(LeaderboardDirection.Left)))
    )
    val tEdited = LeaderboardTable.fromCaptured(
      figureName = "Crossbody Lead",
      totalCounts = 8,
      prints = Vector.empty,
      reviews = Vector.empty,
      edits = edits,
      dancer = Dancer.Leader,
      mlPredictions = ml
    )
    tEdited.rows(0).category shouldBe "Turn"
    tEdited.rows(0).direction shouldBe Some(LeaderboardDirection.Left)
    tEdited.rows(0).edited shouldBe true

  "ActiveLearning" should "collect Leader and Follower board corrections into valid JSON" in:
    val lEdits = LeaderboardEdits.Empty.set(
      "Crossbody Lead",
      LeaderboardRowKey(2, 5),
      LeaderboardRowEdit(
        category = Some("Turn"),
        foot = Some(Some(Foot.Right)),
        direction = Some(Some(LeaderboardDirection.Forward)),
        turn = Some(Some(45.0)),
        pivot = Some(Some(20.0))
      )
    )
    val fEdits = LeaderboardEdits.Empty.set(
      "Spot Turn",
      LeaderboardRowKey(2, 4),
      LeaderboardRowEdit(category = Some("Pause"), foot = Some(None))
    )
    val all = ActiveLearning.collectAll(lEdits, fEdits)
    all.size shouldBe 2
    val json = ActiveLearning.toJson(all)
    json should include("\"figure\":\"Crossbody Lead\"")
    json should include("\"role\":\"Leader\"")
    json should include("\"category\":\"Turn\"")
    json should include("\"figure\":\"Spot Turn\"")
    json should include("\"role\":\"Follower\"")
    json should include("\"foot\":\"None\"")
