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

  "StepClassifierBundle.parseJson (v2 with pivot)" should "parse pivot predictions and pivot_accuracy" in:
    val v2Json =
      """{
        |  "version": 2,
        |  "clipsCount": 4,
        |  "activeLearningCorrections": 1,
        |  "metrics": {
        |    "heuristic_baseline": { "step_vs_neutral_accuracy": 0.6295, "pivot_accuracy": 0.9464 },
        |    "sequence_model": {
        |      "step_vs_neutral_accuracy": 0.9911,
        |      "category_accuracy": 0.9688,
        |      "foot_accuracy": 0.9732,
        |      "direction_accuracy": 0.9688,
        |      "pivot_accuracy": 0.9196
        |    }
        |  },
        |  "predictions": [
        |    {"figure": "Spot Turn", "role": "Follower", "bar": 2, "count": 5, "category": "Step", "foot": "Left", "direction": "Forward", "pivot": -180.0, "confidence": 0.96}
        |  ]
        |}""".stripMargin
    val bundle = StepClassifierBundle.parseJson(v2Json)
    bundle.metrics.value.sequencePivotAcc shouldBe 0.9196 +- 1e-4
    val fp = bundle.forFigure("Spot Turn", Dancer.Follower)
    fp((2, 5)).pivot shouldBe Some(-180.0)

    val tMl = LeaderboardTable.fromCaptured(
      figureName = "Spot Turn",
      totalCounts = 16,
      prints = Vector.empty,
      reviews = Vector.empty,
      dancer = Dancer.Follower,
      mlPredictions = fp
    )
    tMl.rows(12).pivot shouldBe Some(-180.0)

    // Manual pivot edit overrides ML pivot prediction
    val edits = LeaderboardEdits.Empty.set("Spot Turn", LeaderboardRowKey(2, 5), LeaderboardRowEdit(pivot = Some(Some(-360.0))))
    val tEdited = LeaderboardTable.fromCaptured(
      figureName = "Spot Turn",
      totalCounts = 16,
      prints = Vector.empty,
      reviews = Vector.empty,
      edits = edits,
      dancer = Dancer.Follower,
      mlPredictions = fp
    )
    tEdited.rows(12).pivot shouldBe Some(-360.0)

  "Captured footprint & pivot editing" should "use distinct keys across bars, persist pivotDeg in FootprintEditCodec, and unify with board edits for ActiveLearning" in:
    val bar1 = MotionFootprints.captured("Crossbody Lead", 1.0, (_, _, k) => SoleMark(Vec2(0, 0.2 * k), 0.0))
    val bar2 = MotionFootprints.captured("Crossbody Lead", 9.0, (_, _, k) => SoleMark(Vec2(0, 0.2 * k), 0.0))
    val k1 = bar1.head.keys.head
    val k2 = bar2.head.keys.head
    k1.cycleBeat should not be k2.cycleBeat

    val fpEdits = FootprintEdits.Empty
      .moveBy(Seq(k2), Vec2(0.0, 0.14), dancerYaw = 0.0)
      .rotateBy(Seq(k2), math.toRadians(30.0))
      .withPivot(Seq(k2), Some(-180.0))
    fpEdits.pivotOf(Seq(k2)) shouldBe Some(-180.0)

    // Codec round-trip preserves pivotDeg
    val encoded = FootprintEditCodec.encode("Crossbody Lead", fpEdits)
    encoded should include("\"pivotDeg\":-180")
    val (fig, decoded) = FootprintEditCodec.decode(encoded).toOption.value
    fig shouldBe "Crossbody Lead"
    decoded.pivotOf(Seq(k2)) shouldBe Some(-180.0)

    // Placed captured footprint moves and rotates
    val placed = fpEdits.placed(bar2.head)
    (placed.center - bar2.head.center).z shouldBe 0.14 +- 1e-6
    placed.yaw shouldBe math.toRadians(30.0) +- 1e-6
    placed.edited shouldBe true

    // Unified ActiveLearning merges board edit + footprint/pivot edit
    val barNum   = k2.cycleBeat / 8 + 1
    val countNum = Math.floorMod(k2.cycleBeat, 8) + 1
    val lBoard = LeaderboardEdits.Empty.set("Crossbody Lead", LeaderboardRowKey(barNum, countNum), LeaderboardRowEdit(category = Some("Step")))
    val unified = ActiveLearning.collectUnified(lBoard, LeaderboardEdits.Empty, fpEdits)
    unified.size shouldBe 1
    unified.head.source shouldBe "unified"
    unified.head.pivot shouldBe Some(Some(-180.0))
    unified.head.footprintEdit shouldBe defined
    val json = ActiveLearning.toJson(unified)
    json should include("\"source\":\"unified\"")
    json should include("\"footprintEdit\":")
    json should include("\"pivotDeg\":-180.00")

  "StepClassifierBundle.parseJson (with handHold and handLevel)" should "parse handHold and handLevel predictions" in {
    val json =
      """{
        |  "version": 2,
        |  "predictions": [
        |    {"figure": "Inside Turn", "role": "Leader", "bar": 1, "count": 1, "category": "Step", "foot": "Left", "direction": "Forward", "pivot": 0.0, "confidence": 0.99, "handHold": "BothHands", "handLevel": "SolarPlexus"},
        |    {"figure": "Inside Turn", "role": "Leader", "bar": 1, "count": 2, "category": "Rock", "foot": "Right", "direction": "None", "pivot": 0.0, "confidence": 0.98, "handHold": "BothHands", "handLevel": "Halo"}
        |  ]
        |}""".stripMargin
    val bundle = StepClassifierBundle.parseJson(json)
    val m = bundle.forFigure("Inside Turn", Dancer.Leader)
    m((1, 1)).handHold shouldBe Some(HandHold.BothHands)
    m((1, 1)).handLevel shouldBe Some(HandPlane.SolarPlexus)
    m((1, 2)).handLevel shouldBe Some(HandPlane.Halo)
  }

