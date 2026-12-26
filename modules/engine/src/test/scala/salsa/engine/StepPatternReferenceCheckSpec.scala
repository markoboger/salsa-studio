package salsa.engine
import org.scalatest.funsuite.AnyFunSuite
import salsa.dsl.Dancer
class StepPatternReferenceCheckSpec extends AnyFunSuite:
  test("Library of Dance reference takes: recognized bars agree with the known Basic Step bars") {
    val bundle = StepClassifierBundle.parseJson(scalajs.js.Dynamic.global.require("fs").readFileSync("web/public/mocap/step_classifier_predictions.json", "UTF-8").asInstanceOf[String])
    for fig <- Vector("BasicStep", "Crossbody Lead", "Spot Turn", "Inside Turn", "She Goes, He Goes, She Goes", "Behind-the-Back Hand Change, Spot Turn") do
      for d <- Vector(Dancer.Leader, Dancer.Follower) do
        val preds = bundle.forFigure(fig, d)
        val counts = preds.keys.map((b, c) => (b - 1) * 8 + c).max
        val t = LeaderboardTable.fromCaptured(fig, counts, Vector.empty, Vector.empty, dancer = d, mlPredictions = preds)
        val rec = t.bars.map { b =>
          val m = StepPatternLibrary.recognize(t.rows.filter(_.bar == b), d)
          f"${m.name}(${m.score}%.2f vs ${m.runnerUp.map(x => f"${x._1} ${x._2}%.2f").getOrElse("")})"
        }
        if fig == "BasicStep" then rec.foreach(x => assert(x.startsWith("Basic Step"), s"$fig / $d: $x"))
        if fig == "Crossbody Lead" && d == Dancer.Leader then assert(rec(1).startsWith("Crossbody Lead"))
        if fig == "Spot Turn" && d == Dancer.Follower then assert(rec(1).startsWith("Spot Turn"))
        if fig == "Inside Turn" && d == Dancer.Leader then { assert(rec(1).startsWith("Inside Turn")); assert(rec(3).startsWith("Inside Turn")) }
        info(s"REF $fig / $d: shown=${t.bars.map(t.moveOf).mkString(" | ")}  recognized=${rec.mkString(" | ")}")
  }
