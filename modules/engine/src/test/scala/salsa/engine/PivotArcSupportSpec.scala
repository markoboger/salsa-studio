package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class PivotArcSupportSpec extends AnyFunSuite with Matchers:
  private def print(foot: Foot, beat: Int, c: Vec2): Footprint =
    Footprint(Dancer.Leader, foot, Vector(beat % 8 + 1), Vector(beat), c, 0.0, FootContact.Whole, FootprintStatus.Planned, Vector.empty)

  test("Bar 2 Count 1: the arc sits on the standing Right foot from bar 1 (startSole at beat 7), never on the future Right@9") {
    val left8  = print(Foot.Left, 8, Vec2(0.15, 0.0))
    val right9 = print(Foot.Right, 9, Vec2(-0.15, 0.6))
    val prints = Vector(left8, right9)
    val edits = LeaderboardEdits.Empty.set("Fig", LeaderboardRowKey(2, 1), LeaderboardRowEdit(pivot = Some(Some(45.0))))
    val table = LeaderboardTable.fromCaptured("Fig", 16, prints, Vector.empty, edits = edits, activeBeat = Some(8), dancer = Dancer.Leader)
    val row = table.rows.find(table.isActive).get
    row.beat shouldBe 8
    row.foot shouldBe Some(Foot.Left)
    val standing = SoleMark(Vec2(-0.12, -0.05), 0.2)
    val sole: (Dancer, Foot, Int) => Option[SoleMark] =
      (d, f, k) => if d == Dancer.Leader && f == Foot.Right && k == 7 then Some(standing) else None
    val arcs = PivotArc.activeArcs(Seq(table), prints, sole)
    arcs.size shouldBe 1
    val arc = arcs.head
    arc.foot shouldBe Foot.Right
    val expected = standing.center + ShoeOutline.ballCenterLocal(Dancer.Leader, Foot.Right).rotated(standing.yaw)
    (arc.center - expected).length should be < 1e-9
    (arc.center - right9.ballCenter).length should be > 0.3
    val out = PivotArc.applyToFootprints(prints, arcs.map(_.copy(progress = 1.0)))
    out shouldBe prints // Right@9 (a future footprint) is never rotated
  }

  test("Pause Count 4: the arc sits on Foot 3 (beat 2), the latest footprint danced so far") {
    val l0 = print(Foot.Left, 0, Vec2(0.15, 0.2))
    val r1 = print(Foot.Right, 1, Vec2(-0.15, 0.0))
    val l2 = print(Foot.Left, 2, Vec2(0.15, -0.1))
    val r5 = print(Foot.Right, 5, Vec2(-0.15, 0.5))
    val prints = Vector(l0, r1, l2, r5)
    val edits = LeaderboardEdits.Empty.set("Fig", LeaderboardRowKey(1, 4), LeaderboardRowEdit(pivot = Some(Some(-90.0))))
    val table = LeaderboardTable.fromCaptured("Fig", 8, prints, Vector.empty, edits = edits, activeBeat = Some(3), dancer = Dancer.Leader)
    val row = table.rows.find(table.isActive).get
    row.beat shouldBe 3
    row.foot shouldBe None
    val arcs = PivotArc.activeArcs(Seq(table), prints)
    arcs.size shouldBe 1
    arcs.head.foot shouldBe Foot.Left
    (arcs.head.center - l2.ballCenter).length should be < 1e-9
    val out = PivotArc.applyToFootprints(prints, arcs.map(_.copy(progress = 1.0)))
    out(2).yaw should not be l2.yaw
    out(0) shouldBe l0
  }

  test("latestPast ignores future footprints") {
    val a = print(Foot.Right, 1, Vec2(0, 0)); val b = print(Foot.Right, 9, Vec2(0, 1))
    PivotArc.latestPast(Vector(a, b), 8) shouldBe Some(a)
    PivotArc.latestPast(Vector(b), 8) shouldBe None
  }
