package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The shoeprint colours per dancer and foot (FootprintColors). */
class FootprintColorsSpec extends AnyFunSuite with Matchers:
  import FootprintColors.*
  private def hueGap(a: Int, b: Int) = { val d = math.abs(hue(a) - hue(b)) % 360; math.min(d, 360 - d) }

  test("named colours by dancer and foot; the leader's right foot keeps the original blue") {
    FootprintColors.of(Dancer.Leader, Foot.Left) shouldBe LeaderLeft
    FootprintColors.of(Dancer.Leader, Foot.Right) shouldBe LeaderRight
    FootprintColors.of(Dancer.Follower, Foot.Left) shouldBe FollowerLeft
    FootprintColors.of(Dancer.Follower, Foot.Right) shouldBe FollowerRight
    LeaderRight shouldBe 0x3b7be0
    Set(LeaderLeft, LeaderRight, FollowerLeft, FollowerRight).size shouldBe 4
  }

  test("blue stays the leader's base, red the follower's; left leans green (teal), right lilac") {
    for c <- Seq(LeaderLeft, LeaderRight) do hue(c) should (be >= 180.0 and be <= 235.0)
    hue(LeaderLeft) should be < hue(LeaderRight) // towards green
    hue(FollowerLeft) should (be >= 345.0 or be <= 5.0) // a pure, strong red
    hue(FollowerRight) should (be >= 300.0 and be < 335.0) // purple / lilac red
    // the left leader blue is deeper (darker) than the right one
    val (r1, g1, b1) = rgb(LeaderLeft); val (r2, g2, b2) = rgb(LeaderRight)
    (r1 + g1 + b1) should be < (r2 + g2 + b2)
    // the left follower red is stronger: more red, less blue than the right one
    rgb(FollowerLeft)._1 should be > rgb(FollowerRight)._1
    rgb(FollowerLeft)._3 should be < rgb(FollowerRight)._3
  }

  test("left and right are clearly distinguishable, also faded over the parquet; leader and follower never mix up") {
    hueGap(LeaderLeft, LeaderRight) should be >= 20.0
    hueGap(FollowerLeft, FollowerRight) should be >= 25.0
    for o <- Seq(1.0, 0.5, 0.3, 0.2) do
      distance(blend(LeaderLeft, Parquet, o), blend(LeaderRight, Parquet, o)) should be > 70.0 * o
      distance(blend(FollowerLeft, Parquet, o), blend(FollowerRight, Parquet, o)) should be > 70.0 * o
    for l <- Seq(LeaderLeft, LeaderRight); f <- Seq(FollowerLeft, FollowerRight) do
      hueGap(l, f) should be >= 90.0
  }

  test("stance fill is a darker shade of the foot colour; the neon target colours are brighter, same family") {
    for d <- Dancer.values; f <- Foot.values do
      FootprintColors.brightness(FootprintColors.stance(d, f)) should be < FootprintColors.brightness(FootprintColors.of(d, f))
      hueGap(FootprintColors.stance(d, f), FootprintColors.of(d, f)) should be < 3.0
      FootprintColors.brightness(FootprintColors.neon(d, f)) shouldBe 1.0 +- 0.01
      hueGap(FootprintColors.neon(d, f), FootprintColors.of(d, f)) should be < 25.0
    Set(NeonLeaderLeft, NeonLeaderRight, NeonFollowerLeft, NeonFollowerRight).size shouldBe 4
    darken(0xffffff, 0.5) shouldBe 0x808080
  }

  test("colour helpers: hue, blend and distance") {
    hue(0xff0000) shouldBe 0.0
    hue(0x00ff00) shouldBe 120.0
    hue(0x0000ff) shouldBe 240.0
    blend(0xffffff, 0x000000, 0.5) shouldBe 0x808080
    blend(0x123456, 0xabcdef, 1.0) shouldBe 0x123456
    distance(0x000000, 0xffffff) shouldBe math.sqrt(3 * 255.0 * 255.0) +- 1e-9
  }
