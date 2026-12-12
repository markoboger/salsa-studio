package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Regression proof for the follower track (Segment.followerFrom): figures WITHOUT a follower track compile to exactly the
  * timelines they compiled to before the feature existed. The digests below were recorded from the compiler BEFORE it
  * learned the follower track (every feet frame of every figure x position x timing: placements, both feet, weight,
  * step, both dancers); a changed digest means an existing figure's timeline changed.
  */
class TimelineRegressionSpec extends AnyFunSuite with Matchers:
  private val recorded: Map[String, String] = Map(
    "BasicStep|Closed|On1" -> "-680805970",
    "BasicStep|Closed|On2" -> "833042929",
    "BasicStep|HalfOpen|On1" -> "-52530344",
    "BasicStep|HalfOpen|On2" -> "4589316",
    "BasicStep|Open|On1" -> "-1055394850",
    "BasicStep|Open|On2" -> "-1194415288",
    "BasicStep|Cuddle|On1" -> "509544620",
    "BasicStep|Cuddle|On2" -> "266627024",
    "BasicStep|Sweetheart|On1" -> "-1404890945",
    "BasicStep|Sweetheart|On2" -> "660953298",
    "BasicStep|ShadowFollower|On1" -> "1797266021",
    "BasicStep|ShadowFollower|On2" -> "1956905323",
    "BasicStep|ShadowLeader|On1" -> "143146305",
    "BasicStep|ShadowLeader|On2" -> "1570451813",
    "BasicStep|SieteFollower|On1" -> "1098533958",
    "BasicStep|SieteFollower|On2" -> "-1951034230",
    "BasicStep|FalseSieteFollower|On1" -> "1503622252",
    "BasicStep|FalseSieteFollower|On2" -> "47923799",
    "BasicStep|SieteLeader|On1" -> "375236108",
    "BasicStep|SieteLeader|On2" -> "1180774916",
    "BasicStep|FalseSieteLeader|On1" -> "1719224681",
    "BasicStep|FalseSieteLeader|On2" -> "1272714084",
    "Koordination|Closed|On1" -> "-1982854627",
    "Koordination|Closed|On2" -> "-94787935",
    "Koordination|HalfOpen|On1" -> "648544035",
    "Koordination|HalfOpen|On2" -> "-1616288268",
    "Koordination|Open|On1" -> "-655829133",
    "Koordination|Open|On2" -> "-482344659",
    "Koordination|Cuddle|On1" -> "-704778796",
    "Koordination|Cuddle|On2" -> "1041525348",
    "Koordination|Sweetheart|On1" -> "-52058966",
    "Koordination|Sweetheart|On2" -> "1751172893",
    "Koordination|ShadowFollower|On1" -> "1813893322",
    "Koordination|ShadowFollower|On2" -> "-1423878107",
    "Koordination|ShadowLeader|On1" -> "1632914275",
    "Koordination|ShadowLeader|On2" -> "-918548853",
    "Koordination|SieteFollower|On1" -> "-1478651171",
    "Koordination|SieteFollower|On2" -> "-1057863608",
    "Koordination|FalseSieteFollower|On1" -> "-2109715769",
    "Koordination|FalseSieteFollower|On2" -> "-562078052",
    "Koordination|SieteLeader|On1" -> "343065891",
    "Koordination|SieteLeader|On2" -> "1514323060",
    "Koordination|FalseSieteLeader|On1" -> "-361629559",
    "Koordination|FalseSieteLeader|On2" -> "447435340",
    "breaks|Closed|On1" -> "-1626636747",
    "breaks|Closed|On2" -> "1069824576",
    "breaks|HalfOpen|On1" -> "2008069893",
    "breaks|HalfOpen|On2" -> "-216744363",
    "breaks|Open|On1" -> "1277838514",
    "breaks|Open|On2" -> "-2011348922",
    "breaks|Cuddle|On1" -> "1060648870",
    "breaks|Cuddle|On2" -> "659329677",
    "breaks|Sweetheart|On1" -> "95629652",
    "breaks|Sweetheart|On2" -> "-807979074",
    "breaks|ShadowFollower|On1" -> "-1543066720",
    "breaks|ShadowFollower|On2" -> "-1011449432",
    "breaks|ShadowLeader|On1" -> "1339011758",
    "breaks|ShadowLeader|On2" -> "1310840733",
    "breaks|SieteFollower|On1" -> "-17215982",
    "breaks|SieteFollower|On2" -> "188063212",
    "breaks|FalseSieteFollower|On1" -> "-1220022656",
    "breaks|FalseSieteFollower|On2" -> "-1061495121",
    "breaks|SieteLeader|On1" -> "-1128171840",
    "breaks|SieteLeader|On2" -> "868785493",
    "breaks|FalseSieteLeader|On1" -> "-1937239735",
    "breaks|FalseSieteLeader|On2" -> "1336157446",
    "mixed|Closed|On1" -> "2016764951",
    "mixed|Closed|On2" -> "-257458442",
    "mixed|HalfOpen|On1" -> "1213196378",
    "mixed|HalfOpen|On2" -> "-1387877916",
    "mixed|Open|On1" -> "1188910944",
    "mixed|Open|On2" -> "-750420617",
    "mixed|Cuddle|On1" -> "-1920592095",
    "mixed|Cuddle|On2" -> "-596597602",
    "mixed|Sweetheart|On1" -> "-1284198994",
    "mixed|Sweetheart|On2" -> "1134385392",
    "mixed|ShadowFollower|On1" -> "1215832082",
    "mixed|ShadowFollower|On2" -> "-512168426",
    "mixed|ShadowLeader|On1" -> "-1869190285",
    "mixed|ShadowLeader|On2" -> "1057894970",
    "mixed|SieteFollower|On1" -> "-916812209",
    "mixed|SieteFollower|On2" -> "1096312719",
    "mixed|FalseSieteFollower|On1" -> "4337560",
    "mixed|FalseSieteFollower|On2" -> "1404073143",
    "mixed|SieteLeader|On1" -> "-1998267862",
    "mixed|SieteLeader|On2" -> "2048529340",
    "mixed|FalseSieteLeader|On1" -> "986644195",
    "mixed|FalseSieteLeader|On2" -> "1733529770",
    "two bars|Closed|On1" -> "1447875867",
    "two bars|Closed|On2" -> "-760145634",
    "two bars|HalfOpen|On1" -> "-927656512",
    "two bars|HalfOpen|On2" -> "-1333424923",
    "two bars|Open|On1" -> "-320342657",
    "two bars|Open|On2" -> "-301044563",
    "two bars|Cuddle|On1" -> "-82696488",
    "two bars|Cuddle|On2" -> "-1491435706",
    "two bars|Sweetheart|On1" -> "-1084464888",
    "two bars|Sweetheart|On2" -> "-1945705222",
    "two bars|ShadowFollower|On1" -> "-4804710",
    "two bars|ShadowFollower|On2" -> "-1637977082",
    "two bars|ShadowLeader|On1" -> "1019723602",
    "two bars|ShadowLeader|On2" -> "-1015472109",
    "two bars|SieteFollower|On1" -> "-1186680511",
    "two bars|SieteFollower|On2" -> "1003934949",
    "two bars|FalseSieteFollower|On1" -> "1659122299",
    "two bars|FalseSieteFollower|On2" -> "1213994434",
    "two bars|SieteLeader|On1" -> "-418829299",
    "two bars|SieteLeader|On2" -> "-1105110933",
    "two bars|FalseSieteLeader|On1" -> "-1522951064",
    "two bars|FalseSieteLeader|On2" -> "-99624424",
    "repeated|Closed|On1" -> "1158347549",
    "repeated|Closed|On2" -> "-202080627",
    "repeated|HalfOpen|On1" -> "-1787023189",
    "repeated|HalfOpen|On2" -> "-546829756",
    "repeated|Open|On1" -> "-96201270",
    "repeated|Open|On2" -> "-2105619457",
    "repeated|Cuddle|On1" -> "381479408",
    "repeated|Cuddle|On2" -> "522929275",
    "repeated|Sweetheart|On1" -> "629985382",
    "repeated|Sweetheart|On2" -> "1065578982",
    "repeated|ShadowFollower|On1" -> "-2124147897",
    "repeated|ShadowFollower|On2" -> "637748",
    "repeated|ShadowLeader|On1" -> "-22248812",
    "repeated|ShadowLeader|On2" -> "663611012",
    "repeated|SieteFollower|On1" -> "605242187",
    "repeated|SieteFollower|On2" -> "-123539948",
    "repeated|FalseSieteFollower|On1" -> "-748905508",
    "repeated|FalseSieteFollower|On2" -> "496867436",
    "repeated|SieteLeader|On1" -> "1538204315",
    "repeated|SieteLeader|On2" -> "1566655879",
    "repeated|FalseSieteLeader|On1" -> "1561469339",
    "repeated|FalseSieteLeader|On2" -> "1946096586"
  )

  test("the recorded table covers every legacy figure in every position and timing") {
    recorded.size shouldBe TimelineDigest.legacyFigures.size * Position.values.length * Timing.values.length
  }

  test("every legacy figure compiles to the byte-identical timeline it had before the follower track existed") {
    TimelineDigest.lines.foreach { line =>
      val i = line.lastIndexOf(' ')
      val key = line.substring(0, i).split(' ').toList
      // key: name (may contain spaces), position, timing
      val timing = key.last; val position = key(key.size - 2); val name = key.dropRight(2).mkString(" ")
      withClue(line + ": ") { recorded(name + "|" + position + "|" + timing) shouldBe line.substring(i + 1) }
    }
  }

  test("an explicit follower track equal to the leader's slots changes nothing (she answers the leader's slot either way)") {
    for (n, f) <- TimelineDigest.legacyFigures if f.segments.size == 1; p <- Position.values; t <- Timing.values do
      val explicit = f.followerDances(f.slots.map(_._2)*)
      withClue(s"$n $p $t: ") {
        Timeline.compile(explicit.startingFrom(p), t).map(TimelineDigest.feet) shouldBe Timeline.compile(f.startingFrom(p), t).map(TimelineDigest.feet)
      }
  }
