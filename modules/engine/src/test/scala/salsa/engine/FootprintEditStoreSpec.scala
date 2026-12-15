package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The stored footprint edit format (FootprintEditCodec, versioned JSON) and the stores (FootprintEditStore). */
class FootprintEditStoreSpec extends AnyFunSuite with Matchers:
  private val k1 = FootprintKey("BasicStep", Timing.On1, Dancer.Leader, 0)
  private val k2 = FootprintKey("BasicStep", Timing.On2, Dancer.Follower, 4, "LadyRightTurn")
  private val k3 = FootprintKey("Guapea", Timing.On1, Dancer.Leader, 2)
  private val edits = FootprintEdits(Map(
    k1 -> FootprintEdit(Vec2(0.05, -0.02), 0.3, Some(FootContact.Ball)),
    k2 -> FootprintEdit(Vec2(0, 0.1), -1.2, None),
    k3 -> FootprintEdit(contact = Some(FootContact.Toe))))

  test("encode / decode round trip of one figure's edits (position, rotation, contact), other figures left out") {
    val text = FootprintEditCodec.encode("BasicStep", edits)
    FootprintEditCodec.decode(text) shouldBe Right(("BasicStep", edits.forFigure("BasicStep")))
    text should not include "Guapea"
  }

  test("the payload is versioned, names its format and says the offsets are dancer-local") {
    val text = FootprintEditCodec.encode("BasicStep", edits)
    val json = Json.parse(text).toOption.get
    json.field("version").flatMap(_.num) shouldBe Some(1.0)
    json.field("format").flatMap(_.str) shouldBe Some("salsa-studio/footprint-edits")
    json.field("offsets").flatMap(_.str) shouldBe Some("dancer-local")
    json.field("edits").flatMap(_.arr).map(_.size) shouldBe Some(2)
    text should include ("\"contact\":\"Ball\"")
    text should include ("\"variant\":\"LadyRightTurn\"")
  }

  test("other versions, other formats and broken text are refused") {
    val ok = FootprintEditCodec.encode("BasicStep", edits)
    FootprintEditCodec.decode(ok.replace("\"version\":1", "\"version\":2")).isLeft shouldBe true
    FootprintEditCodec.decode(ok.replace("salsa-studio/footprint-edits", "other")).isLeft shouldBe true
    FootprintEditCodec.decode(ok.replace("dancer-local", "world")).isLeft shouldBe true
    FootprintEditCodec.decode(ok.dropRight(3)).isLeft shouldBe true
    FootprintEditCodec.decode("").isLeft shouldBe true
  }

  test("single edits with unknown values are skipped, the rest is kept") {
    val ok  = FootprintEditCodec.encode("BasicStep", edits)
    val bad = ok.replace("\"dancer\":\"Follower\"", "\"dancer\":\"Nobody\"")
    FootprintEditCodec.decode(bad).map(_._2.byKey.keySet) shouldBe Right(Set(k1))
  }

  test("the JSON reader handles nesting, escapes, numbers and literals") {
    Json.parse("""{"a":[1,-2.5,3e2,true,false,null],"b":"x\"y\\z\n\u00e9"}""") shouldBe Right(Json.Obj(Vector(
      "a" -> Json.Arr(Vector(Json.Num(1), Json.Num(-2.5), Json.Num(300), Json.Bool(true), Json.Bool(false), Json.Null)),
      "b" -> Json.Str("x\"y\\z\n\u00e9"))))
    Json.parse(Json.Str("a\"b\\c\u0001").render) shouldBe Right(Json.Str("a\"b\\c\u0001"))
    Json.parse("[1,]").isLeft shouldBe true
    Json.parse("{} x").isLeft shouldBe true
  }

  test("a store saves per figure under a versioned key, loads it back, and clear removes the entry") {
    val s = InMemoryFootprintEditStore()
    s.save("BasicStep", edits)
    s.entries.keySet shouldBe Set("salsa-studio:footprint-edits:v1:BasicStep")
    s.load("BasicStep") shouldBe edits.forFigure("BasicStep")
    s.load("Guapea") shouldBe FootprintEdits.Empty
    s.save("Guapea", edits)
    s.loadAll(Seq("BasicStep", "Guapea", "Cucaracha")) shouldBe edits
    s.clear("BasicStep")
    s.load("BasicStep") shouldBe FootprintEdits.Empty
    s.loadAll(Seq("BasicStep", "Guapea")) shouldBe edits.forFigure("Guapea")
  }

  test("saving no edits clears the entry; a broken or foreign entry loads as empty") {
    val s = InMemoryFootprintEditStore()
    s.save("BasicStep", edits)
    s.save("BasicStep", FootprintEdits.Empty)
    s.entries shouldBe empty
    s.entries(FootprintEditStore.key("BasicStep")) = "{broken"
    s.load("BasicStep") shouldBe FootprintEdits.Empty
    s.entries(FootprintEditStore.key("BasicStep")) = FootprintEditCodec.encode("Guapea", edits)
    s.load("BasicStep") shouldBe FootprintEdits.Empty
  }
