package se.brfparlan.emailassist.knowledge

import io.circe.parser.decode
import io.circe.syntax.*

class TopicSuite extends munit.FunSuite:

  test("makeId turns names into ids that parseId accepts") {
    val cases = List(
      "Avtal & Dokument" -> "avtal_dokument",
      "Mäklarinformation" -> "maklarinformation",
      "  Tvåårsbesiktning  " -> "tvaarsbesiktning",
      "E-post / webb" -> "e_post_webb",
      "2-årsbesiktning" -> "t_2_arsbesiktning",
      "Ølstue" -> "olstue",
      "__x__" -> "x",
      "!!!" -> "topic",
      "allmant" -> "allmant"
    )
    cases.foreach { (name, expected) =>
      val made = Topic.makeId(name)
      assertEquals(made: String, expected, name)
      assertEquals(Topic.parseId(made), Some(made), name)
    }
  }

  test("parseId rejects ids that do not start with a letter or have other characters") {
    List("", "1abc", "_abc", "Abc", "a-b", "avtal_&_dokument", "ä").foreach { s =>
      assertEquals(Topic.parseId(s), None, s)
    }
    assertEquals(Topic.parseId("a1_b").map(identity[String]), Some("a1_b"))
  }

  test("mailFolder is optional in JSON and left out when absent") {
    val withFolder = Topic(Topic.makeId("laddning"), "Laddning", "Elbilar", Seq(Topic.makeId("parlan")), Some("Folders/X"))
    val without = Topic(Topic.makeId("allmant"), "Allmänt", "Info", Seq(Topic.makeId("parlan")))
    assertEquals(decode[Topic](withFolder.asJson.noSpaces).map(_.mailFolder), Right(Some("Folders/X")))
    assert(!without.asJson.noSpaces.contains("mailFolder"))
    assertEquals(
      decode[Topic]("""{"id":"allmant","name":"Allmänt","description":"Info","parents":["parlan"]}""").map(_.mailFolder),
      Right(None)
    )
  }

end TopicSuite
