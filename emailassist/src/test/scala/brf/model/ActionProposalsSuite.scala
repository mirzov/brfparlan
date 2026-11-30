package se.brfparlan.emailassist.model

import java.time.LocalDate

import io.circe.parser.{decode, parse}
import io.circe.syntax.*

import se.brfparlan.emailassist.TestData.*
import se.brfparlan.emailassist.knowledge.EmailSource

class ActionProposalsSuite extends munit.FunSuite:

  private val source = Some(EmailSource("m1@example.se", Some(LocalDate.of(2026, 11, 2))))

  private val all: List[ActionProposal] = List(
    MoveToFolder("<abc@proton.me>", 123L, "INBOX", "Ekonomi/Fakturor", "Invoice from Fastighetsservice", markAsRead = false),
    DraftReply("<abc@proton.me>", 223L, "INBOX", "Hej! Tack för ert meddelande.", "Question"),
    DeleteMessage("<spam@x>", 5L, "INBOX", "Spam"),
    AddTopic(id("laddning"), "Laddning", "Elbilar", Seq(id("tekniker")), Some(LaddningFolder), "Ny mapp", source),
    UpdateTopic(id("allmant"), None, Some("Ny beskrivning"), None, None, "Tydligare", source),
    AddFact(id("laddning"), "Laddning via Virta.", Some(day("2026-01-01")), None, "Från mejlet", source),
    UpdateFact("f1", None, None, Some(day("2027-01-01")), "Tidsbegränsad", None),
    RetireFact("f2", day("2026-11-02"), "Inaktuellt", source)
  )

  test("every kind of proposal round-trips through JSON") {
    all.foreach(p => assertEquals(decode[ActionProposal](p.asJson.noSpaces), Right(p)))
  }

  test("proposals are flat objects with a $type field and no nulls") {
    val json = (all(4): ActionProposal).asJson
    assertEquals(json.hcursor.get[String]("$type"), Right("UpdateTopic"))
    assertEquals(json.hcursor.get[String]("description"), Right("Ny beskrivning"))
    assert(!json.noSpaces.contains("null"), json.noSpaces)
    assert(!json.hcursor.keys.exists(_.exists(_ == "UpdateTopic")))
  }

  test("legacy pending_actions.json entries are readable") {
    val legacy =
      """[{
        |  "$type": "MoveToFolder",
        |  "messageId": "<ZR6PR01MB96526637D9FFFDDD3EC7F3AE88EA6D2@ZR6PR01MB965266.eurprd01.prod.exchangelabs.com>",
        |  "uid": 1805,
        |  "sourceFolder": "INBOX",
        |  "destinationFolder": "Folders/BrfPärlan/Tekniker/Tvåårsbesiktning",
        |  "reason": "OBOS svarar boende om en E-anmärkning.",
        |  "markAsRead": false
        |}]""".stripMargin
    assertEquals(
      decode[Vector[ActionProposal]](legacy),
      Right(Vector(MoveToFolder(
        "<ZR6PR01MB96526637D9FFFDDD3EC7F3AE88EA6D2@ZR6PR01MB965266.eurprd01.prod.exchangelabs.com>",
        1805L,
        "INBOX",
        "Folders/BrfPärlan/Tekniker/Tvåårsbesiktning",
        "OBOS svarar boende om en E-anmärkning.",
        markAsRead = false
      )))
    )
  }

  test("missing optional fields decode as None") {
    val json = """{"$type":"AddTopic","id":"ny","name":"Ny","description":"D","parents":["parlan"],"reason":"r"}"""
    assertEquals(decode[ActionProposal](json),
      Right(AddTopic(id("ny"), "Ny", "D", Seq(id("parlan")), None, "r", None)))
    assert(decode[ActionProposal]("""{"$type":"AddTopic","id":"Bad Id","name":"N","description":"D","parents":[],"reason":"r"}""").isLeft)
  }

  test("review order: topics, facts, drafts, then moves and deletes") {
    val shuffled = List(all(0), all(5), all(1), all(3), all(2), all(7), all(4))
    assertEquals(shuffled.sortBy(ActionProposal.reviewRank).map(_.getClass.getSimpleName),
      List("AddTopic", "UpdateTopic", "AddFact", "RetireFact", "DraftReply", "MoveToFolder", "DeleteMessage"))
  }

end ActionProposalsSuite
