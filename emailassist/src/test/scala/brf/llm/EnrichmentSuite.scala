package se.brfparlan.emailassist.llm

import java.time.LocalDate

import se.brfparlan.emailassist.TestData.*
import se.brfparlan.emailassist.knowledge.{EmailSource, Fact}
import se.brfparlan.emailassist.model.*

class EnrichmentSuite extends munit.FunSuite:

  private val mail = email(1)
  private val source = Some(EmailSource(mail.messageId, Some(LocalDate.of(2026, 11, 2))))

  private def response(
      replies: List[ReplyDraft] = Nil,
      moves: List[MoveDraft] = Nil,
      newTopics: List[NewTopicDraft] = Nil,
      topicUpdates: List[TopicUpdateDraft] = Nil,
      newFacts: List[NewFactDraft] = Nil,
      factUpdates: List[FactUpdateDraft] = Nil,
      factRetirements: List[RetireDraft] = Nil
  ) = ProposalResponse(replies, moves, Nil, newTopics, topicUpdates, newFacts, factUpdates, factRetirements, "")

  test("mail actions get the email's ids and folder; knowledge actions get it as provenance") {
    val (labelled, errors) = Enrichment.toProposals(
      response(
        replies = List(ReplyDraft("Hej!", "Fråga")),
        moves = List(MoveDraft(s" $LaddningFolder ", markAsRead = true, "Laddning")),
        newFacts = List(NewFactDraft("laddning", "Laddning via Virta.", Some("2026-01-01"), Some(" "), "Mejlet"))
      ),
      mail
    )
    assertEquals(errors, Vector.empty)
    assertEquals(labelled, Vector(
      "replies[0]" -> DraftReply(mail.messageId, mail.uid, "INBOX", "Hej!", "Fråga"),
      "moves[0]" -> MoveToFolder(mail.messageId, mail.uid, "INBOX", LaddningFolder, "Laddning", markAsRead = true),
      "newFacts[0]" -> AddFact(id("laddning"), "Laddning via Virta.", Some(day("2026-01-01")), None, "Mejlet", source)
    ))
  }

  test("bad dates are labelled errors; a retirement without a date retires as of the email's day") {
    val (labelled, errors) = Enrichment.toProposals(
      response(
        newFacts = List(NewFactDraft("laddning", "X", Some("imorgon"), None, "r")),
        factRetirements = List(RetireDraft("f1", None, "Inaktuellt"))
      ),
      mail
    )
    assertEquals(errors, Vector("newFacts[0]: validSince 'imorgon' is not a date (expected yyyy-MM-dd)"))
    assertEquals(labelled.map(_._2), Vector(RetireFact("f1", day("2026-11-02"), "Inaktuellt", source)))
  }

  test("malformed topic ids are normalized consistently, blank optionals and empty parent lists mean unset") {
    val r = response(
      newTopics = List(NewTopicDraft("Avtal & Dokument", "Avtal", "Avtal och dokument", List("allmant"), Some(""), "Ny")),
      topicUpdates = List(TopicUpdateDraft("laddning", Some(""), Some("Ny beskrivning"), Some(Nil), None, "r")),
      newFacts = List(NewFactDraft("Avtal & Dokument", "Avtalen finns i Drive.", None, None, "r"))
    )
    val (valid, errors) = Enrichment.prepare(r, mail, kb, Folders)
    assertEquals(errors, Vector.empty)
    assertEquals(valid, Vector(
      AddTopic(id("avtal_dokument"), "Avtal", "Avtal och dokument", Seq(id("allmant")), None, "Ny", source),
      UpdateTopic(id("laddning"), None, Some("Ny beskrivning"), None, None, "r", source),
      AddFact(id("avtal_dokument"), "Avtalen finns i Drive.", None, None, "r", source)
    ))
  }

  test("prepare reports validation errors with the response field and index") {
    val r = response(
      moves = List(MoveDraft("Folders/Nope", markAsRead = false, "?")),
      factUpdates = List(FactUpdateDraft("f9", Some("x"), None, None, "r"))
    )
    val (valid, errors) = Enrichment.prepare(r, mail, kb, Folders)
    assertEquals(valid, Vector.empty)
    assertEquals(errors.map(_.takeWhile(_ != ':')), Vector("factUpdates[0]", "moves[0]"))
  }

end EnrichmentSuite
