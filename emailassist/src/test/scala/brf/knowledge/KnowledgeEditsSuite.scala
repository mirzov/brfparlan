package se.brfparlan.emailassist.knowledge

import java.time.LocalDate

import se.brfparlan.emailassist.TestData.*
import se.brfparlan.emailassist.model.*

class KnowledgeEditsSuite extends munit.FunSuite:

  private val source = Some(EmailSource("m1@example.se", Some(LocalDate.of(2026, 11, 2))))

  private def addTopic(name: String, parents: String*) =
    AddTopic(id(name), name.capitalize, s"Om $name", parents.map(id), None, "Behövs", source)

  private def applied(kb: KnowledgeBase, action: KnowledgeAction): KnowledgeBase =
    KnowledgeEdits(kb, action).fold(err => fail(err), identity)

  private def error(kb: KnowledgeBase, action: KnowledgeAction): String =
    KnowledgeEdits(kb, action).left.getOrElse(fail("expected a Left"))

  test("AddTopic appends a topic; duplicates, unknown parents and extra roots are rejected") {
    val updated = applied(kb, addTopic("gastlagenhet", "allmant").copy(mailFolder = Some("Folders/X")))
    val added = updated.topics.last
    assertEquals((added.id: String, added.parents, added.mailFolder), ("gastlagenhet", Seq(id("allmant")), Some("Folders/X")))
    assert(error(kb, addTopic("allmant", "parlan")).contains("topic 'allmant' already exists"))
    assert(error(kb, addTopic("ny", "okand")).contains("unknown parent 'okand'"))
    assert(error(kb, addTopic("ny")).contains("needs at least one parent"))
    assertEquals(applied(KnowledgeBase.empty, addTopic("rot")).topics.map(_.id), Seq(id("rot")))
  }

  test("UpdateTopic changes only the given fields and keeps the id") {
    val update = UpdateTopic(id("laddning"), Some("Laddning"), None, Some(Seq(id("tekniker"), id("allmant"))),
      Some("Folders/L"), "Bättre namn", source)
    val t = applied(kb, update).topics.find(_.id == id("laddning")).get
    assertEquals((t.name, t.description, t.parents, t.mailFolder),
      ("Laddning", "Laddstolpar och Virta", Seq(id("tekniker"), id("allmant")), Some("Folders/L")))
  }

  test("UpdateTopic rejects unknown topics, no-ops and cycles") {
    val noChange = UpdateTopic(id("laddning"), Some("Elbilsladdning"), None, None, None, "r", source)
    assert(error(kb, noChange).contains("does not change"))
    assert(error(kb, noChange.copy(topicId = id("okand"))).contains("unknown topic 'okand'"))
    val cycle = UpdateTopic(id("tekniker"), None, None, Some(Seq(id("laddning"))), None, "r", source)
    assert(error(kb, cycle).contains("cycle"))
    val noRoot = UpdateTopic(id("parlan"), None, None, Some(Seq(id("maklarinfo"))), None, "r", source)
    assert(error(kb, noRoot).contains("no root topic"))
  }

  test("AddFact assigns the next sequential id and the email as provenance") {
    val withGaps = kb.copy(facts = kb.facts :+ Fact("f7", id("allmant"), "x", None, None, None)
      :+ Fact("other", id("allmant"), "y", None, None, None))
    val add = AddFact(id("maklarinfo"), "  Mäklare får svar inom en vecka.  ", Some(day("2026-01-01")), None, "r", source)
    val fact = applied(withGaps, add).facts.last
    assertEquals(fact, Fact("f8", id("maklarinfo"), "Mäklare får svar inom en vecka.", Some(day("2026-01-01")), None, source))
    assertEquals(KnowledgeEdits.nextFactId(KnowledgeBase.empty), "f1")
  }

  test("AddFact rejects unknown topics, empty statements and inverted validity") {
    val add = AddFact(id("allmant"), "Något", None, None, "r", source)
    assert(error(kb, add.copy(topicId = id("okand"))).contains("unknown topic 'okand'"))
    assert(error(kb, add.copy(statement = "  ")).contains("must not be empty"))
    val inverted = add.copy(validSince = Some(day("2026-02-01")), validUntil = Some(day("2026-01-01")))
    assert(error(kb, inverted).contains("validUntil 2026-01-01 is before validSince 2026-02-01"))
  }

  test("UpdateFact rewrites in place and records the new provenance") {
    val update = UpdateFact("f1", Some("Laddning sker via Virta."), None, Some(day("2027-01-01")), "Rättelse", source)
    val updated = applied(kb, update)
    assertEquals(updated.facts.map(_.id), kb.facts.map(_.id))
    assertEquals(updated.facts.head,
      Fact("f1", id("laddning"), "Laddning sker via Virta.", None, Some(day("2027-01-01")), source))
    assert(error(kb, update.copy(factId = "f9")).contains("unknown fact 'f9'"))
    val same = UpdateFact("f1", Some(kb.facts.head.statement), None, None, "r", source)
    assert(error(kb, same).contains("does not change fact 'f1'"))
  }

  test("RetireFact sets validUntil and never deletes") {
    val retired = applied(kb, RetireFact("f2", day("2026-11-02"), "Inaktuellt", source))
    assertEquals(retired.facts.size, kb.facts.size)
    assertEquals(retired.facts.find(_.id == "f2").flatMap(_.validUntil), Some(day("2026-11-02")))
    val since = kb.copy(facts = Seq(kb.facts.head.copy(validSince = Some(day("2026-12-01")))))
    assert(error(since, RetireFact("f1", day("2026-11-02"), "r", source)).contains("is before validSince"))
  }

end KnowledgeEditsSuite
