package se.brfparlan.emailassist.knowledge

import java.time.LocalDate

import se.brfparlan.emailassist.TestData.*

class ContextSelectionSuite extends munit.FunSuite:

  // laddning has two parents, so its ancestors come through both.
  private val dag = kb.copy(topics = kb.topics.map(t =>
    if t.id == id("laddning") then Topic(t.id, t.name, t.description, Seq(id("tekniker"), id("allmant"))) else t
  ))

  private val emailDay = LocalDate.of(2026, 11, 2)

  test("ancestors follow every parent transitively and keep knowledge base order") {
    assertEquals(ContextSelection.withAncestors(dag, Seq(id("laddning"))).map(_.id: String),
      Seq("parlan", "allmant", "tekniker", "laddning"))
    assertEquals(ContextSelection.withAncestors(dag, Seq(id("maklarinfo"), id("okand"))).map(_.id: String),
      Seq("parlan", "allmant", "maklarinfo"))
  }

  test("facts of the selected topics and ancestors, without those expired before the email") {
    val facts = dag.facts ++ Seq(
      Fact("f3", id("parlan"), "Gammal regel", None, Some(day("2026-11-01")), None),
      Fact("f4", id("parlan"), "Gäller till och med idag", None, Some(day("2026-11-02")), None),
      Fact("f5", id("tekniker"), "Framtida regel", Some(day("2027-01-01")), None, None),
      Fact("f6", id("maklarinfo"), "Annat ämne", None, None, None)
    )
    val ctx = ContextSelection.select(dag.copy(facts = facts), Seq(id("laddning")), emailDay)
    assertEquals(ctx.selected.map(_.id: String), Seq("laddning"))
    assertEquals(ctx.facts.map(_.id), Seq("f1", "f2", "f4", "f5"))
  }

  test("general rules on the root reach emails for which no topic fits") {
    val rootFact = Fact("f3", id("parlan"), "Styrelsen svarar inom en vecka.", None, None, None)
    val ctx = ContextSelection.select(kb.copy(facts = kb.facts :+ rootFact), Nil, emailDay)
    assertEquals((ctx.selected, ctx.topics.map(_.id: String), ctx.facts.map(_.id)), (Nil, Seq("parlan"), Seq("f3")))
  }

  test("candidate folders come from the topic itself or its nearest ancestor with one") {
    val withRoot = dag.copy(topics = dag.topics.map(t =>
      if t.id == id("parlan") then Topic(t.id, t.name, t.description, Nil, Some("Folders/BrfPärlan")) else t
    ))
    assertEquals(ContextSelection.candidateFolder(withRoot, id("laddning")), Some(TeknikerFolder))
    assertEquals(ContextSelection.candidateFolder(withRoot, id("maklarinfo")), Some("Folders/BrfPärlan"))
    assertEquals(ContextSelection.candidateFolder(dag, id("maklarinfo")), None)
    assertEquals(ContextSelection.select(withRoot, Seq(id("laddning"), id("tekniker")), emailDay).candidateFolders,
      Seq(id("tekniker") -> TeknikerFolder, id("laddning") -> TeknikerFolder))
  }

  test("the taxonomy renders as an indented tree, listing shared children in full only once") {
    assertEquals(
      ContextSelection.renderTaxonomy(dag),
      """- parlan: BRF Pärlan i Lund — Föreningen
        |  - allmant: Allmänt — Allmän information
        |    - laddning: Elbilsladdning — Laddstolpar och Virta
        |    - maklarinfo: Mäklarinformation — Information för mäklare
        |  - tekniker: Teknik — Fastighetens teknik [mapp: Folders/BrfPärlan/Tekniker]
        |    - laddning (se ovan)""".stripMargin
    )
    assertEquals(ContextSelection.renderTaxonomy(KnowledgeBase.empty), "(inga ämnen)")
  }

  test("topic paths and fact rendering") {
    assertEquals(ContextSelection.topicPath(kb, id("maklarinfo")), "parlan › allmant › maklarinfo")
    assertEquals(ContextSelection.topicPath(kb, id("okand")), "okand")
    val fact = Fact("f9", id("allmant"), "Avgiften höjs.", Some(day("2026-01-01")), Some(day("2026-12-31")), None)
    assertEquals(ContextSelection.renderFact(fact), "[f9] Avgiften höjs. (giltig från 2026-01-01, giltig till 2026-12-31)")
    assertEquals(ContextSelection.renderFact(kb.facts.head), "[f1] Laddning sker via Virta-appen.")
  }

end ContextSelectionSuite
