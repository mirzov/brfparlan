package se.brfparlan.emailassist.execution

import java.time.LocalDate

import se.brfparlan.emailassist.TestData.*
import se.brfparlan.emailassist.knowledge.{EmailSource, Fact}
import se.brfparlan.emailassist.model.*

class ReviewLoopSuite extends munit.FunSuite:

  private val move = MoveToFolder("m1@example.se", 101L, "INBOX", LaddningFolder, "Laddning", markAsRead = false)
  private val reply = DraftReply("m1@example.se", 101L, "INBOX", "Hej! Tack för ert meddelande.", "Fråga")
  private val source = Some(EmailSource("m1@example.se", Some(LocalDate.of(2026, 11, 2))))
  private val newTopic = AddTopic(id("gastlagenhet"), "Gästlägenhet", "Bokning", Seq(id("allmant")), None, "Ny", source)
  private val factOnNewTopic = AddFact(id("gastlagenhet"), "Bokas i PHM Digital.", None, None, "Mejlet", source)
  private val factOnLaddning = AddFact(id("laddning"), "Priset är 2 kr/kWh.", None, None, "Mejlet", source)

  private def fixture(inputs: String*)(edits: String*) = TestEnv(ScriptedConsole(inputs*)(edits*))

  test("accept executes and archives, discard archives without executing") {
    val f = fixture("n", "y")()
    val result = f.review.reviewNew(Vector(move, reply))
    assertEquals(result.counts, DecisionCounts(accepted = 1, discarded = 1, postponed = 0))
    assertEquals(result.end, BatchEnd.Completed)
    assertEquals(f.mailbox.executed.toList, List(move))
    assertEquals(f.archived, List("discarded" -> reply, "accepted" -> move))
    assertEquals(f.pending, Vector.empty)
  }

  test("postpone appends to the staging file") {
    val f = fixture("p")()
    assertEquals(f.review.reviewNew(Vector(move)).decided, Vector(Decided(move, Verdict.Postponed)))
    assertEquals(f.pending, Vector(move))
    assertEquals(f.archived, Nil)
  }

  test("topic actions come first, then facts, drafts and moves") {
    val f = fixture("n", "n", "n", "n")()
    f.review.reviewNew(Vector(move, reply, factOnLaddning, newTopic.copy(id = id("annat"))))
    assertEquals(f.console.output.filter(_.startsWith("Action:")).map(_.split("\\s+").take(3).mkString(" ")).toList,
      List("Action: Add topic", "Action: Add fact", "Action: Save reply", "Action: Move to"))
  }

  test("a failed execution asks again, so the proposal can be postponed instead") {
    val f = TestEnv(ScriptedConsole("y", "p")(), failing = Set(move.messageId))
    val result = f.review.reviewNew(Vector(move))
    assert(f.console.printed("Failed: boom"))
    assertEquals(result.counts, DecisionCounts(0, 0, 1))
    assertEquals(f.pending, Vector(move))
  }

  test("invalid input re-prompts") {
    val f = fixture("maybe", "y")()
    assertEquals(f.review.reviewNew(Vector(move)).counts.accepted, 1)
    assert(f.console.printed("Please answer y, n, p, e, r or q."))
  }

  test("revise ends the batch with the comment and leaves the rest undecided") {
    val f = fixture("y", "r", "", "r", "Fel mapp, det gäller ekonomi")()
    val result = f.review.reviewNew(Vector(move, reply))
    assertEquals(result.end, BatchEnd.Revise("Fel mapp, det gäller ekonomi"))
    assertEquals(result.decided, Vector(Decided(reply, Verdict.Accepted)))
    assertEquals(result.undecided, Vector(move))
    assert(f.console.printed("No comment given"))
    assertEquals(f.pending, Vector.empty)
  }

  test("quit postpones all undecided proposals of the email; end of input counts as quit") {
    val f = fixture("q")()
    val result = f.review.reviewNew(Vector(move, reply))
    assertEquals(result.end, BatchEnd.Quit)
    assertEquals(result.counts, DecisionCounts(0, 0, 2))
    assertEquals(f.pending, Vector(reply, move))

    val eof = fixture("y")()
    val partial = eof.review.reviewNew(Vector(move, reply))
    assertEquals((partial.end, partial.counts), (BatchEnd.Quit, DecisionCounts(1, 0, 1)))
    assertEquals(eof.pending, Vector(move))
  }

  test("a discarded new topic discards the facts on it; other facts are still asked about") {
    val f = fixture("n", "y")()
    val result = f.review.reviewNew(Vector(factOnNewTopic, newTopic, factOnLaddning))
    assertEquals(result.decided.map(_.verdict),
      Vector(Verdict.Discarded, Verdict.Discarded, Verdict.Accepted))
    assert(f.console.printed("Also discarded: Add fact on gastlagenhet (topic 'gastlagenhet' was discarded)"))
    assertEquals(f.archived.map(_._1), List("discarded", "discarded", "accepted"))
    assertEquals(f.savedKb.facts.map(_.statement).last, factOnLaddning.statement)
    assertEquals(f.console.unread, 0)
  }

  test("a postponed new topic postpones the facts on it") {
    val f = fixture("p")()
    f.review.reviewNew(Vector(newTopic, factOnNewTopic))
    assertEquals(f.pending, Vector(newTopic, factOnNewTopic))
    assert(f.console.printed("Also postponed"))
  }

  test("accepted knowledge is saved at once and shown with topic paths") {
    val f = fixture("y", "y")()
    f.review.reviewNew(Vector(newTopic, factOnNewTopic))
    assert(f.console.printed("Action:  Add topic parlan › allmant › gastlagenhet"))
    assert(f.console.printed("Add fact on parlan › allmant › gastlagenhet:"))
    assert(f.console.printed("Done: added fact f3"))
    val saved = f.savedKb
    assert(saved.topics.exists(_.id == id("gastlagenhet")))
    assertEquals(saved.facts.last, Fact("f3", id("gastlagenhet"), "Bokas i PHM Digital.", None, None, source))
    assertEquals(f.executor.kb, saved)
  }

  test("fact updates and retirements show the current text") {
    val f = fixture("n", "n")()
    f.review.reviewNew(Vector(
      UpdateFact("f1", Some("Laddning sker via Virta."), None, Some(day("2027-01-01")), "Rättelse", source),
      RetireFact("f2", day("2026-11-02"), "Inaktuellt", source)
    ))
    val text = f.console.output.mkString("\n")
    assert(text.contains("Update fact f1 on parlan › tekniker › laddning\n  old:\n    | Laddning sker via Virta-appen.\n" +
      "  new (valid until 2027-01-01):\n    | Laddning sker via Virta."), text)
    assert(text.contains("Retire fact f2 on parlan › allmant, last valid 2026-11-02:\n    | Föreningen har 120 lägenheter."), text)
  }

  test("editing a fact takes the statement from the editor and prompts for the validity") {
    val f = fixture("e", "2026-01-01", "", "y")("Ny text.\n")
    f.review.reviewNew(Vector(factOnLaddning))
    assertEquals(f.savedKb.facts.last,
      Fact("f3", id("laddning"), "Ny text.", Some(day("2026-01-01")), None, source))
  }

  test("editing a topic checks the mail folder against the live folders") {
    val f = fixture("e", "", "", "", "Folders/Nope", "e", "Gästrum", "", "", LaddningFolder, "y")()
    f.review.reviewNew(Vector(newTopic))
    assert(f.console.printed("Edit discarded: rejected: mailFolder 'Folders/Nope' does not exist."))
    val saved = f.savedKb.topics.find(_.id == id("gastlagenhet")).get
    assertEquals((saved.name, saved.mailFolder), ("Gästrum", Some(LaddningFolder)))
  }

  test("edited move is executed and archived in its edited form") {
    val f = fixture("e", "Folders/BrfPärlan/Ekonomi", "y", "y")()
    f.review.reviewNew(Vector(move))
    val expected = move.copy(destinationFolder = "Folders/BrfPärlan/Ekonomi", markAsRead = true)
    assertEquals(f.mailbox.executed.toList, List(expected))
    assertEquals(f.archived, List("accepted" -> expected))
  }

  test("edited draft uses the editor text and invalid edits are discarded") {
    val f = fixture("e", "y")("Hej igen!\n")
    f.review.reviewNew(Vector(reply))
    assertEquals(f.mailbox.executed.toList, List(reply.copy(draftContent = "Hej igen!")))

    val blank = fixture("e", "y")("   \n")
    blank.review.reviewNew(Vector(reply))
    assertEquals(blank.mailbox.executed.toList, List(reply))
    assert(blank.console.printed("Edit discarded"))
  }

  test("postponed proposals: accept and discard remove them, postpone keeps them, revise is not offered") {
    val f = fixture("r", "p", "n", "y")()
    Seq(move, reply, factOnLaddning).foreach(p => assertEquals(f.staging.append(p), Right(())))
    val result = f.review.reviewPostponed(f.pending)
    assert(f.console.printed("Please answer y, n, p, e or q."))
    assert(f.console.printed("Subject: Subject m1@example.se"))
    assert(f.console.printed("Source:  m1@example.se (2026-11-02)"))
    assertEquals(result.counts, DecisionCounts(1, 1, 1))
    assertEquals(f.pending, Vector(factOnLaddning))
    assertEquals(f.mailbox.executed.toList, List(move))
  }

  test("quitting the postponed review leaves the rest in the staging file") {
    val f = fixture("n", "q")()
    Seq(move, reply).foreach(p => assertEquals(f.staging.append(p), Right(())))
    val result = f.review.reviewPostponed(f.pending)
    assertEquals((result.end, result.undecided), (BatchEnd.Quit, Vector(move)))
    assertEquals(f.pending, Vector(move))
  }

  test("Decision.parse accepts short and long forms") {
    assertEquals(Decision.parse(" Y "), Some(Decision.Accept))
    assertEquals(Decision.parse("no"), Some(Decision.Discard))
    assertEquals(Decision.parse("p"), Some(Decision.Postpone))
    assertEquals(Decision.parse("edit"), Some(Decision.Edit))
    assertEquals(Decision.parse("R"), Some(Decision.Revise))
    assertEquals(Decision.parse("Q"), Some(Decision.Quit))
    assertEquals(Decision.parse("x"), None)
  }
end ReviewLoopSuite
