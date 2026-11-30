package se.brfparlan.emailassist.execution

import java.time.LocalDate

import se.brfparlan.emailassist.TestData.*
import se.brfparlan.emailassist.llm.*
import se.brfparlan.emailassist.model.*

class EmailLoopSuite extends munit.FunSuite:

  private val twoEmails = Seq(email(1), email(2, date = "2026-11-03T09:00:00Z"))
  private val perEmail = TokenUsage(110, 21, 50, 5)

  private def proposing(f: ProposeRequest => ProposalResponse) =
    FakeAssistant(_ => Right(classification("laddning")), r => Right(f(r)))

  private def moveTo(folder: String) = MoveDraft(folder, markAsRead = true, "Sortering")

  private def run(f: TestEnv, assistant: Assistant, mode: Mode = Mode.Triage, folder: String = "INBOX",
      since: Option[LocalDate] = None, limit: Option[Int] = None): LoopSummary =
    f.loop(assistant, mode).run(folder, since, limit).fold(fail(_), identity)

  test("each email is classified, proposed, reviewed and recorded; recorded emails are skipped next time") {
    val assistant = proposing(_ => ProposalResponse.empty.copy(moves = List(moveTo(LaddningFolder)), notes = "Enkelt"))
    val f = TestEnv(ScriptedConsole("y", "n")(), emails = twoEmails)
    val summary = run(f, assistant)
    assertEquals(summary, LoopSummary(2, DecisionCounts(1, 1, 0), perEmail + perEmail, quit = false))
    assertEquals(f.mailbox.executed.toList,
      List(MoveToFolder("m1@example.se", 101L, "INBOX", LaddningFolder, "Sortering", markAsRead = true)))
    val ledger = f.ledger.readAll().fold(fail(_), identity)
    assertEquals(ledger.map(e => (e.messageId, e.uid, e.mode, e.topicIds, e.decisions, e.usage)), Vector(
      ("m1@example.se", 101L, Mode.Triage, Seq("laddning"), DecisionCounts(1, 0, 0), perEmail),
      ("m2@example.se", 102L, Mode.Triage, Seq("laddning"), DecisionCounts(0, 1, 0), perEmail)
    ))
    assert(f.console.printed("Notes:   Enkelt"))
    assert(f.console.printed("Topics:  parlan › tekniker › laddning"))

    assertEquals(run(f, assistant).emails, 0)
    assertEquals(assistant.classifyRequests.size, 2)
    assert(f.console.printed("'INBOX': 2 message(s), 0 not yet processed in triage mode."))
  }

  test("knowledge accepted for one email is saved and part of the context of the next") {
    val assistant = proposing { r =>
      if r.email.uid == 101L then
        ProposalResponse.empty.copy(newFacts = List(NewFactDraft("laddning", "Priset är 2 kr/kWh.", None, None, "Mejlet")))
      else ProposalResponse.empty
    }
    val f = TestEnv(ScriptedConsole("y", "c")(), emails = twoEmails)
    run(f, assistant)
    assertEquals(f.savedKb.facts.map(_.id), Seq("f1", "f2", "f3"))
    val second = assistant.proposeRequests.last
    assert(second.context.facts.exists(_.statement == "Priset är 2 kr/kWh."))
    assert(Prompts.proposeEmail(second).contains("[f3] Priset är 2 kr/kWh."))
  }

  test("revise re-runs both requests with the comment and lists what was already handled") {
    val assistant = proposing { r =>
      if r.operatorComments.isEmpty then
        ProposalResponse.empty.copy(replies = List(ReplyDraft("Hej!", "Fråga")), moves = List(moveTo(TeknikerFolder)))
      else ProposalResponse.empty.copy(moves = List(moveTo(LaddningFolder)))
    }
    val f = TestEnv(ScriptedConsole("y", "r", "Det gäller laddning", "y")(), emails = twoEmails.take(1))
    val summary = run(f, assistant)
    val reply = DraftReply("m1@example.se", 101L, "INBOX", "Hej!", "Fråga")
    assertEquals(assistant.classifyRequests.map(_.operatorComments).toList, List(Nil, Seq("Det gäller laddning")))
    assertEquals(assistant.proposeRequests.last.handled, Seq(Decided(reply, Verdict.Accepted)))
    assertEquals(f.mailbox.executed.toList.map(_.getClass.getSimpleName), List("DraftReply", "MoveToFolder"))
    assertEquals(f.mailbox.executed.last.asInstanceOf[MoveToFolder].destinationFolder, LaddningFolder)
    assertEquals(summary.counts, DecisionCounts(2, 0, 0))
    assertEquals(f.ledger.readAll().map(_.map(_.usage)), Right(Vector(perEmail + perEmail)))
  }

  test("quit postpones the rest of the email, records it and stops the run") {
    val assistant = proposing(_ =>
      ProposalResponse.empty.copy(replies = List(ReplyDraft("Hej!", "Fråga")), moves = List(moveTo(LaddningFolder)))
    )
    val f = TestEnv(ScriptedConsole("y", "q")(), emails = twoEmails)
    val summary = run(f, assistant)
    assertEquals((summary.emails, summary.quit, summary.counts), (1, true, DecisionCounts(1, 0, 1)))
    assertEquals(f.pending.map(_.getClass.getSimpleName), Vector("MoveToFolder"))
    assertEquals(f.ledger.readAll().map(_.map(_.messageId)), Right(Vector("m1@example.se")))
    assertEquals(assistant.proposeRequests.size, 1)
  }

  test("invalid proposals are re-asked once with the errors") {
    val assistant = proposing { r =>
      val topic = if r.retry.isEmpty then "okand" else "laddning"
      ProposalResponse.empty.copy(newFacts = List(NewFactDraft(topic, "Ny regel.", None, None, "r")))
    }
    val f = TestEnv(ScriptedConsole("n")(), emails = twoEmails.take(1))
    val summary = run(f, assistant)
    assertEquals(assistant.proposeRequests.size, 2)
    assertEquals(assistant.proposeRequests.last.retry.map(_.errors),
      Some(Seq("newFacts[0]: rejected: unknown topic 'okand'.")))
    assertEquals(summary.counts, DecisionCounts(0, 1, 0))
    assertEquals(summary.usage, perEmail + TokenUsage(100, 20, 50, 5))
  }

  test("proposals still invalid after the re-ask are dropped with a warning") {
    val assistant = proposing(_ =>
      ProposalResponse.empty.copy(
        moves = List(moveTo(LaddningFolder)),
        factRetirements = List(RetireDraft("f99", None, "r"))
      )
    )
    val f = TestEnv(ScriptedConsole("y")(), emails = twoEmails.take(1))
    run(f, assistant)
    assert(f.console.printed("Warning: dropped factRetirements[0]: rejected: unknown fact 'f99'."))
    assertEquals(f.mailbox.executed.size, 1)
  }

  test("emails without proposals can be continued; failed requests can be retried or skipped") {
    var failures = Set(101L, 102L)
    val assistant = FakeAssistant(
      r =>
        if failures(r.email.uid) then
          failures -= r.email.uid
          Left("overloaded")
        else Right(classification()),
      _ => Right(ProposalResponse.empty)
    )
    val f = TestEnv(ScriptedConsole("r", "c", "s")(), emails = twoEmails)
    val summary = run(f, assistant)
    assert(f.console.printed("Error: overloaded"))
    assertEquals(summary.emails, 1)
    assertEquals(f.ledger.readAll().map(_.map(_.messageId)), Right(Vector("m1@example.se")))
  }

  test("learn mode works on a sorted folder and keeps its own ledger entries") {
    val sorted = Seq(email(1, folder = LaddningFolder))
    val assistant = proposing(_ =>
      ProposalResponse.empty.copy(topicUpdates =
        List(TopicUpdateDraft("laddning", None, None, None, Some(LaddningFolder), "Mejlet ligger i mappen")))
    )
    val f = TestEnv(ScriptedConsole("y")(), emails = sorted)
    run(f, assistant, mode = Mode.Learn, folder = LaddningFolder)
    assertEquals(assistant.proposeRequests.map(_.mode).toList, List(Mode.Learn))
    assertEquals(f.savedKb.topics.find(_.id == id("laddning")).flatMap(_.mailFolder), Some(LaddningFolder))
    assertEquals(f.ledger.processedIn(Mode.Learn), Right(Set("m1@example.se")))
    assertEquals(f.ledger.processedIn(Mode.Triage), Right(Set.empty[String]))
  }

  test("--since and --limit narrow the emails, oldest first") {
    val emails = Seq(email(3, date = "2026-11-05T09:00:00Z"), email(1), email(2, date = "2026-11-03T09:00:00Z"))
    val assistant = proposing(_ => ProposalResponse.empty)
    val f = TestEnv(ScriptedConsole("c", "c")(), emails = emails)
    run(f, assistant, since = Some(LocalDate.of(2026, 11, 3)))
    assertEquals(assistant.classifyRequests.map(_.email.uid).toList, List(102L, 103L))

    val limited = TestEnv(ScriptedConsole("c")(), emails = emails)
    val summary = run(limited, proposing(_ => ProposalResponse.empty), limit = Some(1))
    assertEquals(limited.ledger.readAll().map(_.map(_.uid)), Right(Vector(101L)))
    assertEquals(summary.emails, 1)
  }

end EmailLoopSuite
