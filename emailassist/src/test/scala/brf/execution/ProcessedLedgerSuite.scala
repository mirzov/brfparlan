package se.brfparlan.emailassist.execution

import java.nio.file.Files

import se.brfparlan.emailassist.TestData.*
import se.brfparlan.emailassist.model.{Mode, TokenUsage}

class ProcessedLedgerSuite extends munit.FunSuite:

  private def entry(id: String, mode: Mode) =
    ProcessedLedger.entry(id, "INBOX", 1L, mode, Seq("laddning"), DecisionCounts(1, 0, 0), TokenUsage(1, 2, 3, 4))

  test("entries are appended and looked up per mode, ignoring angle brackets") {
    val ledger = ProcessedLedger(tempDir("ledger").resolve("nested").resolve("processed_emails.jsonl"))
    assertEquals(ledger.processedIn(Mode.Triage), Right(Set.empty[String]))
    val entries = Seq(entry("<a@x>", Mode.Triage), entry("b@x", Mode.Learn), entry("c@x", Mode.Triage))
    entries.foreach(e => assertEquals(ledger.append(e), Right(())))
    assertEquals(ledger.readAll(), Right(entries.toVector))
    assertEquals(ledger.processedIn(Mode.Triage), Right(Set("a@x", "c@x")))
    assertEquals(ledger.processedIn(Mode.Learn), Right(Set("b@x")))
  }

  test("a corrupt line is reported with its line number") {
    val file = tempDir("ledger").resolve("processed_emails.jsonl")
    val ledger = ProcessedLedger(file)
    assertEquals(ledger.append(entry("a@x", Mode.Triage)), Right(()))
    Files.writeString(file, Files.readString(file) + "{oops\n")
    assert(ledger.readAll().left.exists(_.contains("line 2")))
  }

  test("only one run lock can be held at a time") {
    val file = tempDir("lock").resolve("run.lock")
    val first = RunLock.acquire(file).fold(fail(_), identity)
    try assert(RunLock.acquire(file).left.exists(_.contains("another run is already active")))
    finally first.close()
    RunLock.acquire(file).fold(fail(_), identity).close()
  }

end ProcessedLedgerSuite
