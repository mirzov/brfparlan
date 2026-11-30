package se.brfparlan.emailassist.execution

import java.time.LocalDate

import scala.annotation.tailrec

import se.brfparlan.emailassist.knowledge.{ContextSelection, Topic}
import se.brfparlan.emailassist.llm.*
import se.brfparlan.emailassist.model.*

final case class LoopSummary(emails: Int, counts: DecisionCounts, usage: TokenUsage, quit: Boolean):
  def describe: String =
    s"Emails handled: $emails; proposals accepted: ${counts.accepted}, discarded: ${counts.discarded}, " +
      s"postponed: ${counts.postponed}; ${usage.describe}"

/** One iteration per email: classify, assemble context, propose, validate, review, record in the ledger. */
final class EmailLoop(
    mode: Mode,
    mailbox: Mailbox,
    assistant: Assistant,
    executor: ActionExecutor,
    review: ReviewLoop,
    ledger: ProcessedLedger,
    console: ReviewConsole,
    folders: Seq[String]
):
  import EmailLoop.*

  def run(folder: String, since: Option[LocalDate], limit: Option[Int]): Either[String, LoopSummary] =
    for
      processed <- ledger.processedIn(mode)
      headers <- mailbox.listHeaders(folder, since)
    yield
      val todo = headers.filterNot(h => processed(key(h.messageId, folder, h.uid)))
      val planned = limit.fold(todo)(todo.take)
      console.println(
        s"'$folder': ${headers.size} message(s), ${todo.size} not yet processed in ${mode.name} mode" +
          limit.fold("")(n => s"; handling at most $n") + "."
      )
      var summary = LoopSummary(0, DecisionCounts(0, 0, 0), TokenUsage.zero, quit = false)
      val emails = planned.iterator.zipWithIndex
      while !summary.quit && emails.hasNext do
        val (header, i) = emails.next()
        console.println(s"\n##### Email ${i + 1} of ${planned.size} #####")
        processEmail(folder, header) match
          case Outcome.Skipped(quit) => summary = summary.copy(quit = quit)
          case Outcome.Recorded(counts, usage, quit) =>
            summary = LoopSummary(summary.emails + 1, add(summary.counts, counts), summary.usage + usage, quit)
      summary

  private enum Outcome:
    case Skipped(quit: Boolean)
    case Recorded(counts: DecisionCounts, usage: TokenUsage, quit: Boolean)

  private final case class Prepared(
      classification: Classification,
      topicIds: Seq[Topic.Id],
      proposals: Vector[ActionProposal],
      notes: String,
      warnings: Vector[String],
      usage: TokenUsage
  )

  private def processEmail(folder: String, header: MessageHeader): Outcome =
    mailbox.getByUid(folder, header.uid) match
      case Left(err) =>
        console.println(s"Skipping uid ${header.uid}: $err")
        Outcome.Skipped(quit = false)
      case Right(email) =>
        showEmail(email)
        work(email, comments = Vector.empty, handled = Vector.empty, topicIds = Nil, usage = TokenUsage.zero)

  @tailrec
  private def work(
      email: EmailMessage,
      comments: Vector[String],
      handled: Vector[Decided],
      topicIds: Seq[Topic.Id],
      usage: TokenUsage
  ): Outcome =
    prepare(email, comments, handled) match
      case Left(err) =>
        console.println(s"Error: $err")
        askAfterFailure() match
          case FailureChoice.Retry => work(email, comments, handled, topicIds, usage)
          // An email with decided proposals is recorded anyway, so they are not proposed again.
          case FailureChoice.Skip =>
            if handled.isEmpty then Outcome.Skipped(quit = false) else record(email, topicIds, handled, usage, quit = false)
          case FailureChoice.Quit =>
            if handled.isEmpty then Outcome.Skipped(quit = true) else record(email, topicIds, handled, usage, quit = true)
      case Right(prepared) =>
        val total = usage + prepared.usage
        showPrepared(prepared)
        val result =
          if prepared.proposals.isEmpty then BatchResult(Vector.empty, Vector.empty, askWithoutProposals())
          else review.reviewNew(prepared.proposals)
        val allHandled = handled ++ result.decided
        result.end match
          case BatchEnd.Revise(comment) => work(email, comments :+ comment, allHandled, prepared.topicIds, total)
          case BatchEnd.Completed       => record(email, prepared.topicIds, allHandled, total, quit = false)
          case BatchEnd.Quit            => record(email, prepared.topicIds, allHandled, total, quit = true)

  private def prepare(email: EmailMessage, comments: Seq[String], handled: Seq[Decided]): Either[String, Prepared] =
    val kb = executor.kb
    for
      classified <- assistant.classify(ClassifyRequest(mode, kb, email, comments))
      topicIds = classified.value.topicIds.flatMap(Topic.parseId).filter(id => kb.topics.exists(_.id == id)).distinct
      context = ContextSelection.select(kb, topicIds, email.localDate)
      request = ProposeRequest(mode, kb, folders, email, classified.value, context, handled, comments)
      first <- assistant.propose(request)
    yield
      val usage = classified.usage + first.usage
      val (valid, errors) = Enrichment.prepare(first.value, email, kb, folders)
      def prepared(proposals: Vector[ActionProposal], notes: String, warnings: Vector[String], usage: TokenUsage) =
        Prepared(classified.value, topicIds, proposals, notes, warnings, usage)
      if errors.isEmpty then prepared(valid, first.value.notes, Vector.empty, usage)
      else
        console.println(s"Claude proposed ${errors.size} invalid item(s); asking once more.")
        assistant.propose(request.copy(retry = Some(Retry(first.value, errors)))) match
          case Right(second) =>
            val (valid2, errors2) = Enrichment.prepare(second.value, email, kb, folders)
            prepared(valid2, second.value.notes, errors2.map("dropped " + _), usage + second.usage)
          case Left(err) =>
            prepared(valid, first.value.notes, s"the retry failed: $err" +: errors.map("dropped " + _), usage)

  private def record(
      email: EmailMessage,
      topicIds: Seq[Topic.Id],
      handled: Vector[Decided],
      usage: TokenUsage,
      quit: Boolean
  ): Outcome =
    val counts = BatchResult(handled, Vector.empty, BatchEnd.Completed).counts
    val entry = ProcessedLedger.entry(key(email.messageId, email.folder, email.uid), email.folder, email.uid, mode,
      topicIds, counts, usage)
    ledger.append(entry).left.foreach(err => console.println(s"Warning: could not record the email in the ledger: $err"))
    console.println(s"Tokens:  ${usage.describe}")
    Outcome.Recorded(counts, usage, quit)

  private def showEmail(email: EmailMessage): Unit =
    console.println(s"From:    ${email.from}")
    console.println(s"Date:    ${email.date} (${email.localDate})")
    console.println(s"Subject: ${email.subject}")
    console.println(
      s"Folder:  ${email.folder} (uid ${email.uid}), ${if email.seen then "read" else "unread"}" +
        (if email.answered then ", answered" else "")
    )
    val lines = email.body.linesIterator.toVector
    lines.take(PreviewLines).foreach(line => console.println(s"    | $line"))
    if lines.size > PreviewLines then console.println(s"    | … (${lines.size - PreviewLines} more lines)")

  private def showPrepared(p: Prepared): Unit =
    val kb = executor.kb
    val topics = if p.topicIds.isEmpty then "(none)" else p.topicIds.map(ContextSelection.topicPath(kb, _)).mkString(", ")
    console.println(s"\nTopics:  $topics" + (if p.classification.noFittingTopic then " (no fitting topic)" else ""))
    console.println(s"Summary: ${p.classification.summary}")
    if p.notes.trim.nonEmpty then console.println(s"Notes:   ${p.notes.trim}")
    p.warnings.foreach(w => console.println(s"Warning: $w"))

  private def askWithoutProposals(): BatchEnd =
    console.println("No proposals for this email.")
    @tailrec def loop(): BatchEnd =
      console.readLine("[C]ontinue / [R]evise / [Q]uit: ").map(_.trim.toLowerCase) match
        case None                     => BatchEnd.Quit
        case Some("c" | "continue")   => BatchEnd.Completed
        case Some("q" | "quit")       => BatchEnd.Quit
        case Some("r" | "revise") =>
          console.readLine("Comment for Claude: ").map(_.trim) match
            case None                       => BatchEnd.Quit
            case Some(c) if c.nonEmpty      => BatchEnd.Revise(c)
            case Some(_)                    => loop()
        case Some(_) =>
          console.println("Please answer c, r or q.")
          loop()
    loop()

  private enum FailureChoice:
    case Retry, Skip, Quit

  @tailrec
  private def askAfterFailure(): FailureChoice =
    console.readLine("[R]etry / [S]kip this email / [Q]uit: ").map(_.trim.toLowerCase) match
      case None                 => FailureChoice.Quit
      case Some("r" | "retry")  => FailureChoice.Retry
      case Some("s" | "skip")   => FailureChoice.Skip
      case Some("q" | "quit")   => FailureChoice.Quit
      case Some(_) =>
        console.println("Please answer r, s or q.")
        askAfterFailure()

object EmailLoop:
  private val PreviewLines = 20

  /** The ledger key: the Message-ID, or the folder and uid for the rare message without one. */
  def key(messageId: String, folder: String, uid: Long): String =
    val id = ImapMailbox.normalizeId(messageId)
    if id.nonEmpty then id else s"${folder.stripPrefix("Folders/")}#$uid"

  private def add(a: DecisionCounts, b: DecisionCounts): DecisionCounts =
    DecisionCounts(a.accepted + b.accepted, a.discarded + b.discarded, a.postponed + b.postponed)
