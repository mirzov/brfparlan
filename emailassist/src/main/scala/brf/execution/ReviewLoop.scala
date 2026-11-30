package se.brfparlan.emailassist.execution

import java.time.{Instant, LocalDate}

import scala.annotation.tailrec
import scala.util.Try

import se.brfparlan.emailassist.knowledge.{ContextSelection, Fact, Topic}
import se.brfparlan.emailassist.model.*

trait ReviewConsole:
  def println(line: String): Unit

  /** Returns None at end of input. */
  def readLine(prompt: String): Option[String]

  def editText(initial: String): Either[String, String]

enum Decision:
  case Accept, Discard, Postpone, Edit, Revise, Quit

object Decision:
  def parse(input: String): Option[Decision] = input.trim.toLowerCase match
    case "y" | "yes"      => Some(Accept)
    case "n" | "no"       => Some(Discard)
    case "p" | "postpone" => Some(Postpone)
    case "e" | "edit"     => Some(Edit)
    case "r" | "revise"   => Some(Revise)
    case "q" | "quit"     => Some(Quit)
    case _                => None

enum BatchEnd:
  case Completed
  case Revise(comment: String)
  case Quit

final case class BatchResult(decided: Vector[Decided], undecided: Vector[ActionProposal], end: BatchEnd):
  def counts: DecisionCounts = DecisionCounts(
    accepted = decided.count(_.verdict == Verdict.Accepted),
    discarded = decided.count(_.verdict == Verdict.Discarded),
    postponed = decided.count(_.verdict == Verdict.Postponed)
  )

/** Interactive review: every proposal is accepted, discarded or postponed by the operator. */
final class ReviewLoop(
    mailbox: Mailbox,
    executor: ActionExecutor,
    staging: StagingManager,
    archive: ActionArchive,
    console: ReviewConsole,
    folders: Seq[String]
):

  /** Proposals for the email at hand. Postponed ones go to the staging file, and so do all undecided
    * ones on quit. A revise request ends the batch, leaving the rest undecided.
    */
  def reviewNew(proposals: Seq[ActionProposal]): BatchResult = review(proposals.toVector, fromStaging = false)

  /** Proposals from the staging file: accepting or discarding removes them, postponing leaves them there. */
  def reviewPostponed(proposals: Seq[ActionProposal]): BatchResult = review(proposals.toVector, fromStaging = true)

  private def review(unordered: Vector[ActionProposal], fromStaging: Boolean): BatchResult =
    val proposals = unordered.sortBy(ActionProposal.reviewRank)
    val decided = Vector.newBuilder[Decided]
    // Topics proposed in this batch that were not accepted, so proposals building on them can't be either.
    var held = Map.empty[Topic.Id, Verdict]
    var stop = Option.empty[BatchEnd]
    var i = 0
    while stop.isEmpty && i < proposals.size do
      val proposal = proposals(i)
      val outcome = dependency(proposal, held) match
        case Some((topic, verdict)) => Right(settleDependent(proposal, topic, verdict, fromStaging))
        case None =>
          console.println(s"\n=== Proposal ${i + 1} of ${proposals.size} ===")
          if fromStaging then showOrigin(proposal)
          decide(proposal, proposal, fromStaging)
      outcome match
        case Left(ending) => stop = Some(ending)
        case Right(d) =>
          decided += d
          proposal match
            case a: AddTopic if d.verdict != Verdict.Accepted => held += a.id -> d.verdict
            case _                                            => ()
          i += 1
    val rest = proposals.drop(i)
    stop match
      case Some(BatchEnd.Quit) if !fromStaging && rest.nonEmpty =>
        val (postponed, failed) = rest.partition { p =>
          staging.append(p).left.map(err => console.println(s"Warning: could not postpone a proposal: $err")).isRight
        }
        console.println(s"Postponed the ${postponed.size} remaining proposal(s) of this email.")
        BatchResult(decided.result() ++ postponed.map(Decided(_, Verdict.Postponed)), failed, BatchEnd.Quit)
      case _ => BatchResult(decided.result(), rest, stop.getOrElse(BatchEnd.Completed))

  private def dependency(proposal: ActionProposal, held: Map[Topic.Id, Verdict]): Option[(Topic.Id, Verdict)] =
    val referenced = proposal match
      case a: AddTopic    => a.parents
      case u: UpdateTopic => u.topicId +: u.parents.getOrElse(Nil)
      case a: AddFact     => Seq(a.topicId)
      case _              => Nil
    referenced.collectFirst { case id if held.contains(id) => id -> held(id) }

  private def settleDependent(proposal: ActionProposal, topic: Topic.Id, verdict: Verdict, fromStaging: Boolean): Decided =
    console.println(
      s"\nAlso ${verdict.label}: ${describeAction(proposal).linesIterator.next().stripSuffix(":")} " +
        s"(topic '$topic' was ${verdict.label})"
    )
    verdict match
      case Verdict.Postponed =>
        postpone(proposal, proposal, fromStaging).left.foreach(err => console.println(s"Warning: could not postpone: $err"))
      case _ => finish(proposal, proposal, verdict, s"auto-${verdict.label}: topic '$topic' was ${verdict.label}", fromStaging)
    Decided(proposal, verdict)

  @tailrec
  private def decide(original: ActionProposal, current: ActionProposal, fromStaging: Boolean): Either[BatchEnd, Decided] =
    console.println(s"Reason:  ${current.reason}")
    console.println(s"Action:  ${describeAction(current)}")
    ask(fromStaging) match
      case Decision.Accept =>
        executor.execute(current) match
          case Right(done) =>
            console.println(s"Done: $done")
            finish(original, current, Verdict.Accepted, done, fromStaging)
            Right(Decided(current, Verdict.Accepted))
          case Left(err) =>
            console.println(s"Failed: $err")
            decide(original, current, fromStaging)
      case Decision.Discard =>
        finish(original, current, Verdict.Discarded, "not executed", fromStaging)
        Right(Decided(current, Verdict.Discarded))
      case Decision.Postpone =>
        postpone(original, current, fromStaging) match
          case Right(()) => Right(Decided(current, Verdict.Postponed))
          case Left(err) =>
            console.println(s"Could not postpone: $err")
            decide(original, current, fromStaging)
      case Decision.Edit => decide(original, edit(current), fromStaging)
      case Decision.Revise =>
        console.readLine("Comment for Claude: ").map(_.trim) match
          case None                          => Left(BatchEnd.Quit)
          case Some(comment) if comment.nonEmpty => Left(BatchEnd.Revise(comment))
          case Some(_) =>
            console.println("No comment given, so nothing to revise.")
            decide(original, current, fromStaging)
      case Decision.Quit => Left(BatchEnd.Quit)

  @tailrec
  private def ask(fromStaging: Boolean): Decision =
    val (prompt, help) =
      if fromStaging then ("[Y]es / [N]o / [P]ostpone / [E]dit / [Q]uit: ", "Please answer y, n, p, e or q.")
      else ("[Y]es / [N]o / [P]ostpone / [E]dit / [R]evise / [Q]uit: ", "Please answer y, n, p, e, r or q.")
    console.readLine(prompt) match
      case None => Decision.Quit
      case Some(input) =>
        Decision.parse(input).filterNot(d => fromStaging && d == Decision.Revise) match
          case Some(d) => d
          case None =>
            console.println(help)
            ask(fromStaging)

  private def finish(
      original: ActionProposal,
      current: ActionProposal,
      verdict: Verdict,
      outcome: String,
      fromStaging: Boolean
  ): Unit =
    if fromStaging then
      staging.remove(original).left.foreach { err =>
        console.println(s"Warning: could not remove the proposal from the staging file: $err")
      }
    archive.append(verdict.label, current, outcome).left.foreach { err =>
      console.println(s"Warning: could not archive the proposal: $err")
    }

  private def postpone(original: ActionProposal, current: ActionProposal, fromStaging: Boolean): Either[String, Unit] =
    if !fromStaging then staging.append(current)
    else if current == original then Right(())
    else staging.remove(original).flatMap(_ => staging.append(current))

  private def showOrigin(proposal: ActionProposal): Unit = proposal match
    case m: MailAction =>
      console.println(s"Folder:  ${m.sourceFolder}")
      console.println(s"Message uid: ${m.uid}")
      mailbox.describe(m) match
        case Right(s) =>
          console.println(s"Subject: ${s.subject}")
          console.println(s"From:    ${s.from}")
          console.println(s"Date:    ${s.date}")
        case Left(err) =>
          console.println(s"Message: ${m.messageId} (could not load: $err)")
    case k: KnowledgeAction =>
      k.source.foreach(s => console.println(s"Source:  ${s.emailId}" + s.date.fold("")(d => s" ($d)")))

  private def describeAction(proposal: ActionProposal): String =
    val kb = executor.kb
    def path(id: Topic.Id) = ContextSelection.topicPath(kb, id)
    def quoted(text: String) = text.linesIterator.map("    | " + _).mkString("\n")
    proposal match
      case m: MoveToFolder =>
        s"Move to ${m.destinationFolder}" + (if m.markAsRead then " and mark as read" else "")
      case d: DraftReply =>
        "Save reply draft:\n" + quoted(d.draftContent)
      case _: DeleteMessage =>
        "Delete (move to trash)"
      case a: AddTopic =>
        val where = a.parents.headOption.fold(a.id: String)(p => s"${path(p)} › ${a.id}")
        List(
          s"Add topic $where",
          s"    Name:        ${a.name}",
          s"    Description: ${a.description}",
          s"    Parents:     ${a.parents.mkString(", ")}",
          s"    Mail folder: ${a.mailFolder.getOrElse("(none)")}"
        ).mkString("\n")
      case u: UpdateTopic =>
        val old = kb.topics.find(_.id == u.topicId)
        def change(label: String, before: Option[String], after: Option[String]) =
          after.map(a => s"    $label ${before.getOrElse("(none)")} → $a")
        (s"Update topic ${path(u.topicId)}" :: List(
          change("Name:       ", old.map(_.name), u.name),
          change("Description:", old.map(_.description), u.description),
          change("Parents:    ", old.map(_.parents.mkString(", ")), u.parents.map(_.mkString(", "))),
          change("Mail folder:", old.flatMap(_.mailFolder), u.mailFolder)
        ).flatten).mkString("\n")
      case a: AddFact =>
        s"Add fact on ${path(a.topicId)}${validity(a.validSince, a.validUntil)}:\n" + quoted(a.statement)
      case u: UpdateFact =>
        kb.facts.find(_.id == u.factId) match
          case None => s"Update fact ${u.factId} (unknown fact)"
          case Some(f) =>
            val since = u.validSince.orElse(f.validSince)
            val until = u.validUntil.orElse(f.validUntil)
            s"Update fact ${f.id} on ${path(f.topicId)}\n" +
              s"  old${validity(f.validSince, f.validUntil)}:\n${quoted(f.statement)}\n" +
              s"  new${validity(since, until)}:\n${quoted(u.statement.getOrElse(f.statement))}"
      case r: RetireFact =>
        kb.facts.find(_.id == r.factId) match
          case None => s"Retire fact ${r.factId} (unknown fact)"
          case Some(f) =>
            s"Retire fact ${f.id} on ${path(f.topicId)}, last valid ${Fact.dayOf(r.validUntil)}:\n${quoted(f.statement)}"

  private def validity(since: Option[Instant], until: Option[Instant]): String =
    val parts = since.map(d => s"from ${Fact.dayOf(d)}").toList ++ until.map(d => s"until ${Fact.dayOf(d)}")
    if parts.isEmpty then "" else parts.mkString(" (valid ", " ", ")")

  private def edit(proposal: ActionProposal): ActionProposal =
    val edited: Either[String, ActionProposal] = proposal match
      case m: MoveToFolder =>
        val destination = prompt("Destination folder", m.destinationFolder)
        val markAsRead =
          console.readLine(s"Mark as read? [${if m.markAsRead then "Y/n" else "y/N"}]: ").map(_.trim.toLowerCase) match
            case Some("y" | "yes") => true
            case Some("n" | "no")  => false
            case _                 => m.markAsRead
        Right(m.copy(destinationFolder = destination, markAsRead = markAsRead))
      case d: DraftReply =>
        console.editText(d.draftContent).map(text => d.copy(draftContent = text.stripTrailing))
      case x: DeleteMessage =>
        Right(x)
      case a: AddTopic =>
        val name = prompt("Name", a.name)
        val description = prompt("Description", a.description)
        topicIds(prompt("Parents (comma-separated)", a.parents.mkString(", "))).map { parents =>
          val folder = promptOptional("Mail folder", a.mailFolder, "none")
          a.copy(name = name, description = description, parents = parents, mailFolder = folder)
        }
      case u: UpdateTopic =>
        val name = promptOptional("Name", u.name, "unchanged")
        val description = promptOptional("Description", u.description, "unchanged")
        promptOptional("Parents (comma-separated)", u.parents.map(_.mkString(", ")), "unchanged") match
          case Some(raw) =>
            topicIds(raw).map { parents =>
              val folder = promptOptional("Mail folder", u.mailFolder, "unchanged")
              u.copy(name = name, description = description, parents = Some(parents), mailFolder = folder)
            }
          case None =>
            val folder = promptOptional("Mail folder", u.mailFolder, "unchanged")
            Right(u.copy(name = name, description = description, parents = None, mailFolder = folder))
      case a: AddFact =>
        for
          statement <- console.editText(a.statement)
          since <- promptDate("Valid since", a.validSince, "none")
          until <- promptDate("Valid until", a.validUntil, "none")
        yield a.copy(statement = statement.trim, validSince = since, validUntil = until)
      case u: UpdateFact =>
        val currentText = u.statement.orElse(executor.kb.facts.find(_.id == u.factId).map(_.statement)).getOrElse("")
        for
          statement <- console.editText(currentText)
          since <- promptDate("Valid since", u.validSince, "unchanged")
          until <- promptDate("Valid until", u.validUntil, "unchanged")
        yield u.copy(statement = Some(statement.trim), validSince = since, validUntil = until)
      case r: RetireFact =>
        promptDate("Last valid day", Some(r.validUntil), "keep")
          .map(until => r.copy(validUntil = until.getOrElse(r.validUntil)))
    edited.flatMap(ProposalValidator.validate(_, executor.kb, folders)) match
      case Right(valid) => valid
      case Left(err) =>
        console.println(s"Edit discarded: $err")
        proposal

  /** Enter keeps the current value. */
  private def prompt(label: String, current: String): String =
    console.readLine(s"$label [$current]: ").map(_.trim).filter(_.nonEmpty).getOrElse(current)

  /** Enter keeps the current value, "-" clears it. */
  private def promptOptional(label: String, current: Option[String], cleared: String): Option[String] =
    console.readLine(s"$label [${current.getOrElse(s"($cleared)")}] ('-' for $cleared): ").map(_.trim) match
      case Some("-")                 => None
      case Some(s) if s.nonEmpty     => Some(s)
      case _                         => current

  private def promptDate(label: String, current: Option[Instant], cleared: String): Either[String, Option[Instant]] =
    promptOptional(s"$label (yyyy-MM-dd)", current.map(Fact.dayOf(_).toString), cleared) match
      case None => Right(None)
      case Some(s) =>
        Try(LocalDate.parse(s)).toEither
          .map(d => Some(Fact.dayStart(d)))
          .left.map(_ => s"'$s' is not a date (expected yyyy-MM-dd)")

  private def topicIds(raw: String): Either[String, Seq[Topic.Id]] =
    val parts = raw.split(",").map(_.trim).filter(_.nonEmpty).toSeq
    val invalid = parts.filter(Topic.parseId(_).isEmpty)
    if invalid.nonEmpty then Left(s"invalid topic id(s): ${invalid.mkString(", ")}")
    else Right(parts.flatMap(Topic.parseId))
