package se.brfparlan.emailassist.llm

import java.time.{Instant, LocalDate}

import scala.util.Try

import se.brfparlan.emailassist.knowledge.{EmailSource, Fact, KnowledgeBase, Topic}
import se.brfparlan.emailassist.model.*

/** Turns Claude's drafts into complete proposals for one email, then validates them. */
object Enrichment:

  /** Valid proposals in review order, plus errors labelled like `newFacts[0]` (the response field and index). */
  def prepare(
      response: ProposalResponse,
      email: EmailMessage,
      kb: KnowledgeBase,
      folders: Seq[String]
  ): (Vector[ActionProposal], Vector[String]) =
    val (labelled, enrichErrors) = toProposals(response, email)
    val (valid, validationErrors) = ProposalValidator.validateAll(labelled, kb, folders)
    (valid, enrichErrors ++ validationErrors)

  def toProposals(response: ProposalResponse, email: EmailMessage): (Vector[(String, ActionProposal)], Vector[String]) =
    val source = Some(EmailSource(email.messageId, Some(email.localDate)))

    def each[A](field: String, drafts: List[A])(f: A => Either[String, ActionProposal]) =
      drafts.zipWithIndex.map((d, i) => s"$field[$i]" -> f(d))

    val all =
      each("replies", response.replies)(r =>
        Right(DraftReply(email.messageId, email.uid, email.folder, r.draftContent, r.reason))
      ) ++
        each("moves", response.moves)(m =>
          Right(MoveToFolder(email.messageId, email.uid, email.folder, m.destinationFolder.trim, m.reason, m.markAsRead))
        ) ++
        each("deletes", response.deletes)(d =>
          Right(DeleteMessage(email.messageId, email.uid, email.folder, d.reason))
        ) ++
        each("newTopics", response.newTopics)(t =>
          Right(AddTopic(topicId(t.id), t.name, t.description, t.parents.map(topicId), present(t.mailFolder), t.reason, source))
        ) ++
        each("topicUpdates", response.topicUpdates)(u =>
          Right(UpdateTopic(
            topicId(u.topicId),
            present(u.name),
            present(u.description),
            u.parents.filter(_.nonEmpty).map(_.map(topicId)),
            present(u.mailFolder),
            u.reason,
            source
          ))
        ) ++
        each("newFacts", response.newFacts)(f =>
          for
            since <- date("validSince", f.validSince)
            until <- date("validUntil", f.validUntil)
          yield AddFact(topicId(f.topicId), f.statement, since, until, f.reason, source)
        ) ++
        each("factUpdates", response.factUpdates)(u =>
          for
            since <- date("validSince", u.validSince)
            until <- date("validUntil", u.validUntil)
          yield UpdateFact(u.factId.trim, present(u.statement), since, until, u.reason, source)
        ) ++
        each("factRetirements", response.factRetirements)(r =>
          date("validUntil", r.validUntil).map(until =>
            RetireFact(r.factId.trim, until.getOrElse(Fact.dayStart(email.localDate)), r.reason, source)
          )
        )

    (
      all.collect { case (label, Right(p)) => label -> p }.toVector,
      all.collect { case (label, Left(e)) => s"$label: $e" }.toVector
    )

  /** Valid ids are kept as they are; anything else is turned into one, consistently across a response. */
  private def topicId(raw: String): Topic.Id =
    Topic.parseId(raw.trim).getOrElse(Topic.makeId(raw))

  private def present(value: Option[String]): Option[String] = value.map(_.trim).filter(_.nonEmpty)

  private def date(field: String, value: Option[String]): Either[String, Option[Instant]] =
    present(value) match
      case None => Right(None)
      case Some(s) =>
        Try(LocalDate.parse(s)).toEither
          .map(d => Some(Fact.dayStart(d)))
          .left.map(_ => s"$field '$s' is not a date (expected yyyy-MM-dd)")
