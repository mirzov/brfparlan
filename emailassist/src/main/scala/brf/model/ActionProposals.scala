package se.brfparlan.emailassist.model

import java.time.Instant

import io.circe.{Codec, Encoder}
import io.circe.derivation.{Configuration, ConfiguredCodec}

import se.brfparlan.emailassist.knowledge.{EmailSource, Topic, given}

sealed trait ActionProposal:
  def reason: String

object ActionProposal:
  private given Configuration = Configuration.default.withDiscriminator("$type")

  /** Flat objects with a `"$type"` field; unset optional fields are left out. */
  given Codec.AsObject[ActionProposal] =
    val derived = ConfiguredCodec.derived[ActionProposal]
    Codec.AsObject.from(
      derived,
      Encoder.AsObject.instance(p => derived.encodeObject(p).mapValues(_.deepDropNullValues).filter(!_._2.isNull))
    )

  /** Review order: topic actions, fact actions, reply drafts, then moves and deletes. Drafts come
    * before moves because saving a draft looks the message up in its source folder.
    */
  def reviewRank(proposal: ActionProposal): Int = proposal match
    case _: AddTopic | _: UpdateTopic                 => 0
    case _: AddFact | _: UpdateFact | _: RetireFact   => 1
    case _: DraftReply                                => 2
    case _: MoveToFolder | _: DeleteMessage           => 3

sealed trait MailAction extends ActionProposal:
  def messageId: String
  def uid: Long
  def sourceFolder: String

final case class MoveToFolder(
    messageId: String,
    uid: Long,
    sourceFolder: String,
    destinationFolder: String,
    reason: String,
    markAsRead: Boolean
) extends MailAction

final case class DraftReply(
    messageId: String,
    uid: Long,
    sourceFolder: String,
    draftContent: String,
    reason: String
) extends MailAction

final case class DeleteMessage(
    messageId: String,
    uid: Long,
    sourceFolder: String,
    reason: String
) extends MailAction

sealed trait KnowledgeAction extends ActionProposal:
  /** The email that triggered the proposal. */
  def source: Option[EmailSource]

final case class AddTopic(
    id: Topic.Id,
    name: String,
    description: String,
    parents: Seq[Topic.Id],
    mailFolder: Option[String],
    reason: String,
    source: Option[EmailSource]
) extends KnowledgeAction

/** `None` fields are left unchanged. Topic ids are immutable because facts reference them. */
final case class UpdateTopic(
    topicId: Topic.Id,
    name: Option[String],
    description: Option[String],
    parents: Option[Seq[Topic.Id]],
    mailFolder: Option[String],
    reason: String,
    source: Option[EmailSource]
) extends KnowledgeAction

/** The fact id is assigned when the proposal is accepted. */
final case class AddFact(
    topicId: Topic.Id,
    statement: String,
    validSince: Option[Instant],
    validUntil: Option[Instant],
    reason: String,
    source: Option[EmailSource]
) extends KnowledgeAction

/** `None` fields are left unchanged. */
final case class UpdateFact(
    factId: String,
    statement: Option[String],
    validSince: Option[Instant],
    validUntil: Option[Instant],
    reason: String,
    source: Option[EmailSource]
) extends KnowledgeAction

final case class RetireFact(
    factId: String,
    validUntil: Instant,
    reason: String,
    source: Option[EmailSource]
) extends KnowledgeAction

/** What the operator decided about a proposal. */
enum Verdict(val label: String):
  case Accepted extends Verdict("accepted")
  case Discarded extends Verdict("discarded")
  case Postponed extends Verdict("postponed")

final case class Decided(proposal: ActionProposal, verdict: Verdict)
