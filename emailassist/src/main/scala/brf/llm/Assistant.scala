package se.brfparlan.emailassist.llm

import se.brfparlan.emailassist.knowledge.{KnowledgeBase, SelectedContext}
import se.brfparlan.emailassist.model.{Decided, EmailMessage, Mode, TokenUsage}

final case class Assisted[A](value: A, usage: TokenUsage)

final case class ClassifyRequest(
    mode: Mode,
    kb: KnowledgeBase,
    email: EmailMessage,
    operatorComments: Seq[String]
)

/** An earlier response that had invalid proposals, to be corrected in one more round. */
final case class Retry(previous: ProposalResponse, errors: Seq[String])

final case class ProposeRequest(
    mode: Mode,
    kb: KnowledgeBase,
    folders: Seq[String],
    email: EmailMessage,
    classification: Classification,
    context: SelectedContext,
    handled: Seq[Decided],
    operatorComments: Seq[String],
    retry: Option[Retry] = None
)

/** The two structured-output requests made for every email. */
trait Assistant:
  def classify(request: ClassifyRequest): Either[String, Assisted[Classification]]
  def propose(request: ProposeRequest): Either[String, Assisted[ProposalResponse]]
