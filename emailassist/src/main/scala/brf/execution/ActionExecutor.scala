package se.brfparlan.emailassist.execution

import se.brfparlan.emailassist.knowledge.{Fact, KnowledgeBase, KnowledgeEdits, KnowledgeStore}
import se.brfparlan.emailassist.model.*

/** Carries out accepted proposals. Holds the in-memory knowledge base, which is saved after every
  * accepted knowledge action so that the next email already benefits from it.
  */
final class ActionExecutor(mailbox: Mailbox, store: KnowledgeStore, initial: KnowledgeBase, folders: Seq[String]):

  private var current = initial

  def kb: KnowledgeBase = current

  /** Performs the action and returns a short description of what was done. */
  def execute(proposal: ActionProposal): Either[String, String] = proposal match
    case m: MailAction => mailbox.execute(m)
    case k: KnowledgeAction =>
      for
        _ <- ProposalValidator.validate(k, current, folders)
        updated <- KnowledgeEdits(current, k)
        _ <- store.save(updated)
      yield
        val before = current
        current = updated
        k match
          case a: AddTopic    => s"added topic '${a.id}'"
          case u: UpdateTopic => s"updated topic '${u.topicId}'"
          case _: AddFact     => s"added fact ${KnowledgeEdits.nextFactId(before)}"
          case u: UpdateFact  => s"updated fact ${u.factId}"
          case r: RetireFact  => s"retired fact ${r.factId} as of ${Fact.dayOf(r.validUntil)}"
