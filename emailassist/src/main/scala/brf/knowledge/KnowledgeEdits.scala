package se.brfparlan.emailassist.knowledge

import java.time.Instant

import se.brfparlan.emailassist.model.{AddFact, AddTopic, KnowledgeAction, RetireFact, UpdateFact, UpdateTopic}

/** Pure application of accepted knowledge actions. Facts are never deleted, only retired. */
object KnowledgeEdits:

  def apply(kb: KnowledgeBase, action: KnowledgeAction): Either[String, KnowledgeBase] =
    val edited = action match
      case a: AddTopic    => addTopic(kb, a)
      case u: UpdateTopic => updateTopic(kb, u)
      case a: AddFact     => addFact(kb, a)
      case u: UpdateFact  => updateFact(kb, u)
      case r: RetireFact  => retireFact(kb, r)
    edited.flatMap(updated => KnowledgeStore.validate(updated).map(_ => updated))

  private val FactId = "f(\\d+)".r

  /** Fact ids are short and sequential: `f1`, `f2`, … */
  def nextFactId(kb: KnowledgeBase): String =
    val highest = kb.facts.collect { case Fact(FactId(n), _, _, _, _, _) => n.toIntOption.getOrElse(0) }.maxOption
    s"f${highest.getOrElse(0) + 1}"

  private def addTopic(kb: KnowledgeBase, a: AddTopic): Either[String, KnowledgeBase] =
    if kb.topics.exists(_.id == a.id) then Left(s"topic '${a.id}' already exists")
    else if a.parents.isEmpty && kb.topics.nonEmpty then Left(s"new topic '${a.id}' needs at least one parent")
    else Right(kb.copy(topics = kb.topics :+ Topic(a.id, a.name.trim, a.description.trim, a.parents, a.mailFolder)))

  private def updateTopic(kb: KnowledgeBase, u: UpdateTopic): Either[String, KnowledgeBase] =
    for
      topic <- kb.topics.find(_.id == u.topicId).toRight(s"unknown topic '${u.topicId}'")
      updated = Topic(
        topic.id,
        u.name.map(_.trim).getOrElse(topic.name),
        u.description.map(_.trim).getOrElse(topic.description),
        u.parents.getOrElse(topic.parents),
        u.mailFolder.orElse(topic.mailFolder)
      )
      _ <- Either.cond(!sameTopic(updated, topic), (), s"the update does not change topic '${u.topicId}'")
    yield kb.copy(topics = kb.topics.map(t => if t.id == topic.id then updated else t))

  private def addFact(kb: KnowledgeBase, a: AddFact): Either[String, KnowledgeBase] =
    for
      _ <- Either.cond(kb.topics.exists(_.id == a.topicId), (), s"unknown topic '${a.topicId}'")
      _ <- nonEmptyStatement(a.statement)
      fact = Fact(nextFactId(kb), a.topicId, a.statement.trim, a.validSince, a.validUntil, a.source)
      _ <- validityOrder(fact)
    yield kb.copy(facts = kb.facts :+ fact)

  private def updateFact(kb: KnowledgeBase, u: UpdateFact): Either[String, KnowledgeBase] =
    for
      fact <- findFact(kb, u.factId)
      _ <- u.statement.fold(Right(()))(nonEmptyStatement)
      updated = fact.copy(
        statement = u.statement.map(_.trim).getOrElse(fact.statement),
        validSince = u.validSince.orElse(fact.validSince),
        validUntil = u.validUntil.orElse(fact.validUntil)
      )
      _ <- Either.cond(updated != fact, (), s"the update does not change fact '${u.factId}'")
      _ <- validityOrder(updated)
    yield replaceFact(kb, updated.copy(provenance = u.source.orElse(fact.provenance)))

  private def retireFact(kb: KnowledgeBase, r: RetireFact): Either[String, KnowledgeBase] =
    for
      fact <- findFact(kb, r.factId)
      updated = fact.copy(validUntil = Some(r.validUntil))
      _ <- validityOrder(updated)
    yield replaceFact(kb, updated)

  private def findFact(kb: KnowledgeBase, id: String): Either[String, Fact] =
    kb.facts.find(_.id == id).toRight(s"unknown fact '$id'")

  private def replaceFact(kb: KnowledgeBase, fact: Fact): KnowledgeBase =
    kb.copy(facts = kb.facts.map(f => if f.id == fact.id then fact else f))

  private def nonEmptyStatement(statement: String): Either[String, Unit] =
    Either.cond(statement.trim.nonEmpty, (), "the fact statement must not be empty")

  private def validityOrder(fact: Fact): Either[String, Unit] =
    validityOrder(fact.validSince, fact.validUntil)

  def validityOrder(since: Option[Instant], until: Option[Instant]): Either[String, Unit] =
    since.zip(until) match
      case Some((s, u)) if u.isBefore(s) =>
        Left(s"validUntil ${Fact.dayOf(u)} is before validSince ${Fact.dayOf(s)}")
      case _ => Right(())

  private def sameTopic(a: Topic, b: Topic): Boolean =
    (a.id, a.name, a.description, a.parents, a.mailFolder) == (b.id, b.name, b.description, b.parents, b.mailFolder)
