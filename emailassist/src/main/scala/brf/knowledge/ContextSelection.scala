package se.brfparlan.emailassist.knowledge

import java.time.LocalDate

import scala.collection.mutable

/** What the proposal request gets to see about the knowledge base for one email. */
final case class SelectedContext(
    selected: Seq[Topic],
    /** The selected topics and all their ancestors, in knowledge base order. */
    topics: Seq[Topic],
    facts: Seq[Fact],
    /** For each selected topic: its own mail folder, or that of its nearest ancestor that has one. */
    candidateFolders: Seq[(Topic.Id, String)]
)

object ContextSelection:

  def select(kb: KnowledgeBase, topicIds: Seq[Topic.Id], emailDate: LocalDate): SelectedContext =
    val selected = kb.topics.filter(t => topicIds.contains(t.id))
    // The root is an ancestor of every topic; including it explicitly matters when nothing fits.
    val roots = kb.topics.filter(_.parents.isEmpty).map(_.id)
    val topics = withAncestors(kb, selected.map(_.id) ++ roots)
    val ids = topics.map(_.id).toSet
    SelectedContext(
      selected = selected,
      topics = topics,
      facts = kb.facts.filter(f => ids(f.topicId) && isCurrent(f, emailDate)),
      candidateFolders = selected.flatMap(t => candidateFolder(kb, t.id).map(t.id -> _))
    )

  /** The given topics plus every topic reachable through parents, in knowledge base order. */
  def withAncestors(kb: KnowledgeBase, topicIds: Seq[Topic.Id]): Seq[Topic] =
    val parentsOf = kb.topics.map(t => t.id -> t.parents).toMap
    val reached = mutable.Set.empty[Topic.Id]
    def visit(id: Topic.Id): Unit =
      if reached.add(id) then parentsOf.getOrElse(id, Nil).foreach(visit)
    topicIds.foreach(visit)
    kb.topics.filter(t => reached(t.id))

  /** Facts that expired before the email's date are left out; future-dated ones are kept. */
  def isCurrent(fact: Fact, date: LocalDate): Boolean =
    fact.validUntil.forall(until => !Fact.dayOf(until).isBefore(date))

  /** Breadth-first through the parents, so the nearest ancestor with a folder wins. */
  def candidateFolder(kb: KnowledgeBase, topicId: Topic.Id): Option[String] =
    val byId = kb.topics.map(t => t.id -> t).toMap
    val seen = mutable.Set.empty[Topic.Id]
    val queue = mutable.Queue(topicId)
    var found = Option.empty[String]
    while found.isEmpty && queue.nonEmpty do
      val id = queue.dequeue()
      if seen.add(id) then
        byId.get(id).foreach { t =>
          found = t.mailFolder
          queue ++= t.parents
        }
    found

  /** `parlan › allmant › maklarinfo`, following the first parent of each topic. */
  def topicPath(kb: KnowledgeBase, topicId: Topic.Id): String =
    val byId = kb.topics.map(t => t.id -> t).toMap
    @scala.annotation.tailrec
    def up(id: Topic.Id, path: List[Topic.Id]): List[Topic.Id] =
      byId.get(id).flatMap(_.parents.headOption) match
        case Some(parent) if !path.contains(parent) => up(parent, parent :: path)
        case _                                      => path
    up(topicId, List(topicId)).mkString(" › ")

  /** An indented tree. A topic with several parents is listed in full under the first one only. */
  def renderTaxonomy(kb: KnowledgeBase): String =
    val children = kb.topics.flatMap(t => t.parents.map(_ -> t)).groupMap(_._1)(_._2)
    val rendered = mutable.Set.empty[Topic.Id]
    val lines = mutable.Buffer.empty[String]
    def render(topic: Topic, depth: Int): Unit =
      val indent = "  " * depth
      if rendered.add(topic.id) then
        lines += s"$indent- ${topicLine(topic)}"
        children.getOrElse(topic.id, Nil).foreach(render(_, depth + 1))
      else lines += s"$indent- ${topic.id} (se ovan)"
    kb.topics.filter(_.parents.isEmpty).foreach(render(_, 0))
    if lines.isEmpty then "(inga ämnen)" else lines.mkString("\n")

  def topicLine(topic: Topic): String =
    s"${topic.id}: ${topic.name} — ${topic.description}" + topic.mailFolder.fold("")(f => s" [mapp: $f]")

  def renderFact(fact: Fact): String =
    val validity = List(
      fact.validSince.map(d => s"giltig från ${Fact.dayOf(d)}"),
      fact.validUntil.map(d => s"giltig till ${Fact.dayOf(d)}")
    ).flatten
    s"[${fact.id}] ${fact.statement}" + (if validity.isEmpty then "" else validity.mkString(" (", ", ", ")"))
