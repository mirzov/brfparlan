package se.brfparlan.emailassist.knowledge

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths, StandardCopyOption}

import scala.collection.mutable
import scala.util.control.NonFatal

import io.circe.{Decoder, Json}
import io.circe.parser.{decode, parse}
import io.circe.syntax.*

case class KnowledgeBase(topics: Seq[Topic], facts: Seq[Fact]):
  lazy val taxonomy: Taxonomy = Taxonomy(topics)

object KnowledgeBase:
  val empty: KnowledgeBase = KnowledgeBase(Nil, Nil)

/** File-based store for the knowledge base: `topics.json` and `facts.json` in `dir`.
  *
  * Meant to be loaded into memory once, worked on, and saved back in one go.
  * Saving stages every changed file as a `.tmp` sibling before atomically moving
  * any of them into place, so a failure while serializing or writing leaves the
  * existing files untouched. Files whose JSON content is unchanged are not rewritten.
  */
final class KnowledgeStore(dir: Path = KnowledgeStore.DefaultDir):

  val topicsFile: Path = dir.resolve("topics.json")
  val factsFile: Path = dir.resolve("facts.json")

  /** Missing files are treated as empty collections. */
  def load(): Either[String, KnowledgeBase] =
    for
      topics <- readFile[Seq[Topic]](topicsFile)
      facts <- readFile[Seq[Fact]](factsFile)
      kb = KnowledgeBase(topics.getOrElse(Nil), facts.getOrElse(Nil))
      _ <- KnowledgeStore.validate(kb)
    yield kb

  def save(kb: KnowledgeBase): Either[String, Unit] =
    KnowledgeStore.validate(kb).flatMap { _ =>
      // Topics go first so that facts never land on disk before the topics they reference.
      writeAtomically(Seq(
        topicsFile -> kb.topics.asJson,
        factsFile -> kb.facts.asJson.deepDropNullValues
      ))
    }

  private def readFile[A: Decoder](file: Path): Either[String, Option[A]] =
    if !Files.exists(file) then Right(None)
    else
      try decode[A](Files.readString(file, StandardCharsets.UTF_8))
        .map(Some(_))
        .left.map(e => s"failed to read $file: ${e.getMessage}")
      catch case NonFatal(e) => Left(s"failed to read $file: ${e.getMessage}")

  private def writeAtomically(contents: Seq[(Path, Json)]): Either[String, Unit] =
    var staged = Vector.empty[(Path, Path)]
    try
      Files.createDirectories(dir)
      for (file, json) <- contents if !hasContent(file, json) do
        val tmp = file.resolveSibling(file.getFileName.toString + ".tmp")
        Files.writeString(tmp, json.spaces2 + "\n", StandardCharsets.UTF_8)
        staged :+= (tmp -> file)
      for (tmp, file) <- staged do
        Files.move(tmp, file, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      Right(())
    catch
      case e: IOException => Left(s"failed to save knowledge base in $dir: ${e.getMessage}")
    finally
      staged.foreach((tmp, _) => Files.deleteIfExists(tmp))

  private def hasContent(file: Path, json: Json): Boolean =
    Files.exists(file) && parse(Files.readString(file, StandardCharsets.UTF_8)).toOption.contains(json)

end KnowledgeStore

object KnowledgeStore:
  val DefaultDir: Path = Paths.get(".brf")

  def validate(kb: KnowledgeBase): Either[String, Unit] =
    def duplicates(ids: Seq[String]): Seq[String] =
      ids.groupBy(identity).collect { case (id, occurrences) if occurrences.size > 1 => id }.toSeq.sorted

    val topicIds = kb.topics.map(_.id).toSet
    val roots = kb.topics.filter(_.parents.isEmpty).map(_.id)
    val problems =
      duplicates(kb.topics.map(_.id)).map(id => s"duplicate topic id '$id'") ++
      kb.topics.flatMap(t => t.parents.filterNot(topicIds).map(p => s"topic '${t.id}' has unknown parent '$p'")) ++
      (if kb.topics.isEmpty || roots.size == 1 then Nil
       else if roots.isEmpty then List("there is no root topic (a topic without parents)")
       else List(s"there must be exactly one root topic, found ${roots.mkString("'", "', '", "'")}")) ++
      findCycle(kb.topics).map(cycle => s"topic parents form a cycle: ${cycle.mkString(" → ")}") ++
      duplicates(kb.facts.map(_.id)).map(id => s"duplicate fact id '$id'") ++
      kb.facts.filterNot(f => topicIds(f.topicId)).map(f => s"fact '${f.id}' refers to unknown topic '${f.topicId}'")

    if problems.isEmpty then Right(()) else Left(problems.mkString("invalid knowledge base: ", "; ", ""))

  /** A path `a → parent → … → a` if following parents ever returns to a topic. */
  private def findCycle(topics: Seq[Topic]): Option[List[Topic.Id]] =
    val parentsOf = topics.map(t => t.id -> t.parents).toMap
    val finished = mutable.Set.empty[Topic.Id]
    // `path` holds the topics currently being visited, most recent first.
    def visit(id: Topic.Id, path: List[Topic.Id]): Option[List[Topic.Id]] =
      if path.contains(id) then Some((id :: path.takeWhile(_ != id).reverse) :+ id)
      else if finished(id) then None
      else
        val found = parentsOf.getOrElse(id, Nil).iterator.map(visit(_, id :: path)).collectFirst { case Some(c) => c }
        finished += id
        found
    topics.iterator.map(t => visit(t.id, Nil)).collectFirst { case Some(c) => c }
