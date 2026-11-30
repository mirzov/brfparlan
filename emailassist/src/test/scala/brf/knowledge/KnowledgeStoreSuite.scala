package se.brfparlan.emailassist.knowledge

import java.net.URI
import java.nio.file.{Files, Path}
import java.time.{Instant, LocalDate}

import scala.jdk.CollectionConverters.*

class KnowledgeStoreSuite extends munit.FunSuite:

  private val topicsJson =
    """[
      |    {
      |        "id": "parlan",
      |        "name": "BRF Pärlan i Lund",
      |        "description": "Bostadsrättsföreningen Pärlan i Lund, Sverige",
      |        "parents": []
      |    },
      |    {
      |        "id": "allmant",
      |        "name": "Allmänt",
      |        "description": "Allmän information om BRF Pärlan i Lund",
      |        "parents": ["parlan"]
      |    }
      |]""".stripMargin

  private val allmant = Topic.parseId("allmant").get

  private val facts = Seq(
    Fact("f1", allmant, "Föreningen har 120 lägenheter", None, None, None),
    Fact(
      "f2", allmant, "Avgiften höjs med 5 %",
      Some(Instant.parse("2026-01-01T00:00:00Z")), None,
      Some(BoardMeeting(7, Some(LocalDate.of(2025, 11, 3))))
    ),
    Fact("f3", allmant, "Från e-post", None, Some(Instant.parse("2027-01-01T00:00:00Z")),
      Some(EmailSource("<m1@proton.me>", None))),
    Fact("f4", allmant, "Från webben", None, None,
      Some(WebPage(URI("https://brfparlan.se/info").toURL, Some(LocalDate.of(2025, 1, 2)))))
  )

  private def tempDir(): Path = Files.createTempDirectory("knowledge-test").resolve("nested")

  private def withTopics(): Path =
    val dir = tempDir()
    Files.createDirectories(dir)
    Files.writeString(dir.resolve("topics.json"), topicsJson)
    dir

  test("missing directory loads as an empty knowledge base") {
    assertEquals(KnowledgeStore(tempDir()).load(), Right(KnowledgeBase.empty))
  }

  test("reads the existing topics.json format; missing facts file means no facts") {
    val kb = KnowledgeStore(withTopics()).load().fold(fail(_), identity)
    assertEquals(kb.topics.map(_.id), Seq("parlan", "allmant"))
    assertEquals(kb.topics.head.name, "BRF Pärlan i Lund")
    assertEquals(kb.facts, Nil)
    assertEquals(kb.taxonomy.top.allmant.name, "Allmänt")
  }

  test("save then load round-trips topics and facts, leaving no staging files") {
    val dir = withTopics()
    val store = KnowledgeStore(dir)
    val loaded = store.load().fold(fail(_), identity)
    val extra = Topic(Topic.makeId("maklarinfo"), "Mäklarinformation", "Information för mäklare", Seq(allmant),
      Some("Folders/BrfPärlan/Mäklare"))
    assertEquals(store.save(loaded.copy(topics = loaded.topics :+ extra, facts = facts)), Right(()))

    val reloaded = KnowledgeStore(dir).load().fold(fail(_), identity)
    assertEquals(reloaded.facts, facts)
    assertEquals(reloaded.topics.map(t => (t.id, t.name, t.description, t.parents, t.mailFolder)),
      (loaded.topics :+ extra).map(t => (t.id, t.name, t.description, t.parents, t.mailFolder)))
    assertEquals(Files.list(dir).iterator.asScala.map(_.getFileName.toString).toSet,
      Set("topics.json", "facts.json"))
    assert(!Files.readString(dir.resolve("facts.json")).contains("null"), "None fields should be omitted")
  }

  test("unchanged topics file is not rewritten") {
    val dir = withTopics()
    val store = KnowledgeStore(dir)
    val kb = store.load().fold(fail(_), identity)
    assertEquals(store.save(kb.copy(facts = facts)), Right(()))
    assertEquals(Files.readString(dir.resolve("topics.json")), topicsJson)
  }

  test("save rejects dangling and duplicate references without touching files") {
    val dir = withTopics()
    val store = KnowledgeStore(dir)
    val kb = store.load().fold(fail(_), identity)
    val dangling = facts.head.copy(id = "f9", topicId = Topic.makeId("okand"))
    val result = store.save(kb.copy(topics = kb.topics :+ kb.topics.head, facts = facts :+ facts.head :+ dangling))
    val error = result.left.getOrElse(fail("expected a Left"))
    assert(error.contains("duplicate topic id 'parlan'"), error)
    assert(error.contains("duplicate fact id 'f1'"), error)
    assert(error.contains("fact 'f9' refers to unknown topic 'okand'"), error)
    assertEquals(Files.readString(dir.resolve("topics.json")), topicsJson)
    assert(!Files.exists(dir.resolve("facts.json")))
  }

  test("load fails on facts referring to unknown topics") {
    val dir = withTopics()
    Files.writeString(dir.resolve("facts.json"),
      """[{"id": "f1", "topicId": "okand", "statement": "x"}]""")
    assert(KnowledgeStore(dir).load().left.exists(_.contains("unknown topic 'okand'")))
  }

  test("corrupt file produces a Left instead of throwing") {
    val dir = withTopics()
    Files.writeString(dir.resolve("facts.json"), "{not json")
    assert(KnowledgeStore(dir).load().isLeft)
  }

  test("validate requires exactly one root topic") {
    def topic(id: String, parents: String*) =
      Topic(Topic.makeId(id), id, id, parents.map(Topic.makeId))
    val twoRoots = KnowledgeStore.validate(KnowledgeBase(Seq(topic("a"), topic("b")), Nil))
    assert(twoRoots.left.exists(_.contains("exactly one root topic, found 'a', 'b'")), twoRoots)
    assertEquals(KnowledgeStore.validate(KnowledgeBase(Seq(topic("a"), topic("b", "a")), Nil)), Right(()))
  }

  test("validate rejects parent cycles") {
    def topic(id: String, parents: String*) =
      Topic(Topic.makeId(id), id, id, parents.map(Topic.makeId))
    val cycle = KnowledgeStore.validate(KnowledgeBase(Seq(topic("a"), topic("b", "c"), topic("c", "b")), Nil))
    assert(cycle.left.exists(_.contains("topic parents form a cycle: b → c → b")), cycle)
    val noRoot = KnowledgeStore.validate(KnowledgeBase(Seq(topic("a", "b"), topic("b", "a")), Nil))
    assert(noRoot.left.exists(e => e.contains("no root topic") && e.contains("cycle")), noRoot)
    val diamond = Seq(topic("a"), topic("b", "a"), topic("c", "a"), topic("d", "b", "c"))
    assertEquals(KnowledgeStore.validate(KnowledgeBase(diamond, Nil)), Right(()))
  }

end KnowledgeStoreSuite
