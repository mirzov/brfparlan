package se.brfparlan.emailassist

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.{Instant, LocalDate}

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

import io.circe.Decoder
import io.circe.parser.decode

import se.brfparlan.emailassist.execution.*
import se.brfparlan.emailassist.knowledge.*
import se.brfparlan.emailassist.llm.*
import se.brfparlan.emailassist.model.*

/** Shared sample data and fakes for the test suites. */
object TestData:

  def id(s: String): Topic.Id = Topic.parseId(s).getOrElse(throw IllegalArgumentException(s"bad topic id $s"))

  def day(s: String): Instant = Fact.dayStart(LocalDate.parse(s))

  val LaddningFolder = "Folders/BrfPärlan/Tekniker/Laddning"
  val TeknikerFolder = "Folders/BrfPärlan/Tekniker"
  val Folders: List[String] =
    List("INBOX", "Drafts", "Trash", "Folders/BrfPärlan", TeknikerFolder, LaddningFolder, "Folders/BrfPärlan/Ekonomi")

  val kb: KnowledgeBase = KnowledgeBase(
    topics = Seq(
      Topic(id("parlan"), "BRF Pärlan i Lund", "Föreningen", Nil),
      Topic(id("allmant"), "Allmänt", "Allmän information", Seq(id("parlan"))),
      Topic(id("tekniker"), "Teknik", "Fastighetens teknik", Seq(id("parlan")), Some(TeknikerFolder)),
      Topic(id("laddning"), "Elbilsladdning", "Laddstolpar och Virta", Seq(id("tekniker"))),
      Topic(id("maklarinfo"), "Mäklarinformation", "Information för mäklare", Seq(id("allmant")))
    ),
    facts = Seq(
      Fact("f1", id("laddning"), "Laddning sker via Virta-appen.", None, None, None),
      Fact("f2", id("allmant"), "Föreningen har 120 lägenheter.", None, None, None)
    )
  )

  def email(n: Int, folder: String = "INBOX", date: String = "2026-11-02T09:00:00Z"): EmailMessage =
    EmailMessage(
      folder = folder,
      uid = 100L + n,
      messageId = s"m$n@example.se",
      subject = s"Fråga $n",
      from = "boende@example.se",
      to = List("styrelsen@brfparlan.se"),
      date = Instant.parse(date),
      body = s"Hej! Fråga nummer $n."
    )

  def tempDir(prefix: String): Path = Files.createTempDirectory(prefix)

  def readJsonLines[A: Decoder](file: Path): List[A] =
    if !Files.exists(file) then Nil
    else Files.readAllLines(file, StandardCharsets.UTF_8).asScala.toList.map(l => decode[A](l).fold(throw _, identity))

  class FakeMailbox(emails: Seq[EmailMessage] = Nil, folders: List[String] = Folders, failing: Set[String] = Set.empty)
      extends Mailbox:
    val executed = mutable.Buffer.empty[MailAction]
    def listFolders() = Right(folders)
    def listHeaders(folder: String, since: Option[LocalDate]) =
      Right(
        emails.toList
          .filter(e => MailFolders.same(e.folder, folder) && since.forall(d => !e.localDate.isBefore(d)))
          .sortBy(_.date)
          .map(e => MessageHeader(e.uid, e.messageId, e.date, e.from, e.subject))
      )
    def getByUid(folder: String, uid: Long) =
      emails.find(e => e.uid == uid && MailFolders.same(e.folder, folder)).toRight(s"uid $uid not found")
    def describe(a: MailAction) = Right(MessageSummary(s"Subject ${a.messageId}", "boende@example.se", "today"))
    def execute(a: MailAction) =
      if failing(a.messageId) then Left("boom")
      else
        executed += a
        Right("ok")

  /** Answers prompts from `inputs` (None once they run out) and editor calls from `edits`. */
  class ScriptedConsole(inputs: String*)(edits: String*) extends ReviewConsole:
    private val queue = mutable.Queue(inputs*)
    private val editQueue = mutable.Queue(edits*)
    val output = mutable.Buffer.empty[String]
    val prompts = mutable.Buffer.empty[String]
    def println(line: String) = output += line
    def readLine(prompt: String) =
      prompts += prompt
      Option.when(queue.nonEmpty)(queue.dequeue())
    def editText(initial: String) = Right(if editQueue.nonEmpty then editQueue.dequeue() else initial)
    def unread: Int = queue.size
    def printed(fragment: String): Boolean = output.exists(_.contains(fragment))

  class FakeAssistant(
      classifyWith: ClassifyRequest => Either[String, Classification],
      proposeWith: ProposeRequest => Either[String, ProposalResponse]
  ) extends Assistant:
    val classifyRequests = mutable.Buffer.empty[ClassifyRequest]
    val proposeRequests = mutable.Buffer.empty[ProposeRequest]
    def classify(r: ClassifyRequest) =
      classifyRequests += r
      classifyWith(r).map(Assisted(_, TokenUsage(10, 1, 0, 0)))
    def propose(r: ProposeRequest) =
      proposeRequests += r
      proposeWith(r).map(Assisted(_, TokenUsage(100, 20, 50, 5)))

  def classification(ids: String*): Classification = Classification(ids.toList, "En fråga.", noFittingTopic = false)

  /** Everything the loop needs, backed by a temporary `.brf` directory. */
  final class TestEnv(
      val console: ScriptedConsole,
      initial: KnowledgeBase = kb,
      emails: Seq[EmailMessage] = Nil,
      failing: Set[String] = Set.empty
  ):
    val dir: Path = tempDir("brf-test")
    val store: KnowledgeStore = KnowledgeStore(dir)
    assert(store.save(initial).isRight)
    val mailbox = FakeMailbox(emails, failing = failing)
    val executor = ActionExecutor(mailbox, store, initial, Folders)
    val staging = StagingManager(dir.resolve("pending_actions.json"))
    val archiveFile: Path = dir.resolve("processed_actions.jsonl")
    val ledger = ProcessedLedger(dir.resolve("processed_emails.jsonl"))
    val review = ReviewLoop(mailbox, executor, staging, ActionArchive(archiveFile), console, Folders)

    def loop(assistant: Assistant, mode: Mode = Mode.Triage): EmailLoop =
      EmailLoop(mode, mailbox, assistant, executor, review, ledger, console, Folders)

    def archived: List[(String, ActionProposal)] =
      readJsonLines[ArchivedAction](archiveFile).map(a => a.decision -> a.proposal)

    def pending: Vector[ActionProposal] = staging.readAll().fold(err => throw AssertionError(err), identity)

    def savedKb: KnowledgeBase = store.load().fold(err => throw AssertionError(err), identity)
