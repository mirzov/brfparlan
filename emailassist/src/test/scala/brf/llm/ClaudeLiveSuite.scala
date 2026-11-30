package se.brfparlan.emailassist.llm

import scala.concurrent.duration.*

import se.brfparlan.emailassist.TestData.*
import se.brfparlan.emailassist.knowledge.{ContextSelection, Topic}
import se.brfparlan.emailassist.model.Mode

/** Opt-in (BRF_LIVE_TESTS=1 and ANTHROPIC_API_KEY): one synthetic email through both Claude calls. */
class ClaudeLiveSuite extends munit.FunSuite:

  override def munitIgnore: Boolean =
    !sys.env.get("BRF_LIVE_TESTS").contains("1") || !sys.env.contains("ANTHROPIC_API_KEY")

  override val munitTimeout: Duration = 5.minutes

  private val mail = email(1).copy(
    subject = "Anmälan till elbilsladdning",
    body = """Hej!
             |Jag har flyttat in i lägenhet 1203 och vill börja ladda min elbil i garaget.
             |Hur gör jag för att komma igång?
             |Vänliga hälsningar, Anna""".stripMargin
  )

  test("classification and proposals: the schemas are accepted and responses decode") {
    val prompts = Prompts.load().fold(fail(_), identity)
    val claude = ClaudeAssistant.fromEnv(prompts, ClaudeSettings.fromEnv(sys.env)).fold(fail(_), identity)
    try
      val classified = claude.classify(ClassifyRequest(Mode.Triage, kb, mail, Nil)).fold(fail(_), identity)
      println(s"classification: ${classified.value}; ${classified.usage.describe}")
      val ids = classified.value.topicIds.flatMap(Topic.parseId)
      assert(ids.forall(i => kb.topics.exists(_.id == i)))

      val request = ProposeRequest(Mode.Triage, kb, Folders, mail, classified.value,
        ContextSelection.select(kb, ids, mail.localDate), Nil, Nil)
      val first = claude.propose(request).fold(fail(_), identity)
      val (valid, errors) = Enrichment.prepare(first.value, mail, kb, Folders)
      println(s"proposals: ${valid.mkString("\n  ", "\n  ", "")}\nerrors: $errors\nnotes: ${first.value.notes}")
      println(s"first proposal call: ${first.usage.describe}")

      // Caching needs a minimum prefix length per model, so the hit is reported rather than asserted.
      val second = claude.propose(request).fold(fail(_), identity)
      println(s"second proposal call: ${second.usage.describe}")

      val learned = claude.propose(request.copy(mode = Mode.Learn)).fold(fail(_), identity)
      assert(learned.value.replies.isEmpty && learned.value.moves.isEmpty)
      println(s"learn mode: ${learned.value.newFacts.size} new fact(s); ${learned.usage.describe}")
    finally claude.close()
  }

end ClaudeLiveSuite
