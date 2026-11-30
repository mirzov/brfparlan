package se.brfparlan.emailassist.llm

import scala.collection.mutable

import io.circe.{ACursor, Json}
import io.circe.parser.parse
import io.circe.syntax.*
import sttp.ai.claude.ClaudeSyncClient
import sttp.ai.claude.config.ClaudeConfig
import sttp.client4.StringBody
import sttp.client4.testing.SyncBackendStub
import sttp.model.StatusCode

import se.brfparlan.emailassist.TestData.*
import se.brfparlan.emailassist.knowledge.ContextSelection
import se.brfparlan.emailassist.model.*

class ClaudeAssistantSuite extends munit.FunSuite:

  private val prompts = Prompts("SYSTEM", "STYLE", "KNOWLEDGE", "CLASSIFY", "TRIAGE", "LEARN")
  private val settings = ClaudeSettings("classify-model", "propose-model")
  private val mail = email(1)

  private def reply(text: String, stopReason: String = "end_turn"): String =
    Json.obj(
      "id" := "msg_1",
      "type" := "message",
      "role" := "assistant",
      "content" := List(Json.obj("type" := "text", "text" := text)),
      "model" := "m",
      "stop_reason" := stopReason,
      "usage" := Json.obj(
        "input_tokens" := 12,
        "output_tokens" := 3,
        "cache_read_input_tokens" := 100,
        "cache_creation_input_tokens" := 7
      )
    ).noSpaces

  /** An assistant whose HTTP calls are answered with `body`; request bodies are collected in `sent`. */
  private def assistant(body: String, code: StatusCode = StatusCode.Ok): (ClaudeAssistant, mutable.Buffer[Json]) =
    val sent = mutable.Buffer.empty[Json]
    val backend = SyncBackendStub
      .whenRequestMatches { req =>
        req.body match
          case b: StringBody => sent += parse(b.s).fold(throw _, identity)
          case _             => ()
        true
      }
      .thenRespondAdjust(body, code)
    (ClaudeAssistant(ClaudeSyncClient(ClaudeConfig("test-key", maxRetries = 0), backend), prompts, settings), sent)

  private def proposeRequest(mode: Mode, retry: Option[Retry] = None) =
    ProposeRequest(mode, kb, Folders, mail, classification("laddning"),
      ContextSelection.select(kb, Seq(id("laddning")), mail.localDate), Nil, Nil, retry)

  private def messages(request: Json): ACursor = request.hcursor.downField("messages")

  test("classify caches the stable part and constrains the output to the topic ids") {
    val (claude, sent) = assistant(reply("""{"topicIds":["laddning"],"summary":"Om laddning","noFittingTopic":false}"""))
    val result = claude.classify(ClassifyRequest(Mode.Triage, kb, mail, Nil))
    assertEquals(result, Right(Assisted(Classification(List("laddning"), "Om laddning", false), TokenUsage(12, 3, 100, 7))))
    val request = sent.head.hcursor
    assertEquals(request.get[String]("model"), Right("classify-model"))
    assertEquals(request.get[String]("system"), Right("SYSTEM\n\nCLASSIFY"))
    assertEquals(request.downField("cache_control").get[String]("type"), Right("ephemeral"))
    val content = messages(sent.head).downN(0).downField("content")
    assertEquals(content.downN(0).get[String]("text"), Right(Prompts.classifyStable(kb)))
    assertEquals(content.downN(0).downField("cache_control").get[String]("type"), Right("ephemeral"))
    assert(content.downN(1).get[String]("text").exists(_.contains("<<<MEJL BÖRJAR>>>")))
    assert(content.downN(1).downField("cache_control").failed)
    val format = request.downField("output_config").downField("format")
    assertEquals(format.get[String]("type"), Right("json_schema"))
    assertEquals(format.downField("schema").downField("properties").downField("topicIds").downField("items")
      .get[List[String]]("enum").map(_.size), Right(kb.topics.size))
  }

  test("a retry sends the previous answer and the errors as further turns") {
    val (claude, sent) = assistant(reply(ProposalResponse.empty.copy(notes = "ok").asJson.noSpaces))
    val previous = ProposalResponse.empty.copy(notes = "first")
    val result = claude.propose(proposeRequest(Mode.Triage, Some(Retry(previous, Seq("moves[0]: bad folder")))))
    assertEquals(result.map(_.value.notes), Right("ok"))
    val msgs = messages(sent.head)
    assertEquals(msgs.values.map(_.size), Some(3))
    assertEquals(msgs.downN(1).get[String]("role"), Right("assistant"))
    assert(msgs.downN(1).downField("content").downN(0).get[String]("text").exists(_.contains("\"notes\":\"first\"")))
    assert(msgs.downN(2).downField("content").downN(0).get[String]("text").exists(_.contains("- moves[0]: bad folder")))
    assertEquals(sent.head.hcursor.get[String]("system"), Right("SYSTEM\n\nSTYLE\n\nKNOWLEDGE\n\nTRIAGE"))
  }

  test("learn mode uses the knowledge-only schema") {
    val learn = LearnResponse(Nil, Nil, List(NewFactDraft("laddning", "X", None, None, "r")), Nil, Nil, "n")
    val (claude, sent) = assistant(reply(learn.asJson.noSpaces))
    val result = claude.propose(proposeRequest(Mode.Learn))
    assertEquals(result.map(_.value), Right(learn.toProposalResponse))
    val schema = sent.head.hcursor.downField("output_config").downField("format").downField("schema").focus.get.noSpaces
    assert(!schema.contains("replies") && schema.contains("newFacts"))
  }

  test("truncated, unparseable and failed responses are errors, not exceptions") {
    val (truncated, _) = assistant(reply("{", stopReason = "max_tokens"))
    assert(truncated.classify(ClassifyRequest(Mode.Triage, kb, mail, Nil)).left.exists(_.contains("cut off")))
    val (garbage, _) = assistant(reply("not json"))
    assert(garbage.classify(ClassifyRequest(Mode.Triage, kb, mail, Nil)).left.exists(_.contains("could not parse")))
    val (failing, _) = assistant("""{"type":"error","error":{"type":"overloaded_error","message":"busy"}}""",
      StatusCode.InternalServerError)
    assert(failing.classify(ClassifyRequest(Mode.Triage, kb, mail, Nil)).isLeft)
  }

end ClaudeAssistantSuite
