package se.brfparlan.emailassist.llm

import scala.util.control.NonFatal

import io.circe.Decoder
import io.circe.parser.decode
import io.circe.syntax.*
import sttp.ai.claude.ClaudeSyncClient
import sttp.ai.claude.config.ClaudeConfig
import sttp.ai.claude.models.{CacheControl, ContentBlock, Message}
import sttp.ai.claude.requests.MessageRequest

import se.brfparlan.emailassist.model.{Mode, TokenUsage}

final case class ClaudeSettings(classifyModel: String, proposeModel: String)

object ClaudeSettings:
  val DefaultClassifyModel = "claude-haiku-5-5"
  val DefaultProposeModel = "claude-sonnet-5-5"

  val Usage: String =
    """  ANTHROPIC_API_KEY    Claude API key (required for triage and learn)
      |  BRF_CLASSIFY_MODEL   model for classification, default claude-haiku-5-5
      |  BRF_PROPOSE_MODEL    model for proposals, default claude-sonnet-5-5""".stripMargin

  def fromEnv(env: Map[String, String]): ClaudeSettings =
    def opt(name: String) = env.get(name).map(_.trim).filter(_.nonEmpty)
    ClaudeSettings(
      classifyModel = opt("BRF_CLASSIFY_MODEL").getOrElse(DefaultClassifyModel),
      proposeModel = opt("BRF_PROPOSE_MODEL").getOrElse(DefaultProposeModel)
    )

final class ClaudeAssistant(client: ClaudeSyncClient, prompts: Prompts, settings: ClaudeSettings)
    extends Assistant, AutoCloseable:

  def classify(req: ClassifyRequest): Either[String, Assisted[Classification]] =
    val request = MessageRequest(
      model = settings.classifyModel,
      system = Some(prompts.classifySystem),
      messages = List(userMessage(Prompts.classifyStable(req.kb), Prompts.classifyEmail(req))),
      maxTokens = ClaudeAssistant.ClassifyMaxTokens,
      cacheControl = Some(CacheControl.Ephemeral())
    ).withStructuredOutput(OutputSchemas.classification(req.kb.topics.map(_.id)))
    call[Classification](request)

  def propose(req: ProposeRequest): Either[String, Assisted[ProposalResponse]] =
    val retry = req.retry.toList.flatMap { r =>
      val previous = req.mode match
        case Mode.Triage => r.previous.asJson
        case Mode.Learn  => LearnResponse.from(r.previous).asJson
      List(Message.assistant(previous.noSpaces), Message.user(Prompts.retryMessage(r.errors)))
    }
    val request = MessageRequest(
      model = settings.proposeModel,
      system = Some(prompts.proposeSystem(req.mode)),
      messages = userMessage(Prompts.proposeStable(req.kb, req.folders), Prompts.proposeEmail(req)) :: retry,
      maxTokens = ClaudeAssistant.ProposeMaxTokens,
      cacheControl = Some(CacheControl.Ephemeral())
    )
    req.mode match
      case Mode.Triage => call[ProposalResponse](request.withStructuredOutput(OutputSchemas.proposals))
      case Mode.Learn =>
        call[LearnResponse](request.withStructuredOutput(OutputSchemas.learn))
          .map(a => a.copy(value = a.value.toProposalResponse))

  def close(): Unit = client.close()

  // The stable part ends in a cache breakpoint, so it is reused across emails (the system prompt comes
  // before it and is cached too). The request-level cache control also caches the full request, which
  // pays off when the same email is revised or re-asked.
  private def userMessage(stable: String, perEmail: String): Message =
    Message.user(List(
      ContentBlock.Text(stable, cacheControl = Some(CacheControl.Ephemeral())),
      ContentBlock.Text(perEmail)
    ))

  // Like ClaudeSyncClient.createMessageAs, but keeps the token usage.
  private def call[T: Decoder](request: MessageRequest): Either[String, Assisted[T]] =
    try
      val response = client.createMessage(request)
      val usage = TokenUsage(
        inputTokens = response.usage.inputTokens,
        outputTokens = response.usage.outputTokens,
        cacheReadTokens = response.usage.cacheReadInputTokens.getOrElse(0),
        cacheWriteTokens = response.usage.cacheCreationInputTokens.getOrElse(0)
      )
      val text = response.content.collect { case ContentBlock.Text(t, _, _) => t }.mkString
      response.stopReason match
        case Some("max_tokens") => Left(s"Claude's response was cut off at ${request.maxTokens} tokens")
        case Some("refusal")    => Left("Claude declined to respond")
        case _ =>
          decode[T](text).map(Assisted(_, usage)).left.map(e => s"could not parse Claude's response: ${e.getMessage}")
    catch
      case NonFatal(e) => Left(s"Claude request failed: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")

object ClaudeAssistant:
  val ClassifyMaxTokens = 1024
  val ProposeMaxTokens = 8192

  /** Reads `ANTHROPIC_API_KEY` (and the optional `ANTHROPIC_*` settings) through `ClaudeConfig.fromEnv`. */
  def fromEnv(prompts: Prompts, settings: ClaudeSettings): Either[String, ClaudeAssistant] =
    if !sys.env.get("ANTHROPIC_API_KEY").exists(_.trim.nonEmpty) then
      Left("ANTHROPIC_API_KEY is not set; it is needed for triage and learn")
    else
      try Right(ClaudeAssistant(ClaudeSyncClient(ClaudeConfig.fromEnv), prompts, settings))
      catch case e: IllegalArgumentException => Left(e.getMessage)
