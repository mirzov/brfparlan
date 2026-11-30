package se.brfparlan.emailassist.llm

import scala.collection.immutable.ListMap

import io.circe.Codec
import sttp.ai.claude.models.OutputFormat
import sttp.apispec.{ExampleSingleValue, SchemaLike, SchemaType, Schema as JsonSchema}
import sttp.tapir.Schema
import sttp.tapir.Schema.annotations.description

// LLM-facing data: only what Claude has to decide. The program fills in message ids, uids, folders,
// fact ids and provenance (see Enrichment). Dates travel as yyyy-MM-dd strings.

final case class Classification(topicIds: List[String], summary: String, noFittingTopic: Boolean)
    derives Codec.AsObject

final case class ReplyDraft(
    @description("Komplett svarsutkast, inklusive hälsning och signatur")
    draftContent: String,
    reason: String
) derives Schema, Codec.AsObject

final case class MoveDraft(
    @description("Exakt en mapp ur mapplistan")
    destinationFolder: String,
    markAsRead: Boolean,
    reason: String
) derives Schema, Codec.AsObject

final case class DeleteDraft(reason: String) derives Schema, Codec.AsObject

final case class NewTopicDraft(
    @description("Nytt unikt id: små bokstäver a-z, siffror och _, börjar med en bokstav")
    id: String,
    name: String,
    description: String,
    @description("Id för befintliga ämnen eller ämnen som föreslås i samma svar")
    parents: List[String],
    @description("Exakt en mapp ur mapplistan, eller null")
    mailFolder: Option[String],
    reason: String
) derives Schema, Codec.AsObject

final case class TopicUpdateDraft(
    topicId: String,
    @description("null = oförändrat")
    name: Option[String],
    @description("null = oförändrat")
    description: Option[String],
    @description("null = oförändrat")
    parents: Option[List[String]],
    @description("Exakt en mapp ur mapplistan; null = oförändrat")
    mailFolder: Option[String],
    reason: String
) derives Schema, Codec.AsObject

final case class NewFactDraft(
    topicId: String,
    @description("Ett enda självständigt påstående på svenska")
    statement: String,
    @description("yyyy-MM-dd eller null")
    validSince: Option[String],
    @description("yyyy-MM-dd eller null")
    validUntil: Option[String],
    reason: String
) derives Schema, Codec.AsObject

final case class FactUpdateDraft(
    factId: String,
    @description("null = oförändrat")
    statement: Option[String],
    @description("yyyy-MM-dd; null = oförändrat")
    validSince: Option[String],
    @description("yyyy-MM-dd; null = oförändrat")
    validUntil: Option[String],
    reason: String
) derives Schema, Codec.AsObject

final case class RetireDraft(
    factId: String,
    @description("Sista giltighetsdag, yyyy-MM-dd; null = mejlets datum")
    validUntil: Option[String],
    reason: String
) derives Schema, Codec.AsObject

final case class ProposalResponse(
    replies: List[ReplyDraft],
    moves: List[MoveDraft],
    deletes: List[DeleteDraft],
    newTopics: List[NewTopicDraft],
    topicUpdates: List[TopicUpdateDraft],
    newFacts: List[NewFactDraft],
    factUpdates: List[FactUpdateDraft],
    factRetirements: List[RetireDraft],
    @description("Kort fritext till operatören")
    notes: String
) derives Schema, Codec.AsObject

object ProposalResponse:
  val empty: ProposalResponse = ProposalResponse(Nil, Nil, Nil, Nil, Nil, Nil, Nil, Nil, "")

/** The `learn` variant: knowledge actions only, so the mail arrays are not even in the schema. */
final case class LearnResponse(
    newTopics: List[NewTopicDraft],
    topicUpdates: List[TopicUpdateDraft],
    newFacts: List[NewFactDraft],
    factUpdates: List[FactUpdateDraft],
    factRetirements: List[RetireDraft],
    @description("Kort fritext till operatören")
    notes: String
) derives Schema, Codec.AsObject:
  def toProposalResponse: ProposalResponse =
    ProposalResponse(Nil, Nil, Nil, newTopics, topicUpdates, newFacts, factUpdates, factRetirements, notes)

object LearnResponse:
  def from(r: ProposalResponse): LearnResponse =
    LearnResponse(r.newTopics, r.topicUpdates, r.newFacts, r.factUpdates, r.factRetirements, r.notes)

object OutputSchemas:

  /** Built per request, so that only existing topic ids can be returned. */
  def classification(topicIds: Seq[String]): OutputFormat.JsonSchema =
    val string = JsonSchema(SchemaType.String)
    OutputFormat.JsonSchema(
      JsonSchema(SchemaType.Object).copy(
        properties = ListMap(
          "topicIds" -> JsonSchema(SchemaType.Array).copy(
            description = Some("De mest specifika ämnena som mejlet handlar om"),
            items = Some(string.copy(`enum` = Some(topicIds.toList.map(ExampleSingleValue(_)))))
          ),
          "summary" -> string.copy(description = Some("En mening på svenska om vad mejlet gäller")),
          "noFittingTopic" -> JsonSchema(SchemaType.Boolean).copy(
            description = Some("true om inget befintligt ämne passar väl")
          )
        ),
        required = List("topicIds", "summary", "noFittingTopic")
      )
    )

  def proposals: OutputFormat.JsonSchema = strict[ProposalResponse]
  def learn: OutputFormat.JsonSchema = strict[LearnResponse]

  private def strict[T: Schema]: OutputFormat.JsonSchema =
    val format = OutputFormat.JsonSchema.withTapirSchema[T]
    format.copy(schema = requireAll(format.schema))

  // Claude may leave out properties that are not required. Requiring all of them (optional ones are
  // nullable and can still be null) makes the output complete and decodable.
  private def requireAll(schema: JsonSchema): JsonSchema =
    schema.copy(
      `$defs` = schema.`$defs`.map(_.map((k, v) => k -> requireAllLike(v))),
      properties = schema.properties.map((k, v) => k -> requireAllLike(v)),
      required = if schema.properties.nonEmpty then schema.properties.keys.toList else schema.required,
      items = schema.items.map(requireAllLike),
      anyOf = schema.anyOf.map(requireAllLike),
      oneOf = schema.oneOf.map(requireAllLike),
      allOf = schema.allOf.map(requireAllLike)
    )

  private def requireAllLike(schema: SchemaLike): SchemaLike = schema match
    case s: JsonSchema => requireAll(s)
    case other         => other
