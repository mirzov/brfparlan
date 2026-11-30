package se.brfparlan.emailassist.model

import io.circe.{Codec, Decoder, Encoder}

/** How emails are worked through: `Triage` proposes everything, `Learn` only grows the knowledge base. */
enum Mode(val name: String):
  case Triage extends Mode("triage")
  case Learn extends Mode("learn")

object Mode:
  def parse(name: String): Option[Mode] = values.find(_.name == name)

  given Codec[Mode] = Codec.from(
    Decoder.decodeString.emap(s => parse(s).toRight(s"unknown mode '$s'")),
    Encoder.encodeString.contramap(_.name)
  )

final case class TokenUsage(
    inputTokens: Int,
    outputTokens: Int,
    cacheReadTokens: Int,
    cacheWriteTokens: Int
) derives Codec.AsObject:

  def +(other: TokenUsage): TokenUsage = TokenUsage(
    inputTokens + other.inputTokens,
    outputTokens + other.outputTokens,
    cacheReadTokens + other.cacheReadTokens,
    cacheWriteTokens + other.cacheWriteTokens
  )

  def describe: String =
    s"$inputTokens input (+$cacheReadTokens cache read, +$cacheWriteTokens cache write), $outputTokens output tokens"

object TokenUsage:
  val zero: TokenUsage = TokenUsage(0, 0, 0, 0)
