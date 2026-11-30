package se.brfparlan.emailassist.knowledge

import java.time.{Instant, LocalDate, ZoneOffset}
import java.net.{URI, URL}
import scala.util.Try
import io.circe.{Codec, Decoder, Encoder}

case class Fact(
  id: String,
  topicId: Topic.Id,
  statement: String,
  validSince: Option[Instant],
  validUntil: Option[Instant],
  provenance: Option[Provenance]
) derives Codec.AsObject

object Fact:
  /** Validity is tracked in whole days; a day is stored as its start in UTC. */
  def dayStart(date: LocalDate): Instant = date.atStartOfDay(ZoneOffset.UTC).toInstant

  def dayOf(instant: Instant): LocalDate = LocalDate.ofInstant(instant, ZoneOffset.UTC)

sealed trait Provenance derives Codec.AsObject:
  def date: Option[LocalDate]

object Provenance:
  given Codec[URL] = Codec.from(
    Decoder.decodeString.emapTry(s => Try(URI(s).toURL)),
    Encoder.encodeString.contramap(_.toString)
  )

case class EmailSource(emailId: String, date: Option[LocalDate]) extends Provenance derives Codec.AsObject
case class BoardMeeting(meetingNumber: Int, date: Option[LocalDate]) extends Provenance

case class WebPage(url: URL, date: Option[LocalDate]) extends Provenance
