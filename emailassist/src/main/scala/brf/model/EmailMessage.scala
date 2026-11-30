package se.brfparlan.emailassist.model

import java.time.{Instant, LocalDate, ZoneId}

/** Plain-data snapshot of a mail message, safe to use after its folder is closed. */
final case class EmailMessage(
    folder: String,
    uid: Long,
    messageId: String, // normalized, without angle brackets
    subject: String,
    from: String,
    to: List[String],
    date: Instant, // received date, falling back to sent date
    body: String, // plain text
    seen: Boolean = false,
    answered: Boolean = false
):
  /** The calendar day the email arrived, in the association's time zone. */
  def localDate: LocalDate = LocalDate.ofInstant(date, EmailMessage.Zone)

object EmailMessage:
  val Zone: ZoneId = ZoneId.of("Europe/Stockholm")

/** Envelope data of a message, enough to pick which messages to fetch in full. */
final case class MessageHeader(
    uid: Long,
    messageId: String, // normalized, without angle brackets
    date: Instant,
    from: String,
    subject: String
)
