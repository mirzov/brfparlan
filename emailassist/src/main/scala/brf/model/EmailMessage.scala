package se.brfparlan.emailassist.model

import java.time.Instant

/** Plain-data snapshot of a mail message, safe to use after its folder is closed. */
final case class EmailMessage(
    folder: String,
    uid: Long,
    messageId: String, // normalized, without angle brackets
    subject: String,
    from: String,
    to: List[String],
    date: Instant, // received date, falling back to sent date
    body: String // plain text
)
