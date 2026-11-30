package se.brfparlan.emailassist.execution

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import java.time.Instant

import scala.jdk.CollectionConverters.*

import io.circe.Codec
import io.circe.parser.decode
import io.circe.syntax.*

import se.brfparlan.emailassist.model.{Mode, TokenUsage}

final case class DecisionCounts(accepted: Int, discarded: Int, postponed: Int) derives Codec.AsObject

final case class LedgerEntry(
    messageId: String,
    folder: String,
    uid: Long,
    mode: Mode,
    topicIds: Seq[String],
    decisions: DecisionCounts,
    usage: TokenUsage,
    processedAt: String
) derives Codec.AsObject

/** Append-only JSON Lines ledger of the emails the loop has handled, so they are not offered again. */
final class ProcessedLedger(file: Path):

  def append(entry: LedgerEntry): Either[String, Unit] =
    try
      Files.createDirectories(file.toAbsolutePath.getParent)
      Files.writeString(
        file,
        entry.asJson.noSpaces + "\n",
        StandardCharsets.UTF_8,
        StandardOpenOption.CREATE,
        StandardOpenOption.APPEND
      )
      Right(())
    catch case e: IOException => Left(s"failed to write $file: ${e.getMessage}")

  def readAll(): Either[String, Vector[LedgerEntry]] =
    if !Files.exists(file) then Right(Vector.empty)
    else
      try
        val lines = Files.readAllLines(file, StandardCharsets.UTF_8).asScala.toVector.zipWithIndex
        lines.filterNot(_._1.isBlank).foldLeft[Either[String, Vector[LedgerEntry]]](Right(Vector.empty)) {
          case (acc, (line, i)) =>
            acc.flatMap(entries =>
              decode[LedgerEntry](line).map(entries :+ _).left.map(e => s"failed to read $file line ${i + 1}: ${e.getMessage}")
            )
        }
      catch case e: IOException => Left(s"failed to read $file: ${e.getMessage}")

  /** Message-IDs (without angle brackets) of the emails already processed in `mode`. */
  def processedIn(mode: Mode): Either[String, Set[String]] =
    readAll().map(_.filter(_.mode == mode).map(e => ImapMailbox.normalizeId(e.messageId)).toSet)

object ProcessedLedger:
  def entry(
      messageId: String,
      folder: String,
      uid: Long,
      mode: Mode,
      topicIds: Seq[String],
      decisions: DecisionCounts,
      usage: TokenUsage
  ): LedgerEntry =
    LedgerEntry(messageId, folder, uid, mode, topicIds, decisions, usage, Instant.now().toString)
