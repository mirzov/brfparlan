import java.nio.file.Path
import java.time.LocalDate

import scala.util.Using

import com.github.tototoshi.csv.*

/** A member of the cooperative, as listed in the "Boendelista" export.
  *
  * @param apartmentNumber value of column "LGH.NR EK PLAN", e.g. "56-1208"; absent for some rows
  * @param share           owned share of the apartment as a fraction in (0, 1], e.g. 0.5 for "50.00%"
  */
case class Member(
	name: String,
	apartmentNumber: String,
	birthDate: LocalDate,
	email: String,
	movedInDate: LocalDate,
	share: BigDecimal
)

object Member:
	type Email = String
	private val YearMonthDay = raw"(\d\d)(\d\d)(\d\d)".r

	/** Birth dates in the export have two-digit years; a year that would land in the future is taken as 19xx. */
	def parseBirthDate(raw: String, today: LocalDate = LocalDate.now()): LocalDate =
		val candidate = raw match
			case YearMonthDay(y, m, d) => LocalDate.of(2000 + y.toInt, m.toInt, d.toInt)
			case _ => throw java.time.format.DateTimeParseException("Expected yyMMdd", raw, 0)
		if candidate.isAfter(today) then candidate.minusYears(100) else candidate

	def parseShare(raw: String): BigDecimal =
		BigDecimal(raw.trim.stripSuffix("%").trim.replace(',', '.')) / 100

	/** Parses one CSV row (keyed by header); throws IllegalArgumentException naming the row on bad data. */
	def fromRow(row: Map[String, String]): Option[Member] =
		def get(col: String): Option[String] = row.get(col).map(_.trim).filter(_.nonEmpty)
		def required(col: String): String =
			get(col).getOrElse(throw IllegalArgumentException(s"Missing '$col' in row: $row"))
		try
			get("LGH.NR EK PLAN").map: apartNum =>
				Member(
					name = required("NAMN"),
					apartmentNumber = apartNum,
					birthDate = parseBirthDate(required("FÖDELSEDATUM")),
					email = required("E-POST").toLowerCase,
					movedInDate = LocalDate.parse(required("INFLYTT.DAT")),
					share = parseShare(required("ANDEL I LGH"))
				)
		catch case e @ (_: java.time.DateTimeException | _: NumberFormatException) =>
			throw IllegalArgumentException(s"Bad value (${e.getMessage}) in row: $row", e)
end Member

object MemberRegistry:
	/** Loads apartment members; rows of other object types (commercial premises owned by companies) are skipped. */
	def load(csv: Path): Seq[Member] =
		Using.resource(CSVReader.open(csv.toFile, "UTF-8")): reader =>
			reader.allWithHeaders()
				.map(_.map((k, v) => k.stripPrefix("\uFEFF") -> v))
				.flatMap(Member.fromRow)

	def byApartment(members: Seq[Member]): Map[String, Seq[Member]] =
		members.groupBy(_.apartmentNumber)
end MemberRegistry
