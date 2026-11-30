package se.brfparlan.emailassist.knowledge

import java.nio.file.Files
import java.nio.file.Path
import java.text.Normalizer
import io.circe.{Codec, Decoder, Encoder}
import io.circe.parser.decode
import io.circe.syntax.*


trait Topic:
  def id: Topic.Id
  def name: String
  def description: String
  def parents: Seq[Topic.Id]
  /** The IMAP folder that mail about this topic is sorted into, if any. */
  def mailFolder: Option[String]


object Topic:
  opaque type Id <: String = String

  private case class TopicImpl(
    id: Topic.Id,
    name: String,
    description: String,
    parents: Seq[Topic.Id],
    mailFolder: Option[String]
  ) extends Topic derives Codec.AsObject

  def apply(
    id: Topic.Id,
    name: String,
    description: String,
    parents: Seq[Topic.Id],
    mailFolder: Option[String] = None
  ): Topic = TopicImpl(id, name, description, parents, mailFolder)

  private def asImpl(topic: Topic): TopicImpl = topic match
    case impl: TopicImpl => impl
    case _ => TopicImpl(
      id = topic.id,
      name = topic.name,
      description = topic.description,
      parents = topic.parents,
      mailFolder = topic.mailFolder
    )

  given Codec[Topic] = Codec.from(
    Decoder[TopicImpl].map(identity),
    Encoder.AsObject[TopicImpl].contramapObject(asImpl).mapJsonObject(_.filter((_, v) => !v.isNull))
  )

  private val validIdPattern = "^[a-z]+[a-z0-9_]*$".r

  /** Creates a valid Topic.Id from a name: diacritics are stripped, every run of other characters
    * becomes a single `_`, and a `t_` prefix is added if the result would start with a digit.
    */
  def makeId(name: String): Id =
    val slug = toAscii(name).split("[^a-z0-9]+").filter(_.nonEmpty).mkString("_")
    if slug.isEmpty then "topic"
    else if slug.head.isLetter then slug
    else s"t_$slug"

  def parseId(s: String): Option[Id] = if validIdPattern.matches(s) then Some(s) else None

  def parseFile(path: Path): Seq[Topic] =
    decode[Seq[Topic]](Files.readString(path)).fold(throw _, identity)

  def writeFile(topics: Seq[Topic], path: Path): Unit =
    Files.writeString(path, topics.asJson.spaces2)

end Topic

given Codec[Topic.Id] = Codec.from(
  Decoder.decodeString.emap(str => Topic.parseId(str).toRight(s"Invalid format for Topic id: $str")),
  Encoder.encodeString.contramap[Topic.Id](identity)
)


private val nonDecomposableCharacters: Map[Char, String] = Map(
  'ø' -> "o",
  'æ' -> "ae",
  'œ' -> "oe",
  'ß' -> "ss",
  'đ' -> "d",
  'ð' -> "d",
  'þ' -> "th",
  'ł' -> "l",
  'ħ' -> "h",
  'ı' -> "i"
)

def toAscii(str: String): String =
  val lowered = str.trim.toLowerCase
  val mapped = lowered.flatMap(c => nonDecomposableCharacters.getOrElse(c, c.toString))
  Normalizer
    .normalize(mapped, Normalizer.Form.NFD)
    .replaceAll("\\p{M}+", "")
    .replaceAll("\\s+", "_")
