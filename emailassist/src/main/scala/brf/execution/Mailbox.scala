package se.brfparlan.emailassist.execution

import java.nio.file.{Files, Path}
import java.security.KeyStore
import java.time.Instant
import java.security.cert.CertificateFactory
import java.util.Properties
import javax.net.ssl.{SSLContext, SSLSocketFactory, TrustManagerFactory}

import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

import jakarta.mail.internet.{InternetAddress, MimeMessage}
import jakarta.mail.search.{FlagTerm, MessageIDTerm}
import jakarta.mail.{BodyPart, FetchProfile, Flags, Folder, Message, MessagingException, Multipart, Part, Session, Store}
import org.eclipse.angus.mail.imap.IMAPFolder

import se.brfparlan.emailassist.model.{ActionProposal, DeleteMessage, DraftReply, EmailMessage, MoveToFolder}
import java.security.cert.Certificate

final case class MessageSummary(subject: String, from: String, date: String)

trait Mailbox:
  def describe(proposal: ActionProposal): Either[String, MessageSummary]

  /** Performs the action and returns a short description of what was done. */
  def execute(proposal: ActionProposal): Either[String, String]

final class ImapMailbox private (store: Store, config: MailConfig) extends Mailbox, AutoCloseable:

  def describe(proposal: ActionProposal): Either[String, MessageSummary] =
    withOpenFolder(proposal.sourceFolder, Folder.READ_ONLY) { folder =>
      find(folder, proposal.messageId).flatMap { msg =>
        attempt {
          MessageSummary(
            subject = Option(msg.getSubject).getOrElse("(no subject)"),
            from = Option(msg.getFrom).toList.flatten.map(_.toString).mkString(", "),
            date = Option(msg.getSentDate).map(_.toString).getOrElse("(unknown)")
          )
        }
      }
    }

  def execute(proposal: ActionProposal): Either[String, String] = proposal match
    case m: MoveToFolder => move(m)
    case d: DraftReply   => saveDraft(d)
    case x: DeleteMessage => delete(x)

  /** Most recently arrived messages first; at most `limit`. */
  def listRecent(folder: String, limit: Int): Either[String, List[EmailMessage]] =
    withOpenFolder(folder, Folder.READ_ONLY) { f =>
      attempt {
        val count = f.getMessageCount
        toEmailMessages(f, f.getMessages(math.max(1, count - limit + 1), count))
      }
    }

  /** Unread messages, newest first; at most `limit`. */
  def listUnread(folder: String, limit: Int): Either[String, List[EmailMessage]] =
    withOpenFolder(folder, Folder.READ_ONLY) { f =>
      attempt {
        val unread = f.search(FlagTerm(Flags(Flags.Flag.SEEN), false))
        toEmailMessages(f, unread.takeRight(limit))
      }
    }

  def get(folder: String, messageId: String): Either[String, EmailMessage] =
    withOpenFolder(folder, Folder.READ_ONLY) { f =>
      find(f, messageId).flatMap(m => attempt(toEmailMessage(f, m)))
    }

  def close(): Unit =
    try store.close()
    catch case NonFatal(_) => ()

  private def move(m: MoveToFolder): Either[String, String] =
    withOpenFolder(m.sourceFolder, Folder.READ_WRITE) { source =>
      for
        msg <- find(source, m.messageId)
        dest <- resolveFolder(m.destinationFolder)
        _ <- attempt {
          if m.markAsRead then msg.setFlag(Flags.Flag.SEEN, true)
          source match
            case imap: IMAPFolder => imap.moveMessages(Array(msg), dest)
            case other => throw MessagingException(s"unexpected folder type ${other.getClass.getName}")
        }
      yield s"moved to '${dest.getFullName}'"
    }

  // Deletion is recoverable: the message goes to the trash folder rather than being expunged.
  private def delete(x: DeleteMessage): Either[String, String] =
    if ImapMailbox.sameFolder(x.sourceFolder, config.trashFolder) then
      Left(s"message is already in the trash folder '${config.trashFolder}'")
    else
      withOpenFolder(x.sourceFolder, Folder.READ_WRITE) { source =>
        for
          msg <- find(source, x.messageId)
          trash <- resolveFolder(config.trashFolder)
          _ <- attempt {
            source match
              case imap: IMAPFolder => imap.moveMessages(Array(msg), trash)
              case other => throw MessagingException(s"unexpected folder type ${other.getClass.getName}")
          }
        yield s"moved to trash '${trash.getFullName}'"
      }

  private def saveDraft(d: DraftReply): Either[String, String] =
    withOpenFolder(d.sourceFolder, Folder.READ_ONLY) { source =>
      for
        original <- find(source, d.messageId)
        drafts <- resolveFolder(config.draftsFolder)
        _ <- attempt {
          // Don't flag the original as answered: this is only a draft.
          val reply = original.asInstanceOf[MimeMessage].reply(false, false).asInstanceOf[MimeMessage]
          reply.setFrom(InternetAddress(config.fromAddress))
          reply.setText(d.draftContent, "UTF-8")
          reply.setFlag(Flags.Flag.DRAFT, true)
          reply.saveChanges()
          //println(s"In-Reply-To: ${reply.getHeader("In-Reply-To").mkString(", ")}")
          //println(s"References: ${reply.getHeader("References").mkString(", ")}")
          drafts.appendMessages(Array(reply))
        }
      yield s"reply draft saved in '${drafts.getFullName}'"
    }

  private def withOpenFolder[A](name: String, mode: Int)(body: Folder => Either[String, A]): Either[String, A] =
    resolveFolder(name).flatMap { folder =>
      attempt(folder.open(mode)).flatMap { _ =>
        try body(folder)
        finally
          try folder.close(false)
          catch case NonFatal(_) => ()
      }
    }

  // Proton Bridge exposes user folders under "Folders/".
  private def resolveFolder(name: String): Either[String, Folder] =
    attempt {
      List(name, s"Folders/$name").iterator.map(store.getFolder).find(_.exists())
    }.flatMap(_.toRight(s"folder '$name' does not exist"))

  private def find(folder: Folder, messageId: String): Either[String, Message] =
    val wanted = ImapMailbox.normalizeId(messageId)
    attempt {
      folder.search(MessageIDTerm(messageId)).filter { msg =>
        Option(msg.getHeader("Message-ID")).toList.flatten.exists(h => ImapMailbox.normalizeId(h) == wanted)
      }
    }.flatMap {
      case Array(msg) => Right(msg)
      case Array()    => Left(s"message $messageId not found in '${folder.getFullName}'")
      case many       => Left(s"${many.length} messages match $messageId in '${folder.getFullName}'; refusing to act")
    }

  private def toEmailMessages(folder: Folder, msgs: Array[Message]): List[EmailMessage] =
    val fp = FetchProfile()
    fp.add(FetchProfile.Item.ENVELOPE)
    fp.add(FetchProfile.Item.FLAGS)
    folder.fetch(msgs, fp)
    msgs.toList.map(toEmailMessage(folder, _)).sortBy(_.date)(using Ordering[Instant].reverse)

  // Must be called while the folder is open: the body is fetched lazily.
  private def toEmailMessage(folder: Folder, msg: Message): EmailMessage =
    val uid = folder match
      case imap: IMAPFolder => imap.getUID(msg)
      case _                => -1L
    val date = Option(msg.getReceivedDate).orElse(Option(msg.getSentDate)).map(_.toInstant).getOrElse(Instant.EPOCH)
    EmailMessage(
      folder = folder.getFullName,
      uid = uid,
      messageId = Option(msg.getHeader("Message-ID")).flatMap(_.headOption).map(ImapMailbox.normalizeId).getOrElse(""),
      subject = Option(msg.getSubject).getOrElse("(no subject)"),
      from = Option(msg.getFrom).toList.flatten.map(_.toString).mkString(", "),
      to = Option(msg.getRecipients(Message.RecipientType.TO)).toList.flatten.map(_.toString),
      date = date,
      body = ImapMailbox.bodyText(msg).take(ImapMailbox.MaxBodyChars)
    )

  private def attempt[A](body: => A): Either[String, A] =
    try Right(body)
    catch case e: MessagingException => Left(Option(e.getMessage).getOrElse(e.getClass.getSimpleName))

object ImapMailbox:

  def connect(config: MailConfig, password: String): Either[String, ImapMailbox] =
    try
      val props = Properties()
      props.put("mail.store.protocol", "imap")
      props.put("mail.imap.host", config.host)
      props.put("mail.imap.port", config.port.toString)
      props.put("mail.imap.starttls.enable", "true")
      props.put("mail.imap.starttls.required", "true")
      props.put("mail.imap.ssl.checkserveridentity", "true")
      props.put("mail.imap.connectiontimeout", "15000")
      props.put("mail.imap.timeout", "60000")
      config.certFile.foreach(cert => props.put("mail.imap.ssl.socketFactory", socketFactory(cert)))
      val store = Session.getInstance(props).getStore("imap")
      store.connect(config.host, config.port, config.user, password)
      Right(ImapMailbox(store, config))
    catch case NonFatal(e) => Left(s"could not connect to ${config.host}:${config.port}: ${e.getMessage}")

  def sameFolder(a: String, b: String): Boolean =
    a.stripPrefix("Folders/") == b.stripPrefix("Folders/")

  def normalizeId(id: String): String = id.trim.stripPrefix("<").stripSuffix(">")

  val MaxBodyChars = 20000

  /** Prefers text/plain, falls back to tag-stripped text/html; attachments are skipped. */
  def bodyText(part: Part): String =
    plainText(part).orElse(htmlText(part).map(stripHtml)).getOrElse("").trim

  private def isAttachment(part: Part): Boolean =
    Option(part.getDisposition).exists(_.equalsIgnoreCase(Part.ATTACHMENT))

  private def children(mp: Multipart): List[BodyPart] = List.range(0, mp.getCount).map(mp.getBodyPart)

  private def plainText(part: Part): Option[String] =
    if isAttachment(part) then None
    else if part.isMimeType("text/plain") then Some(part.getContent.toString)
    else if part.isMimeType("multipart/*") then
      Some(children(part.getContent.asInstanceOf[Multipart]).flatMap(plainText).mkString("\n")).filter(_.nonEmpty)
    else None

  private def htmlText(part: Part): Option[String] =
    if isAttachment(part) then None
    else if part.isMimeType("text/html") then Some(part.getContent.toString)
    else if part.isMimeType("multipart/*") then
      Some(children(part.getContent.asInstanceOf[Multipart]).flatMap(htmlText).mkString("\n")).filter(_.nonEmpty)
    else None

  private def stripHtml(html: String): String =
    html
      .replaceAll("(?is)<(script|style)[^>]*>.*?</\\1>", " ")
      .replaceAll("(?i)<br\\s*/?>|</p>|</div>|</tr>|</li>", "\n")
      .replaceAll("(?s)<[^>]+>", "")
      .replace("&nbsp;", " ").replace("&lt;", "<").replace("&gt;", ">").replace("&quot;", "\"").replace("&amp;", "&")
      .replaceAll("[ \\t]+", " ")
      .replaceAll("\\n\\s*\\n+", "\n\n")

  /** Trusts only the certificates in `certFile`, e.g. the Proton Bridge self-signed certificate. */
  private def socketFactory(certFile: Path): SSLSocketFactory =
    val certs: IndexedSeq[Certificate] = Using.resource(Files.newInputStream(certFile)) { in =>
      CertificateFactory.getInstance("X.509").generateCertificates(in).asScala.toIndexedSeq
    }
    val keyStore = KeyStore.getInstance(KeyStore.getDefaultType)
    keyStore.load(null, null)
    certs.zipWithIndex.foreach((cert, i) => keyStore.setCertificateEntry(s"bridge-$i", cert))
    val tmf = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
    tmf.init(keyStore)
    val ctx = SSLContext.getInstance("TLS")
    ctx.init(null, tmf.getTrustManagers, null)
    ctx.getSocketFactory
