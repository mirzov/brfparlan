package se.brfparlan.emailassist.execution

import java.time.LocalDate

import scala.concurrent.duration.*

/** Opt-in (BRF_LIVE_TESTS=1 and the BRF_IMAP_* settings): read-only checks against Proton Bridge.
  * Only counts and sizes are printed, never message contents.
  */
class ImapLiveSuite extends munit.FunSuite:

  override def munitIgnore: Boolean =
    !sys.env.get("BRF_LIVE_TESTS").contains("1") || !sys.env.contains("BRF_IMAP_USER")

  override val munitTimeout: Duration = 2.minutes

  test("list folders, list headers and fetch one message by uid") {
    val config = MailConfig.fromEnv(sys.env).fold(fail(_), identity)
    val password = config.password.getOrElse(fail("BRF_IMAP_PASSWORD is required"))
    val mailbox = ImapMailbox.connect(config, password).fold(fail(_), identity)
    try
      val folders = mailbox.listFolders().fold(fail(_), identity)
      assert(folders.contains("INBOX"), folders)
      val folder = sys.env.getOrElse("BRF_LIVE_FOLDER", "INBOX")
      val since = LocalDate.now().minusDays(sys.env.get("BRF_LIVE_DAYS").flatMap(_.toIntOption).getOrElse(30))
      val headers = mailbox.listHeaders(folder, Some(since)).fold(fail(_), identity)
      assertEquals(headers.map(_.date), headers.map(_.date).sorted, "oldest first")
      assert(headers.forall(_.messageId.nonEmpty), "Message-IDs come from the envelope")
      println(s"${folders.size} folders; ${headers.size} message(s) in '$folder' since $since")
      headers.lastOption.foreach { h =>
        val msg = mailbox.getByUid(folder, h.uid).fold(fail(_), identity)
        assertEquals((msg.uid, msg.messageId, msg.date), (h.uid, h.messageId, h.date))
        println(s"fetched uid ${msg.uid}: ${msg.body.length} body characters, seen=${msg.seen}, answered=${msg.answered}")
      }
      assert(mailbox.getByUid(folder, Long.MaxValue - 1).isLeft)
    finally mailbox.close()
  }

end ImapLiveSuite
