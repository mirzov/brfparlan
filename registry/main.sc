//> using jvm system
//> using scala 3.9.0
//> using dep "com.github.tototoshi::scala-csv:2.0.0"
//> using dep "com.sun.mail:jakarta.mail:2.0.2"

import jakarta.mail.Message.RecipientType
import java.nio.file.Paths

import Member.Email


val pdfsFolder = Paths.get(".").resolve("../besiktpdf/pdfs/GB1-Bygg_byApartment").toAbsolutePath.normalize
val registryPath = Paths.get("resources/Boendelista_Brf_Parlan_i_Lund_2026-12-07_23_04.csv")
lazy val members = MemberRegistry.load(registryPath)

def besiktMailing: Seq[(email: Email, aparts: Seq[String])] = members
	.groupMap(_.email)(_.apartmentNumber)
	.toSeq

val boardEmails: Set[Email] = Set()

def sendBesiktEmails(): Unit = besiktMailing
	.sortBy(_.aparts.head)
	.collect:
		case (email, aparts) => //if boardEmails.contains(email) =>
			val apartList = aparts.mkString(", ")
			ProtonMailer.sendEmail(
				to = Seq(email),
				recType = RecipientType.TO,
				subject = s"Pärlan, $apartList, besiktning uppföljning",
				attachments = aparts.map(apart => pdfsFolder.resolve(s"$apart.pdf")),
				replyTo = Seq("nellie.skog@obos.se", "besikt@brfparlan.se")
			)
			println(s"Sent email to $email about apartment(s): $apartList")


// println(besiktMailing.map(_.email).distinct.size)
// println(members.map(_.apartmentNumber).distinct.size)
besiktMailing.filter(_.aparts.size > 1).foreach: (email, aparts) =>
	println(s"Email $email has multiple apartments: ${aparts.mkString(", ")}")
//sendBesiktEmails()
