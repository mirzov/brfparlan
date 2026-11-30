package se.brfparlan.emailassist.app

import java.time.LocalDate

import scala.annotation.tailrec
import scala.util.Try

import se.brfparlan.emailassist.execution.*
import se.brfparlan.emailassist.knowledge.{KnowledgeBase, KnowledgeStore}
import se.brfparlan.emailassist.llm.{Assistant, ClaudeAssistant, ClaudeSettings, Prompts}
import se.brfparlan.emailassist.model.{ActionProposal, Mode, StagingManager}

enum Command:
  case Process(mode: Mode, folder: String, since: Option[LocalDate], limit: Option[Int])
  case Review
  case Help

object Command:
  val Usage: String =
    s"""Usage: Main <command> [options]
       |
       |Commands:
       |  triage [--folder INBOX] [--since yyyy-MM-dd] [--limit N]
       |      Work through unprocessed emails: mail actions (move, reply draft, delete) and knowledge actions.
       |  learn --folder <folder> [--since yyyy-MM-dd] [--limit N]
       |      Learn topics and facts from already sorted emails; knowledge actions only.
       |  review
       |      Review postponed proposals.
       |
       |triage and learn first offer the postponed proposals, then start on new emails.
       |
       |${MailConfig.Usage}
       |${ClaudeSettings.Usage}""".stripMargin

  def parse(args: List[String]): Either[String, Command] = args match
    case ("-h" | "--help" | "help") :: Nil => Right(Help)
    case "review" :: Nil                   => Right(Review)
    case "review" :: rest                  => Left(s"review takes no options, got: ${rest.mkString(" ")}")
    case "triage" :: rest =>
      options(rest, Options()).map(o => Process(Mode.Triage, o.folder.getOrElse("INBOX"), o.since, o.limit))
    case "learn" :: rest =>
      options(rest, Options()).flatMap(o =>
        o.folder.toRight("learn needs --folder <folder>").map(Process(Mode.Learn, _, o.since, o.limit))
      )
    case Nil          => Left("no command given")
    case other :: _   => Left(s"unknown command '$other'")

  private final case class Options(folder: Option[String] = None, since: Option[LocalDate] = None, limit: Option[Int] = None)

  @tailrec
  private def options(args: List[String], acc: Options): Either[String, Options] = args match
    case Nil                          => Right(acc)
    case "--folder" :: folder :: rest => options(rest, acc.copy(folder = Some(folder)))
    case "--since" :: date :: rest =>
      Try(LocalDate.parse(date)).toOption match
        case Some(d) => options(rest, acc.copy(since = Some(d)))
        case None    => Left(s"--since expects a date (yyyy-MM-dd), got '$date'")
    case "--limit" :: n :: rest =>
      n.toIntOption.filter(_ > 0) match
        case Some(limit) => options(rest, acc.copy(limit = Some(limit)))
        case None        => Left(s"--limit expects a positive number, got '$n'")
    case option :: _ => Left(s"unknown or incomplete option '$option'")

/** Entry point: `triage`, `learn` or `review`. Run from the emailassist directory (`.brf/`, `prompts/`). */
object Main:

  def main(args: Array[String]): Unit =
    Command.parse(args.toList) match
      case Left(err) =>
        System.err.println(s"Error: $err\n\n${Command.Usage}")
        sys.exit(2)
      case Right(Command.Help) => println(Command.Usage)
      case Right(command) =>
        val result = RunLock.acquire().flatMap { lock =>
          try run(command, TerminalConsole())
          finally lock.close()
        }
        result.left.foreach { err =>
          System.err.println(s"Error: $err")
          sys.exit(1)
        }

  private def run(command: Command, console: ReviewConsole): Either[String, Unit] =
    val store = KnowledgeStore()
    val staging = StagingManager()
    for
      kb <- store.load()
      pending <- staging.readAll()
      _ <- command match
        case Command.Review =>
          if pending.isEmpty then Right(console.println("No postponed proposals."))
          else
            withSession(store, kb, staging, console) { session =>
              Right(printSummary(console, session.review.reviewPostponed(pending)))
            }
        case p: Command.Process =>
          for
            _ <- Either.cond(kb.topics.nonEmpty, (), s"the knowledge base has no topics; add a root topic to ${store.topicsFile}")
            prompts <- Prompts.load()
            assistant <- ClaudeAssistant.fromEnv(prompts, ClaudeSettings.fromEnv(sys.env))
            _ <-
              try withSession(store, kb, staging, console)(process(p, pending, assistant, _, console))
              finally assistant.close()
          yield ()
        case Command.Help => Right(())
    yield ()

  private final case class Session(mailbox: Mailbox, folders: List[String], executor: ActionExecutor, review: ReviewLoop)

  private def withSession[A](store: KnowledgeStore, kb: KnowledgeBase, staging: StagingManager, console: ReviewConsole)(
      body: Session => Either[String, A]
  ): Either[String, A] =
    for
      config <- MailConfig.fromEnv(sys.env).left.map(err => s"$err\n${MailConfig.Usage}")
      password <- config.password.orElse(promptPassword(config.user)).toRight("no IMAP password given")
      mailbox <- ImapMailbox.connect(config, password)
      result <-
        try
          mailbox.listFolders().flatMap { folders =>
            val executor = ActionExecutor(mailbox, store, kb, folders)
            val archive = ActionArchive(StagingManager.DefaultFile.resolveSibling("processed_actions.jsonl"))
            body(Session(mailbox, folders, executor, ReviewLoop(mailbox, executor, staging, archive, console, folders)))
          }
        finally mailbox.close()
    yield result

  private def process(
      command: Command.Process,
      pending: Vector[ActionProposal],
      assistant: Assistant,
      session: Session,
      console: ReviewConsole
  ): Either[String, Unit] =
    if pending.nonEmpty && !reviewPostponedFirst(pending, session.review, console) then Right(())
    else
      val ledger = ProcessedLedger(StagingManager.DefaultFile.resolveSibling("processed_emails.jsonl"))
      EmailLoop(command.mode, session.mailbox, assistant, session.executor, session.review, ledger, console, session.folders)
        .run(command.folder, command.since, command.limit)
        .map(summary => console.println(s"\n${summary.describe}"))

  /** Returns whether to go on with new emails. */
  @tailrec
  private def reviewPostponedFirst(pending: Vector[ActionProposal], review: ReviewLoop, console: ReviewConsole): Boolean =
    console.readLine(s"${pending.size} postponed proposal(s) are waiting. Review them first? [Y/n/q]: ")
      .map(_.trim.toLowerCase) match
      case None | Some("q" | "quit") => false
      case Some("n" | "no")          => true
      case Some("" | "y" | "yes") =>
        val result = review.reviewPostponed(pending)
        printSummary(console, result)
        result.end != BatchEnd.Quit
      case Some(_) =>
        console.println("Please answer y, n or q.")
        reviewPostponedFirst(pending, review, console)

  private def printSummary(console: ReviewConsole, result: BatchResult): Unit =
    val c = result.counts
    console.println(
      s"\nAccepted: ${c.accepted}, discarded: ${c.discarded}, still postponed: ${c.postponed + result.undecided.size}"
    )

  private def promptPassword(user: String): Option[String] =
    Option(System.console())
      .flatMap(c => Option(c.readPassword("IMAP password for %s: ", user)))
      .map(String(_))
      .filter(_.nonEmpty)
