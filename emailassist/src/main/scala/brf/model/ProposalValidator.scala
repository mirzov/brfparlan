package se.brfparlan.emailassist.model

import se.brfparlan.emailassist.knowledge.{KnowledgeBase, KnowledgeEdits}

object ProposalValidator:

  /** Checks that need neither the knowledge base nor the mailbox. */
  def validate(proposal: ActionProposal): Either[String, ActionProposal] =
    val problems = proposal match
      case m: MoveToFolder =>
        mail(m) ++
          identifier("destinationFolder", m.destinationFolder) ++
          (if MailFolders.same(m.sourceFolder, m.destinationFolder) then
             List("sourceFolder and destinationFolder must differ")
           else Nil)
      case d: DraftReply =>
        mail(d) ++ text("draftContent", d.draftContent)
      case x: DeleteMessage =>
        mail(x)
      case a: AddTopic =>
        text("name", a.name) ++ text("description", a.description) ++ a.mailFolder.toList.flatMap(identifier("mailFolder", _))
      case u: UpdateTopic =>
        (if Seq(u.name, u.description, u.parents, u.mailFolder).forall(_.isEmpty) then List("nothing to update")
         else Nil) ++
          u.name.toList.flatMap(text("name", _)) ++
          u.description.toList.flatMap(text("description", _)) ++
          u.mailFolder.toList.flatMap(identifier("mailFolder", _))
      case a: AddFact =>
        text("statement", a.statement) ++ KnowledgeEdits.validityOrder(a.validSince, a.validUntil).left.toSeq
      case u: UpdateFact =>
        identifier("factId", u.factId) ++
          (if Seq(u.statement, u.validSince, u.validUntil).forall(_.isEmpty) then List("nothing to update") else Nil) ++
          u.statement.toList.flatMap(text("statement", _))
      case r: RetireFact =>
        identifier("factId", r.factId)
    val all = problems ++ text("reason", proposal.reason)
    if all.isEmpty then Right(proposal)
    else Left(all.mkString("rejected: ", "; ", "."))

  /** Also checks against the knowledge base and the live IMAP folders. */
  def validate(proposal: ActionProposal, kb: KnowledgeBase, folders: Seq[String]): Either[String, ActionProposal] =
    for
      _ <- validate(proposal)
      _ <- folderProblems(proposal, folders).headOption.toLeft(())
      _ <- proposal match
        case k: KnowledgeAction => KnowledgeEdits(kb, k).left.map(e => s"rejected: $e.")
        case _                  => Right(())
    yield proposal

  /** Validates proposals in review order and returns the valid ones (in that order) and labelled errors.
    * Knowledge actions are applied to a scratch copy of the knowledge base, so a fact may refer to a
    * topic proposed in the same batch.
    */
  def validateAll(
      labelled: Seq[(String, ActionProposal)],
      kb: KnowledgeBase,
      folders: Seq[String]
  ): (Vector[ActionProposal], Vector[String]) =
    var scratch = kb
    val valid = Vector.newBuilder[ActionProposal]
    val errors = Vector.newBuilder[String]
    labelled.sortBy((_, p) => ActionProposal.reviewRank(p)).foreach { (label, proposal) =>
      validate(proposal, scratch, folders) match
        case Left(err) => errors += s"$label: $err"
        case Right(ok) =>
          ok match
            case k: KnowledgeAction => KnowledgeEdits(scratch, k).foreach(scratch = _)
            case _                  => ()
          valid += ok
    }
    val accepted = valid.result()
    val relocations = accepted.collect { case m @ (_: MoveToFolder | _: DeleteMessage) => m }
    if relocations.size > 1 then
      (accepted.filterNot(relocations.tail.contains),
        errors.result() :+ "only one move or delete per email is allowed; keeping the first")
    else (accepted, errors.result())

  private def folderProblems(proposal: ActionProposal, folders: Seq[String]): List[String] =
    def check(field: String, folder: String) =
      if MailFolders.exists(folders, folder) then Nil else List(s"rejected: $field '$folder' does not exist.")
    proposal match
      case m: MoveToFolder => check("destinationFolder", m.destinationFolder)
      case a: AddTopic     => a.mailFolder.toList.flatMap(check("mailFolder", _))
      case u: UpdateTopic  => u.mailFolder.toList.flatMap(check("mailFolder", _))
      case _               => Nil

  private def mail(m: MailAction): List[String] =
    identifier("messageId", m.messageId) ++ identifier("sourceFolder", m.sourceFolder)

  private def identifier(field: String, value: String): List[String] =
    if value.trim.isEmpty then List(s"$field must not be empty")
    else if value != value.trim then List(s"$field must not have leading or trailing whitespace")
    else Nil

  private def text(field: String, value: String): List[String] =
    if value.trim.isEmpty then List(s"$field must not be empty")
    else Nil

object MailFolders:
  // Proton Bridge exposes user folders under "Folders/".
  def same(a: String, b: String): Boolean =
    a.stripPrefix("Folders/") == b.stripPrefix("Folders/")

  def exists(folders: Seq[String], name: String): Boolean = folders.exists(same(_, name))
