package se.brfparlan.emailassist.model

import se.brfparlan.emailassist.TestData.*

class ProposalValidatorSuite extends munit.FunSuite:

  private val move = MoveToFolder("m1@example.se", 101L, "INBOX", LaddningFolder, "Laddning", markAsRead = true)
  private val newTopic = AddTopic(id("gastlagenhet"), "Gästlägenhet", "Bokning", Seq(id("allmant")), None, "Ny", None)
  private val factOnNewTopic = AddFact(id("gastlagenhet"), "Bokas i PHM Digital.", None, None, "Från mejlet", None)

  test("static checks reject empty fields and moves to the same folder") {
    assert(ProposalValidator.validate(move.copy(destinationFolder = "INBOX")).left.exists(_.contains("must differ")))
    assert(ProposalValidator.validate(move.copy(reason = " ")).left.exists(_.contains("reason must not be empty")))
    val noop = UpdateTopic(id("allmant"), None, None, None, None, "r", None)
    assert(ProposalValidator.validate(noop).left.exists(_.contains("nothing to update")))
    assertEquals(ProposalValidator.validate(move), Right(move))
  }

  test("folders must exist in the live folder list; the Folders/ prefix is optional") {
    assertEquals(ProposalValidator.validate(move, kb, Folders), Right(move))
    assertEquals(ProposalValidator.validate(move.copy(destinationFolder = "BrfPärlan/Tekniker"), kb, Folders).isRight, true)
    val unknown = ProposalValidator.validate(move.copy(destinationFolder = "Folders/Nope"), kb, Folders)
    assert(unknown.left.exists(_.contains("destinationFolder 'Folders/Nope' does not exist")), unknown)
    val topicFolder = ProposalValidator.validate(newTopic.copy(mailFolder = Some("Nope")), kb, Folders)
    assert(topicFolder.left.exists(_.contains("mailFolder 'Nope' does not exist")), topicFolder)
  }

  test("knowledge actions are checked against the knowledge base") {
    val unknownFact = ProposalValidator.validate(RetireFact("f99", day("2026-01-01"), "r", None), kb, Folders)
    assert(unknownFact.left.exists(_.contains("unknown fact 'f99'")), unknownFact)
  }

  test("validateAll sorts into review order and lets facts refer to topics of the same batch") {
    val (valid, errors) = ProposalValidator.validateAll(
      List("moves[0]" -> move, "newFacts[0]" -> factOnNewTopic, "newTopics[0]" -> newTopic),
      kb,
      Folders
    )
    assertEquals(errors, Vector.empty)
    assertEquals(valid, Vector(newTopic, factOnNewTopic, move))
  }

  test("validateAll labels errors and drops invalid proposals only") {
    val (valid, errors) = ProposalValidator.validateAll(
      List(
        "newFacts[0]" -> factOnNewTopic,
        "newFacts[1]" -> factOnNewTopic.copy(topicId = id("laddning")),
        "moves[0]" -> move,
        "deletes[0]" -> DeleteMessage("m1@example.se", 101L, "INBOX", "Spam")
      ),
      kb,
      Folders
    )
    assertEquals(valid, Vector(factOnNewTopic.copy(topicId = id("laddning")), move))
    assertEquals(errors.size, 2)
    assert(errors(0).startsWith("newFacts[0]: rejected: unknown topic 'gastlagenhet'"), errors(0))
    assert(errors(1).contains("only one move or delete"), errors(1))
  }

end ProposalValidatorSuite
