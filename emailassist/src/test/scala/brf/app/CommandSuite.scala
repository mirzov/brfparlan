package se.brfparlan.emailassist.app

import java.time.LocalDate

import se.brfparlan.emailassist.model.Mode

class CommandSuite extends munit.FunSuite:

  private def parse(args: String*) = Command.parse(args.toList)

  test("triage defaults to INBOX; options can be combined") {
    assertEquals(parse("triage"), Right(Command.Process(Mode.Triage, "INBOX", None, None)))
    assertEquals(
      parse("triage", "--limit", "5", "--since", "2026-10-01", "--folder", "Folders/X"),
      Right(Command.Process(Mode.Triage, "Folders/X", Some(LocalDate.of(2026, 10, 1)), Some(5)))
    )
  }

  test("learn needs a folder") {
    assertEquals(parse("learn", "--folder", "Folders/BrfPärlan/Tekniker/Laddning"),
      Right(Command.Process(Mode.Learn, "Folders/BrfPärlan/Tekniker/Laddning", None, None)))
    assert(parse("learn").left.exists(_.contains("--folder")))
  }

  test("review, help and errors") {
    assertEquals(parse("review"), Right(Command.Review))
    assertEquals(parse("--help"), Right(Command.Help))
    assert(parse().isLeft)
    assert(parse("review", "--limit", "1").isLeft)
    assert(parse("sort").left.exists(_.contains("unknown command 'sort'")))
    assert(parse("triage", "--since", "igår").left.exists(_.contains("--since")))
    assert(parse("triage", "--limit", "0").left.exists(_.contains("--limit")))
    assert(parse("triage", "--limit").left.exists(_.contains("incomplete option '--limit'")))
    assert(parse("triage", "--bogus", "x").isLeft)
  }

end CommandSuite
