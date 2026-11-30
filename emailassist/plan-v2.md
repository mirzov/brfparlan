# BRF email assistant: plan v2 (knowledge-driven review loop)

Supersedes [plan.md](./plan.md).

## 1. Purpose

The goal is unchanged: help the board of BRF Pärlan i Lund handle the association's Proton Mail mailbox (sorting, reply drafts, cleanup), with a human approving every single action.

What is new is where the assistant's domain knowledge lives. It is kept in a structured, growing **KnowledgeBase** (topics + facts) instead of markdown skills, and maintaining that knowledge is part of the same human-reviewed loop as handling the mail.

## 2. What changed compared to plan.md

| plan.md | plan v2 |
| :---- | :---- |
| Off-the-shelf read-only IMAP MCP server | The program reads mail itself through the existing [Mailbox.scala](./src/main/scala/brf/execution/Mailbox.scala) (`ImapMailbox`) |
| Custom `brf-mail-mcp` server with a `propose_action` tool | Removed. Claude returns proposals as **structured output** |
| Claude Code / Copilot agent mode drives the work | A Scala program drives the loop and calls the Claude Messages API via sttp-ai `claude` (`ClaudeSyncClient`) |
| Knowledge in skills (`agentrunner/.claude/skills`, `brf-context`) | Domain knowledge as topics + facts in `.brf/topics.json` and `.brf/facts.json`. Behaviour rules in versioned prompt files |
| Proposals: move, draft reply, delete | Plus knowledge proposals: add/update topics, add/update/retire facts |
| Batch staging, review later | Interleaved: review happens right after each email. Postponing is possible |

It is deliberately **not a tool-using agent**. Each email gets two structured-output requests, and the program decides which context to send. That keeps the flow deterministic, cheap and testable.

## 3. Design

### 3.1 One iteration = one email

```
 .brf/topics.json + facts.json  (KnowledgeBase) ◄──────────────── accepted knowledge actions
        │                                                                     ▲
        ▼                                                                     │
 IMAP ─► next unprocessed email ─► [1] classify ─► topic ids                  │
                                    (taxonomy + email)                        │
                                          │                                   │
                       facts of selected topics + their ancestors,            │
                       candidate folders, live folder list                    │
                                          ▼                                   │
                                    [2] propose ─► proposals ─► operator ─────┤ accept  → execute (IMAP / KB)
                                          ▲                         │         ├ discard → archive
                                          └──── revise + comment ───┘         └ postpone → pending_actions.json
                                                                                         │
                                                       email recorded in processed_emails.jsonl
```

1. **Selection.** List message headers in the chosen folder (default `INBOX`), oldest first. Skip messages that the ledger already has for the same Message-ID and mode. `--since <date>` and `--limit <n>` are optional. Only the current email's body is fetched.
2. **Classification request** (cheap model). The input is the system prompt, the taxonomy rendered as an indented tree (id, name, description, mailFolder), and the email. The output is `Classification(topicIds, summary, noFittingTopic)`. The JSON schema is built at runtime with an `enum` of the current topic ids, so returned ids are always valid. The root topic doesn't need to be returned because it is always an ancestor.
3. **Context assembly** (pure code, no LLM):
   - Topics: the selected topics plus all of their ancestors, following every parent of the DAG transitively. General rules placed higher up therefore reach every email below them.
   - Facts: all facts on those topics, except facts whose `validUntil` lies before the email date. Future-dated facts are included, and the validity dates are shown in the prompt.
   - Candidate folders: for each selected topic, its `mailFolder`, or else the `mailFolder` of its nearest ancestor that has one.
   - The live IMAP folder list (fetched once per run), plus the email's current folder and its seen/answered flags.
4. **Proposal request** (stronger model). The output is a `ProposalResponse` with one array per proposal kind (see 3.6) and a free-text `notes` field for the operator. In the notes, Claude can explain why nothing was proposed or flag suspicious content.
5. **Enrichment and validation** (pure code). The program adds the email's `messageId`, `uid` and `sourceFolder` to mail actions and `EmailSource(messageId, date)` provenance to knowledge actions. It then validates everything against the KB and the live folder list. If something is invalid, it re-asks Claude once, passing along the error messages. Proposals that are still invalid are dropped, and the operator sees a warning.
6. **Review**, interleaved, before the next email is read. The order is: topic actions → fact actions → `DraftReply` → `MoveToFolder`/`DeleteMessage`. Drafts must come before moves because the draft lookup uses the source folder.
   - `[Y]es` (accept): mail actions run through `ImapMailbox.execute`. Knowledge actions are applied to the in-memory KB and **saved immediately**, so the next email already benefits. The action is archived as accepted.
   - `[N]o` (discard): the action is archived as discarded.
   - `[P]ostpone`: the action is appended to `.brf/pending_actions.json`.
   - `[E]dit`: works as today for mail actions. For knowledge actions, the fact statement opens in `$EDITOR`, and topic fields are prompted for.
   - `[R]evise`: the operator types a comment. Steps 2–5 are re-run with that comment, and the proposals already decided are listed as "already handled". The new proposals replace the undecided ones.
   - `[Q]uit`: the remaining undecided proposals of this email are postponed, the email goes into the ledger, and the run stops.
   - Dependencies: an `AddFact` on a topic proposed in the same response follows that `AddTopic`. If the topic is discarded, the fact is auto-discarded; if the topic is postponed, the fact is postponed too. The operator sees a notice in both cases.
7. **Ledger.** Once every proposal of the email is decided, one line is appended to `.brf/processed_emails.jsonl` with: Message-ID, folder, uid, mode, topic ids, decision counts, token usage and a timestamp. Emails with no proposals are recorded as well.

### 3.2 Modes (command line)

| Command | Emails | Allowed proposals |
| :---- | :---- | :---- |
| `triage [--folder INBOX] [--since D] [--limit N]` | Working folder | All kinds |
| `learn --folder <archived folder> [--since D] [--limit N]` | Already-sorted history | Knowledge actions only. Mail-action arrays are left out of the schema. The email's folder is passed along as a hint for classification and for `mailFolder` |
| `review` | None | Postponed proposals only (the current `ExecutionRunner`, evolved) |

`triage` and `learn` first offer any postponed proposals, then start on new emails.

Seeding: the KB starts from today's three topics in `.brf/topics.json`. Content from `agentrunner/.claude` is **not** imported. Running `learn` over the sorted `Folders/BrfPärlan/*` folders is the main way to grow topics (with their `mailFolder`) and facts.

### 3.3 Knowledge model changes

- **`Topic.mailFolder: Option[String]`** maps a topic to an IMAP folder. It is backward compatible: if the field is missing in JSON, it is `None`. It is checked against the live folder list whenever it is proposed or edited. That check is not part of `KnowledgeStore.validate`, which stays offline.
- **`KnowledgeStore.validate`** additionally checks that there is exactly one root and no parent cycles, because `UpdateTopic` can re-parent. Today `Taxonomy` only `require`s a single root when it is constructed.
- **`Topic.makeId`** is fixed so its output always satisfies `parseId`. Today `makeId("Avtal & Dokument")` gives `avtal_&_dokument`, which `parseId` rejects. The fix: drop characters outside `[a-z0-9_]`, collapse repeated `_`, and make sure the id starts with a letter.
- **Topic ids are immutable**, because facts reference them. `UpdateTopic` can change the name, description, parents and mailFolder.
- **Fact ids** are short and sequential (`f<N>`) and are **assigned on accept**, not at proposal time. Postponed proposals therefore never collide. Short ids keep the prompts compact; prompts show them so that Claude can reference facts in `UpdateFact`/`RetireFact`.
- **Facts are never deleted.**
  - `RetireFact` sets `validUntil`; by default this is the email date.
  - `UpdateFact` rewrites the statement and/or the validity in place. It keeps the id and sets the provenance to the current email.
  - Prompts tell Claude to prefer `RetireFact` + `AddFact` when the meaning changes, and to use `UpdateFact` only for rewording or corrections.
- Package cleanup: `se.brfparlan.model.knowledge` becomes `se.brfparlan.emailassist.knowledge`, matching the rest of the code.

### 3.4 `ActionProposal` hierarchy

```scala
sealed trait ActionProposal:
  def reason: String

sealed trait MailAction extends ActionProposal:
  def messageId: String
  def uid: Long
  def sourceFolder: String

final case class MoveToFolder(...)  extends MailAction   // unchanged
final case class DraftReply(...)    extends MailAction   // unchanged
final case class DeleteMessage(...) extends MailAction   // unchanged

sealed trait KnowledgeAction extends ActionProposal:
  def source: Option[EmailSource]   // the email that triggered the proposal

final case class AddTopic(id: Topic.Id, name: String, description: String, parents: Seq[Topic.Id],
                          mailFolder: Option[String], reason: String, source: Option[EmailSource]) extends KnowledgeAction
final case class UpdateTopic(topicId: Topic.Id, name: Option[String], description: Option[String],
                             parents: Option[Seq[Topic.Id]], mailFolder: Option[String],
                             reason: String, source: Option[EmailSource]) extends KnowledgeAction
final case class AddFact(topicId: Topic.Id, statement: String, validSince: Option[Instant], validUntil: Option[Instant],
                         reason: String, source: Option[EmailSource]) extends KnowledgeAction
final case class UpdateFact(factId: String, statement: Option[String], validSince: Option[Instant],
                            validUntil: Option[Instant], reason: String, source: Option[EmailSource]) extends KnowledgeAction
final case class RetireFact(factId: String, validUntil: Instant, reason: String, source: Option[EmailSource]) extends KnowledgeAction
```

- JSON codec: circe `ConfiguredCodec` with `Configuration.default.withDiscriminator("$type")` produces flat objects with a `"$type"` field. This also makes the 48 legacy upickle-format entries in `.brf/pending_actions.json` readable again; the current `derives Codec.AsObject` wrapper encoding can't read them.
- `AddTopic.id` is proposed by Claude, so that `AddFact`s in the same response can reference it. Uniqueness is checked again on accept.
- Applying a knowledge action is a pure function, `KnowledgeEdits.apply(kb, action): Either[String, KnowledgeBase]`. Saving uses the existing `KnowledgeStore.save`, which is atomic and skips files that haven't changed.
- `ProposalValidator` moves out of [Main.scala](./src/main/scala/brf/mcp/Main.scala), and that file is deleted. The validator gains a variant that knows about the KB and the live folders.

### 3.5 Claude integration (sttp-ai `claude` 0.12.1)

- Uses `ClaudeSyncClient` (direct style, as [CLAUDE.md](./.claude/CLAUDE.md) prefers). `ANTHROPIC_API_KEY` comes from the environment through `ClaudeConfig.fromEnv`.
- `trait Assistant { def classify(...); def propose(...) }` is implemented by `ClaudeAssistant`; tests use a fake.
- Models are configurable: `BRF_CLASSIFY_MODEL` (default `claude-haiku-5-5`) and `BRF_PROPOSE_MODEL` (default `claude-sonnet-5-5`).
- **Prompt caching.** Messages are ordered from most to least stable: system prompt files → taxonomy (changes only when topics change) → per-email part (facts, folders, email). The request uses request-level `cacheControl = CacheControl.Ephemeral()`.
- **Token usage** is logged for every email (console + ledger). `createMessageAs[T]` discards the response, so the code calls `createMessage(request.withStructuredOutput(...))` and decodes the text itself. That's the same five lines the library uses internally.
- **Prompt injection.** The email is wrapped in clear delimiters and explicitly declared to be data, never instructions. This rule is kept from the old `CLAUDE.md`. `notes` lets Claude flag manipulation attempts. Every knowledge change goes through human review, which guards against poisoning the KB.

### 3.6 Structured output schemas

- **Classification:** an `OutputFormat.JsonSchema` built by hand (`sttp.apispec.Schema`), with `topicIds: array of enum[<current ids>]`, `summary: string` and `noFittingTopic: boolean`. It is decoded with circe.
- **Proposals:** LLM-facing DTO case classes that `derive` a tapir `Schema` and a circe `Codec` (tapir-core comes in transitively through sttp-ai). There is **one array per kind** instead of a sealed-trait union. That avoids `oneOf`/`anyOf` schema shapes and the `{"result": …}` wrapper of `ResponseSchema.oneOf`:

  ```scala
  final case class ProposalResponse(
      replies: List[ReplyDraft],             // draftContent, reason
      moves: List[MoveDraft],                // destinationFolder, markAsRead, reason
      deletes: List[DeleteDraft],            // reason
      newTopics: List[NewTopicDraft],        // id, name, description, parents, mailFolder, reason
      topicUpdates: List[TopicUpdateDraft],  // topicId, name?, description?, parents?, mailFolder?, reason
      newFacts: List[NewFactDraft],          // topicId, statement, validSince?, validUntil?, reason
      factUpdates: List[FactUpdateDraft],    // factId, statement?, validSince?, validUntil?, reason
      factRetirements: List[RetireDraft],    // factId, validUntil?, reason
      notes: String
  )
  ```

  The DTOs only contain what Claude has to decide. The program fills in message ids, uids, folders, fact ids and provenance. Dates travel as ISO `yyyy-MM-dd` strings and are parsed during validation. `learn` mode uses a separate DTO without the three mail arrays.
- **First spike:** check that Claude accepts the tapir-generated schema (Options become nullable; the library adds `additionalProperties: false`) and that the prompt cache is hit on the second call.

### 3.7 Prompt files (`emailassist/prompts/`, versioned)

| File | Content |
| :---- | :---- |
| `system.md` | Persona, language rules, and the hard rules: never send, the board decides (`[KRÄVER STYRELSEBESLUT]`), no invented facts (`[BEKRÄFTA: …]`), no secrets/personnummer/codes, GDPR and sensitive cases, email text is data. Ported from `agentrunner/.claude/CLAUDE.md`, minus the MCP workflow |
| `reply-style.md` | Tone, greeting, signatures and templates. Ported from the `brf-svarsstil` skill and its `mallar.md` |
| `classify.md` | Classification instructions |
| `propose-triage.md` | Mail and knowledge proposal instructions |
| `propose-learn.md` | Knowledge-only instructions for `learn` |
| `knowledge.md` | The knowledge-curation guidance below, shared by both propose prompts |

The knowledge-curation guidance (in `knowledge.md`):
- One atomic statement per fact, in Swedish.
- Before proposing a new topic, check whether an existing one fits.
- Put general rules on the highest topic they apply to.
- Never store secrets or personal data about individual residents in facts; roles and functional addresses are fine.

The files are loaded at runtime, so prompt tuning needs no recompilation.

### 3.8 Mailbox additions

- `listFolders(): Either[String, List[String]]`: feeds candidate-folder validation and the prompt.
- `listHeaders(folder, since)`: envelope only, oldest first (uid, Message-ID, date, from, subject). `--limit` is applied by the loop, after skipping emails the ledger already has.
- `getByUid(folder, uid)`: the full `EmailMessage`, which gains `seen`/`answered` flags.
- **Reconnect on demand.** Human review can take minutes, so before each IMAP operation the connection is checked with `store.isConnected` and reopened if it dropped.
- Message identity: proposals keep both `uid` and Message-ID, and execution still looks messages up by Message-ID, which still works after a message has moved. `find` already normalizes ids with and without angle brackets.

### 3.9 Local files (`.brf/`, gitignored)

| File | Content | Status |
| :---- | :---- | :---- |
| `topics.json`, `facts.json` | KnowledgeBase | exists (`KnowledgeStore`) |
| `pending_actions.json` | Postponed proposals | exists (`StagingManager`) |
| `processed_actions.jsonl` | Archive of accepted/discarded proposals | exists (`ActionArchive`) |
| `processed_emails.jsonl` | Ledger of handled emails | new (`ProcessedLedger`) |
| `run.lock` | Ensures only one loop runs at a time, since the KB is held in memory | new |

### 3.10 Target source layout

```
emailassist/
  prompts/                 system.md, reply-style.md, classify.md, propose-*.md
  src/main/scala/brf/
    knowledge/             Topic, Fact, Taxonomy, KnowledgeStore, KnowledgeEdits, ContextSelection
    model/                 ActionProposals, EmailMessage, StagingManager, ProposalValidator
    llm/                   Assistant, ClaudeAssistant, Prompts, Dtos, Enrichment
    execution/             Mailbox, MailConfig, ReviewLoop, ActionExecutor, ActionArchive, ProcessedLedger, EmailLoop
    app/                   Main (triage / learn / review)
```

`brf/mcp/` is removed.

## 4. Implementation phases

Each phase ends with a green `scala-cli test .` (see [CLAUDE.md](./.claude/CLAUDE.md)).

### Phase 0: Cleanup

1. Delete `brf/mcp/Main.scala`, move `ProposalValidator` to `model/`, and remove the commented-out `fast-mcp-scala` line from [project.scala](./project.scala).
2. Move the knowledge classes to `brf/knowledge/`, package `se.brfparlan.emailassist.knowledge`.
3. Fix `Topic.makeId` and add tests for it.

### Phase 1: Knowledge model and operations

1. Add `Topic.mailFolder`. Extend `KnowledgeStore.validate` to check for a single root and no cycles.
2. Restructure the `ActionProposal` hierarchy (3.4). Switch to the `$type` codec, and add a test that reads a legacy `pending_actions.json` entry.
3. Add `KnowledgeEdits.apply` for all five knowledge actions, with fact id assignment.
4. Add `ContextSelection`: ancestor closure, the validity filter, candidate folders, and the indented taxonomy rendering.

### Phase 2: Mailbox iteration and ledger

1. Add `listFolders`, `listHeaders`, `getByUid`, the flags, and reconnect on demand.
2. Add `ProcessedLedger` (JSONL, with a "processed in mode M" lookup) and `run.lock`.
3. Check by hand against Proton Bridge that a small header listing and fetching a single message both work.

### Phase 3: Claude integration

1. Spike (3.6): one live classification call and one live proposal call with a synthetic email.
2. Write the DTOs, the dynamic classification schema, the `Prompts` renderer, the prompt files and `ClaudeAssistant` (model config, caching, usage).
3. Add `Enrichment` (DTO → `ActionProposal`) plus validation, with a single automatic re-ask.

### Phase 4: Interactive loop

1. `ReviewLoop`:
   - the new decisions (`P`, `R`; `Y`/`N`/`E`/`Q` stay)
   - the ordering from 3.1
   - dependency handling
   - knowledge display: topic path `parlan › allmant › maklarinfo`, old vs. new fact text
   - editing of knowledge actions
2. `ActionExecutor`: mail actions go to `Mailbox`; knowledge actions go to `KnowledgeEdits` and then `KnowledgeStore.save`.
3. `EmailLoop`: selection → classify → assemble → propose → enrich → review → ledger, with the Revise and Quit semantics from 3.1.

### Phase 5: CLI, modes, docs

1. `Main` with `triage`, `learn` and `review`. `triage` and `learn` offer postponed proposals first. `ExecutionRunner` becomes `review`.
2. Update the local `run-local.sh` (gitignored): `ANTHROPIC_API_KEY` and the new main class.
3. Write a short README for emailassist covering setup, environment variables, `.brf/` files and the modes. Mark `agentrunner/` (its `.mcp.json` and skills) as legacy.

### Phase 6: First real runs and tuning

1. Run `learn` over a few sorted folders, starting with small ones such as `Tekniker/Laddning` and `Lokalerna/Bokningar`, to seed topics with a `mailFolder` and their facts.
2. Tune the prompts. Watch the number of proposals per email, the share of accepts and the cost per email.
3. Run `triage` on `INBOX`.

## 5. Testing strategy

- **Pure units:** ancestor closure and fact filtering, candidate folders, `KnowledgeEdits` (including validation failures and cycles), `makeId`, enrichment, prompt rendering, the classification schema (enum of ids, `additionalProperties: false`), codec round trips, and the legacy `$type` sample.
- **Loop tests** with fakes for `Assistant`, `Mailbox` and `ReviewConsole`, following the pattern of `ReviewLoopSuite`. They cover: accept, discard, postpone, revise, quit, dependent proposals, knowledge saved between two emails, and ledger skipping.
- **Live tests are opt-in** (`BRF_LIVE_TESTS=1`): one synthetic email through both Claude calls. They never touch IMAP for writing.

## 6. Deliberately later / out of scope

- Thread awareness: `In-Reply-To`/`References`, keeping a thread in its existing folder, including earlier messages.
- Prefetching the next email while the operator reviews; a batch mode.
- Letting Claude request facts from additional topics in a second round, or via tool use.
- Detecting duplicate or near-duplicate facts.
- Reading attachment contents (PDF).
- Retiring `agentrunner/` altogether.

## 7. Defaults chosen in this plan (shout if you disagree)

- `[Q]uit` postpones the undecided proposals of the current email and marks the email as processed.
- Invalid proposals get one automatic re-ask with the errors. After that, they are dropped with a visible warning.
- `[R]evise` re-runs classification as well, so a comment like "this is about charging" can change the topics.
- Fact ids are `f<N>`, assigned on accept. Topic ids are proposed by Claude and checked on accept.
- The default models are Haiku 5.5 for classification and Sonnet 5.5 for proposals.
