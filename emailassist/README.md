# BRF email assistant

Helps the board of BRF Pärlan i Lund handle the association's Proton Mail mailbox: sorting, reply drafts and cleanup, with a human approving every single action. The assistant's domain knowledge is a growing knowledge base of topics and facts, and maintaining it is part of the same reviewed loop. See [plan-v2.md](./plan-v2.md) for the design.

For every email, the program makes two structured-output requests to Claude (classify, then propose), shows the proposals one by one, and carries out only what the operator accepts. Nothing is ever sent: replies are saved as drafts, and deleted mail goes to the trash folder.

## Requirements

- [scala-cli](https://scala-cli.virtuslab.org/) and a JDK (developed with Java 25)
- [Proton Mail Bridge](https://proton.me/mail/bridge) running locally, with its TLS certificate exported to `proton-bridge-cert.pem` in this directory
- An Anthropic API key, for `triage` and `learn`

## Running

Run everything from this directory: the program reads and writes `.brf/` and `prompts/` relative to it.

```
scala-cli run . -- triage [--folder INBOX] [--since 2026-11-01] [--limit 10]
scala-cli run . -- learn --folder Folders/BrfPärlan/Tekniker/Laddning [--since D] [--limit N]
scala-cli run . -- review
```

| Command | Emails | Proposals |
| :---- | :---- | :---- |
| `triage` | Unprocessed emails in the working folder (default `INBOX`), oldest first | Moves, reply drafts, deletes, and knowledge changes |
| `learn` | Already-sorted emails in the given folder | Knowledge changes only; the folder is a hint for topics and their `mailFolder` |
| `review` | None | Postponed proposals only |

`triage` and `learn` first offer any postponed proposals. Emails already handled in the same mode are skipped. `--limit` caps the number of emails handled in one run.

For each proposal the operator answers:

- `y` accept: mail actions run on IMAP. Knowledge changes are saved immediately, so the next email benefits.
- `n` discard.
- `p` postpone to `.brf/pending_actions.json`.
- `e` edit: the editor (`$VISUAL`/`$EDITOR`, default `nano`) opens for drafts and fact statements; other fields are prompted for.
- `r` revise: type a comment. Claude classifies and proposes again for the same email; already decided proposals are kept.
- `q` quit: the email's remaining proposals are postponed and the run stops.

Proposals come in this order: topic changes, fact changes, reply drafts, then moves and deletes. When a new topic is discarded or postponed, facts on it follow automatically.

A convenient way to set the environment is a local `run-local.sh`. It is gitignored, so it can hold the passwords:

```bash
#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
export BRF_IMAP_USER="…"
export BRF_IMAP_PASSWORD="…"
export ANTHROPIC_API_KEY="…"
scala-cli run . --main-class se.brfparlan.emailassist.app.Main -- "$@"
```

### Environment variables

| Variable | Default | Purpose |
| :---- | :---- | :---- |
| `BRF_IMAP_USER` | (required) | Proton Bridge IMAP username |
| `BRF_IMAP_PASSWORD` | prompted for | Proton Bridge IMAP password |
| `BRF_IMAP_HOST` / `BRF_IMAP_PORT` | `127.0.0.1` / `1143` | Bridge address (STARTTLS) |
| `BRF_IMAP_CERT` | `./proton-bridge-cert.pem` | Bridge TLS certificate (PEM) |
| `BRF_FROM_ADDRESS` | `BRF_IMAP_USER` | From address of reply drafts |
| `BRF_DRAFTS_FOLDER` / `BRF_TRASH_FOLDER` | `Drafts` / `Trash` | Where drafts and deleted mail go |
| `ANTHROPIC_API_KEY` | (required for `triage`/`learn`) | Claude API key; `ANTHROPIC_BASE_URL` and `ANTHROPIC_VERSION` are honoured too |
| `BRF_CLASSIFY_MODEL` | `claude-haiku-5-5` | Model for classification |
| `BRF_PROPOSE_MODEL` | `claude-sonnet-5-5` | Model for proposals |

## Local files (`.brf/`, gitignored)

| File | Content |
| :---- | :---- |
| `topics.json`, `facts.json` | The knowledge base. Topics form a tree with one root, where a topic can have several parents; a topic can name the IMAP folder its mail belongs in (`mailFolder`). Facts are atomic statements on a topic, with optional validity dates. They are never deleted, only retired |
| `pending_actions.json` | Postponed proposals |
| `processed_actions.jsonl` | Archive of accepted and discarded proposals |
| `processed_emails.jsonl` | Ledger of handled emails per mode, with decision counts and token usage |
| `run.lock` | Makes sure only one run is active at a time |

The knowledge base starts from the topics in `topics.json` and mainly grows through `learn` runs over the sorted `Folders/BrfPärlan/*` folders.

## Prompts

The prompts in [prompts/](./prompts) are loaded at runtime, so tuning them needs no recompilation:

- `system.md`: role, language and hard rules
- `reply-style.md`: tone, signatures and templates
- `knowledge.md`: how to curate topics and facts
- `classify.md`, `propose-triage.md`, `propose-learn.md`: the instructions for each request

Email text is always passed as delimited data, never as instructions.

## Development

```
JAVA_HOME=/usr/lib/jvm/java-25-openjdk-amd64 scala-cli test .
```

Live tests are opt-in with `BRF_LIVE_TESTS=1`. `ClaudeLiveSuite` needs `ANTHROPIC_API_KEY` and sends one synthetic email through both Claude calls. `ImapLiveSuite` needs the `BRF_IMAP_*` variables and only reads: it lists folders and headers and fetches one message (`BRF_LIVE_FOLDER`, `BRF_LIVE_DAYS`).

Source layout under `src/main/scala/brf/`:

- `knowledge/`: topics, facts, the store, edits and context selection
- `model/`: proposals, the staging file and validation
- `llm/`: Claude requests, prompts, schemas and enrichment
- `execution/`: IMAP, the review and email loops, the ledger
- `app/`: the command line

## Legacy

[`../agentrunner/`](../agentrunner) (Claude Code with MCP servers and skills) is superseded by this program and kept for reference only.
