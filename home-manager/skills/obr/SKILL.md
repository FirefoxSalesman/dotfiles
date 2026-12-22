---
name: obr
description: Use the obr issue tracker to inspect, create, update, close, and link issues in PLAN.org-backed workspaces, through OBR MCP tools or the obr CLI. Use when working with obr, PLAN.org issues, project backlogs, dependency graphs, or issue IDs.
---

# Use obr

`obr` is a local-first issue tracker. It stores a per-machine SQLite cache in `.obr/` and syncs to the tracked `PLAN.org` surface. Never edit `.obr/` by hand; use `obr` commands or the OBR MCP tools.

## Choose the interface

- If OBR MCP tools are loaded, prefer them for normal issue work. They expose the same storage contract and auto-flush mutations.
- Use the `obr` CLI for bulk work, shell pipelines, sync/status checks, and commands the MCP surface does not expose.
- For CLI automation, always request machine output (`--json`, or `--format toon` when compact output helps), set `RUST_LOG=error`, and set `--actor` (or `OBR_ACTOR`) for audit attribution.
- Check exit codes before parsing output. Structured errors go to stderr.

## Find the workspace

Run commands from inside the workspace. Discover it with `obr where --json`.

- New workspace: `obr init --prefix <prefix>`.
- Fresh checkout with `PLAN.org` but no `.obr/`: `obr init && obr sync --import-only --rebuild`.
- `PLAN.org` is the tracked source; `.obr/` is cache and should stay ignored by version control.

## MCP tools and CLI equivalents

|MCP tool             |CLI equivalent                                                                                             |Purpose                                                                        |
|---------------------|-----------------------------------------------------------------------------------------------------------|-------------------------------------------------------------------------------|
|`project_overview`   |`obr ready --json`, `obr blocked --json`, `obr stats --format json`                                        |Summarize project health, counts, blocked and ready work.                      |
|`list_issues`        |`obr list --json`, `obr search <text> --format json`                                                       |List or search issues; MCP supports `queries[]` for batches.                   |
|`show_issue`         |`obr show <id> --json`                                                                                     |Full details for one issue; MCP supports `ids[]`.                              |
|`create_issue`       |`obr create "Title" ... --json`, `obr q "Title"`                                                           |Create issues; MCP supports `issues[]`. Search first to avoid duplicates.      |
|`update_issue`       |`obr update <id> ... --json`, `obr comments add <id> --message ...`                                        |Change fields, labels, status, assignee, or comments; MCP supports `updates[]`.|
|`close_issue`        |`obr close <id> --reason "..." --json`                                                                     |Close issues with close metadata; MCP supports `ids[]`.                        |
|`manage_dependencies`|`obr dep add <issue> <depends-on> --type blocks --json`, `obr dep list <id> --direction both --format json`|Add, remove, or list dependency edges; MCP supports `operations[]`.            |

MCP resources include `obr://project/info`, `obr://issues/{id}`, `obr://schema`, `obr://labels`, `obr://issues/ready`, `obr://issues/blocked`, `obr://issues/in_progress`, `obr://issues/deferred`, `obr://issues/bottlenecks`, `obr://coordination/status`, `obr://graph/health`, and `obr://events/recent`. MCP prompts include `triage`, `status_report`, `plan_next_work`, and `polish_backlog`.

## Standard workflow

1. **Orient.** Start with `project_overview` or `obr ready --json`. Use `obr ready` rather than hand-rolled status filters; project policy defines readiness. For multi-agent work, inspect `obr coordination status --json` before touching existing `in_progress` claims.
2. **Search before creating.** Use `obr search "<term>" --format json` or `list_issues`/`obr list --json`. Inspect an issue with `show_issue`/`obr show <id> --json`.
3. **Claim.** Atomically set assignee and in-progress with `obr update <id> --claim --actor <name> --json`. Do not blindly reclaim a fresh or active claim; if a claim looks stale, inspect coordination evidence and leave an audit comment first.
4. **Work.** If new work is discovered, create a linked issue with `obr create "..." --deps discovered-from:<id> --json`.
5. **Record progress.** Update fields with `obr update <id> ... --json`; add investigation notes with `obr comments add <id> --message "..." --json`. Use `--description-file` for multi-paragraph descriptions instead of fragile shell quoting.
6. **Close.** Check open blockers, then run `obr close <id> --reason "Completed: <proof>" --json`. Use `--suggest-next` to see newly unblocked work. Do not set `--status closed` through `update`.
7. **Sync.** Mutations normally auto-flush to `PLAN.org`, but run `obr sync --flush-only` as an idempotent final check before handoff.

## Issues and dependencies

- Useful fields: title, description, status (`open`, `in_progress`, `deferred`, `closed`), priority (`0` critical through `4` backlog), type (`task`, `bug`, `feature`, etc.), labels, assignee, parent, estimate, due date, defer date, and external reference.
- For dependency commands, `obr dep add <issue> <depends-on> --type blocks` means `<issue>` is blocked by `<depends-on>`. List with `obr dep list <id> --direction both --format json`; check for cycles with `obr dep cycles --json`.
- Close or unassign work you cannot finish; do not leave stale `in_progress` claims.
- Use `obr doctor --json` if storage or schema health looks wrong. Do not migrate schemas implicitly; follow the explicit `obr doctor migrate-schema plan` → receipt token → `apply` flow.

## Sync and safety

- `obr` never commits, pushes, pulls, or installs git hooks. Commit code and the tracked `PLAN.org` together yourself; never commit `.obr/`.
- `obr sync` only writes inside `.obr/` and the tracked `PLAN.org` unless explicitly allowed.
- If `PLAN.org` was edited by hand, import or merge before flushing: `obr sync --import-only` or `obr sync --merge`. Check state with `obr sync --status --json`.
- Conflict markers and invalid data are rejected on import; do not bypass guards casually. Back up or inspect before `--force`.
- For unfamiliar commands or output shapes, use:
  - `obr capabilities --format json`
  - `obr robot-docs guide`
  - `obr schema commands --format json`
  - `obr <command> --help`
