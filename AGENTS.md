# AGENTS

<!-- uinit:project:start -->
This is **gllvm_integration**.
<!-- uinit:project:end -->

## Scope

<!-- uinit:type-scope:start -->
This is a behavioural-syndrome manuscript and tutorial repository with a nested R package, `gllvm2lev/` (backend: glmmTMB). Top-level `R/` and `data/` hold exploratory and historical research. Package commands run inside `gllvm2lev/`. Read `docs/dev-log/preparation.md` before manuscript or tutorial planning; it records unresolved software and data choices.
<!-- uinit:type-scope:end -->

<!-- uinit:twin-boundary:start -->

<!-- uinit:twin-boundary:end -->

## Manuscript privacy

Keep manuscript sources, drafts and renders in `MS/`, excluded by `/MS/` in `.gitignore` at the user's request. Never force-add this directory. Keep Overleaf project links in MS/ as well. The manuscript is close to finished: scope a focused completion pass.

## Team Routing

<!-- uinit:roster-routing:start -->
See `docs/team/README.md` for the full eight-role team and `docs/team/roster.tsv` for its durable roster. Platform definitions are in `.claude/agents/` and `.codex/agents/`; Codex routing classes are in `.codex/agents/tiers.tsv`. Named roles are available definitions, not continuously running agents.
<!-- uinit:roster-routing:end -->

## Guards

<!-- uinit:guards:start -->
- Completion-claim discipline — see brain [[DECISIONS]] D-43 (≥2 NOT-DONE verdicts withhold the claim; a task isn't "done" on say-so).
- Smoke-first — see brain `protocols/after-task.md` (no fix/feature claim without running the smoke/verification check and showing its output).
- Own-the-verifier — see brain Principle 1 (the agent that built a thing does not get to be its only judge; run a fresh check or a named review lens before claiming green).
- Brain-write boundary — see brain [[DECISIONS]] D-37 (never write to the brain vault without explicit approval; stage a draft and propose).
- After-task discipline — see brain [[DECISIONS]] D-6 / `protocols/after-task.md` (every finished slice closes with a repo-visible after-task report, not just a chat summary).
<!-- uinit:guards:end -->

<!-- uinit:codex-doctrine:start -->
## Codex Routing

The user requested Astra for this manuscript planning task; use explicit `gpt-6-astra` dispatch for its bounded planning/review work. For later work, select model and effort from the available runtime and approved plan. The companion tier table describes defaults; it does not itself switch a running model.
<!-- uinit:codex-doctrine:end -->

## Live Phase Snapshot

> **ONE entry. Replace it; never prepend.** Before adding a new entry, move the current one —
> **verbatim** — to `docs/dev-log/phase-snapshot-archive.md`. Repo state is truth; this block is
> a pointer, not a log.
>
> Authoritative elsewhere, and always more current than this: phase state → `ROADMAP.md` (if
> present) · what is actually fitted → the project's capability-status doc (if present) ·
> history → `docs/dev-log/phase-snapshot-archive.md`.

- 2026-09-08: the private manuscript revision and public tutorial branch passed fresh local compilation/render, privacy, notation, receipt, and browser checks. The tutorial now uses the manuscript notation and accessible correlation labels; its source branch awaits review/merge because Pages deploys only from `main`, where another lane is active. The full 2,000-refit bootstrap campaign remains approval-gated. See `docs/dev-log/after-task/2026-09-08-final-manuscript-tutorial-verification.md` and `docs/dev-log/jae-completion/COMPLETION.md`.
