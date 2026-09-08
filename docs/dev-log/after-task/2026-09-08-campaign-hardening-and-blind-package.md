## 1. Goal

Harden the deferred conditional-bootstrap campaign and repair the private
anonymous JAE review artefacts, without launching the campaign or publishing
manuscript material.

## 2. Implemented

The campaign now enforces its approved first-1,500-accepted-draw stability
checkpoint and does not release an interval when exactly 1,500 usable refits
are available. Its six executors, including the capacity guard and launcher,
are SHA-256 locked and copied byte-for-byte into both public download locations
and the reproducibility bundle. A shared Bash 3-compatible capacity helper
directly samples the remote account process set by PID and Linux start time,
then fails closed on a changing or incomplete set before workers start.

The public launcher resolves the root of an extracted bundle and requires a
locally supplied ControlMaster socket variable; it no longer embeds a personal
account or server path. The public policy test now rejects that class of
identity in the ZIP and rendered site.

The tutorial's downloads and boundary language were synchronized with that
implementation. The private anonymous manuscript and supplement now use
continuous line numbers. A separate blind-review archive contains only the
anonymous sources and PDFs, bibliography, declared figures, `lineno.sty`, and
its README; the older mixed archive remains explicitly unsuitable for upload.

## 3a. Decisions and Rejected Alternatives

The full 2,000-attempt campaign remains unlaunched because the user has not
authorized it after the timed pilot. A static or lifetime `ps` CPU estimate was
rejected: it could undercount processes that exited between samples or include
the sampler itself. The shared direct `/proc` sampler instead proves identity
across the interval and withholds capacity on ambiguity. A vendored LPPL
`lineno.sty` was used inside ignored `MS/` after the local TeX package manager
did not materialize it. The historical mixed anonymous archive was retained for
local audit rather than repackaged as a submission artefact.

A hard-coded SSH socket was also rejected before public publication. The
launcher instead uses `CAMPAIGN_ROOT` and `CAMPAIGN_TOTORO_SOCKET`, so an
author configures their own extracted bundle and existing socket locally.

## 4. Files Touched

- `analysis/23_campaign_common.R`
- `analysis/24_glmm_campaign_shard.R`
- `analysis/25_aggregate_glmm_campaign.R`
- `analysis/26_gllvm_paired_concordance.R`
- `analysis/27_totoro_campaign.sh`
- `analysis/campaign_capacity_common.sh`
- `analysis/BOOTSTRAP-CAMPAIGN.md`
- `analysis/results/bootstrap/MEMORY-OBSERVATION.md`
- `analysis/results/bootstrap/campaign-executor-lock-20260907.sha256`
- `analysis/tests/test_bootstrap_campaign.R`
- `docs/dev-log/jae-completion/UNCERTAINTY-PREPARATION-2026-09-07.md`
- `tools/build_companion_bundle.py`
- `tools/test_public_bundle_policy.py`
- `tutorial/diagnostics.qmd`
- `tutorial/downloads.qmd`
- `tutorial/downloads/23_campaign_common.R`
- `tutorial/downloads/24_glmm_campaign_shard.R`
- `tutorial/downloads/25_aggregate_glmm_campaign.R`
- `tutorial/downloads/26_gllvm_paired_concordance.R`
- `tutorial/downloads/27_totoro_campaign.sh`
- `tutorial/downloads/campaign_capacity_common.sh`
- `tutorial/downloads/bootstrap/23_campaign_common.R`
- `tutorial/downloads/bootstrap/24_glmm_campaign_shard.R`
- `tutorial/downloads/bootstrap/25_aggregate_glmm_campaign.R`
- `tutorial/downloads/bootstrap/26_gllvm_paired_concordance.R`
- `tutorial/downloads/bootstrap/27_totoro_campaign.sh`
- `tutorial/downloads/bootstrap/campaign_capacity_common.sh`
- `tutorial/downloads/bootstrap/campaign-executor-lock-20260907.sha256`
- `tutorial/downloads/bootstrap/BOOTSTRAP-CAMPAIGN.md`
- `tutorial/downloads/bootstrap/MEMORY-OBSERVATION.md`
- `tutorial/downloads/bootstrap/test_bootstrap_campaign.R`
- `tutorial/downloads/bootstrap/tests/test_bootstrap_campaign.R`
- `tutorial/downloads/dogs_temporal_residual_by_year.pdf`
- `docs/dev-log/after-task/2026-09-08-campaign-hardening-and-blind-package.md`

Ignored private work also touched `MS/revision-2026-09-07/` only:
`main-anonymized.tex`, `main-anonymized.pdf`,
`supplementary-theory-anonymized.tex`, `supplementary-theory-anonymized.pdf`,
`lineno.sty`, `SUBMISSION-READINESS.md`,
`BLIND-REVIEW-PACKAGE-README.md`, and
`blind-review-package-2026-09-08.zip`. No private manuscript path was staged
or copied into the public bundle.

## 5. Checks Run

- `Rscript analysis/tests/test_bootstrap_helpers.R` — PASS.
- `Rscript analysis/tests/test_bootstrap_campaign.R` —
  `BOOTSTRAP_CAMPAIGN_FRAMEWORK_PASS`.
- `shasum -a 256 -c analysis/results/bootstrap/campaign-executor-lock-20260907.sha256`
  — all six locked executors matched.
- `bash analysis/27_totoro_campaign.sh --self-test-capacity` —
  `CAPACITY_GATE_SELF_TEST_PASS`.
- `bash analysis/27_totoro_campaign.sh --dry-run` — PASS, with no remote call.
- `python3 tools/build_companion_bundle.py` — PASS: 464 source/output files and
  no manuscript or fitted-object cache.
- `quarto render tutorial`, `python3 tools/test_public_bundle_policy.py`, and
  `python3 tools/verify_completion.py --check all` — PASS.
- `git diff --check` — PASS.
- The anonymous main and supplement compiled with `latexmk`; archive integrity,
  exact member inventory, rendered line numbers, text identity scan, and PDF
  metadata checks passed.
- Independent Astra source/executor review and independent blind-review visual
  audit both returned PASS.

The generic evidence-promotion gate is not applicable in this repository:
there is no `memory/evidence-registry.tsv`, and this slice made no evidence
promotion. The project-root after-task structure and acceptance-ledger check
passed instead.

## 6. Tests of the Tests

The campaign regression uses a synthetic `/proc` tree: a stable PID/start-time
pair yields the expected CPU delta, while an added observed PID causes the
capacity gate to fail closed. Other fixtures reject a missing source-lock
entry, a stale checkpoint, an incompatible runtime receipt, and a missing
ControlMaster socket before mocked remote work. The public-bundle policy test
compares every distributed executor copy and the ZIP bytes with the canonical
source, detects a synthetic personal ControlMaster identity, and rejects stale
public launcher copies. The direct public copies and the launcher in a freshly
extracted ZIP each passed the no-network capacity self-test. The blind archive
check rejects named source routes and unexpected members rather than only
checking that the ZIP opens.

## 7a. Issue Ledger

Resolved: the obsolete 1,000-draw stability reference; uncovered executor
scripts; an unsafe account-capacity estimate; stale top-level campaign downloads;
a public personal ControlMaster path and nonportable direct launcher copies;
and anonymous review PDFs without line numbering plus a mixed review archive.
Deferred: the live capacity snapshot, the 2,000-attempt campaign, paired
implementation concordance, percentile intervals, and any interval figure or
manuscript claim. Separate author-owned gates remain for data permissions,
declarations, final length, and final prose.

## 8. Consistency Audit

All six canonical executors match the two downloadable copies and the packaged
bundle. Both local and public policy checks reject missing or mismatched copies.
The launcher and capacity helper agree on the same 150-core cap, 32 primary
workers, 12 paired workers, and 40 GiB plus 8 GiB reserve. The public build has
no `MS/` material. The anonymous review archive has exactly its declared ten
members and its PDFs have empty Author metadata; named and anonymous source
variants compile independently.

## 9. What Did Not Go Smoothly

The first capacity design used a process sampler that was not sufficiently
robust against process turnover, and review found it before any remote work.
Replacing it exposed macOS Bash 3 compatibility constraints, which the shared
helper now accommodates. The system TeX package manager did not materialize
`lineno`, so the licensed style was vendored locally in ignored manuscript
material. The active desktop remained locked, preventing a fresh in-app
narrow-screen visual sweep; rendering and noninteractive policy checks still
completed.

## 10. Known Residuals

No live capacity measurement or campaign fit was run, so no empirical bootstrap
interval, paired concordance result, or coverage statement exists. The public
tutorial was rendered and policy-checked locally, but this latest revision has
not yet been committed or deployed. A fresh active-browser mobile inspection
remains unavailable while the desktop is locked. The manuscript still requires
the authors' decisions about data availability and permissions, declarations,
final word count, and author-led wording.

## 11. Team Learning

Memory receipt: the approved ultra-plan, project privacy rules, compute-routing
boundary, and after-task protocol shaped this slice; no brain-vault write was
made because the user did not request one. The relevant Golden Set was the
campaign safety path: executor identity, retained failure evidence, public-copy
equivalence, and no-network dry-run were all exercised. A source lock must
cover every script that can affect a result, and a downloadable executable
needs a byte-level test against its canonical source. Account CPU capacity is
only meaningful when the observed process identities are stable across the
measurement interval.

## 12. Cross-Product Coverage

Covers: the deferred Gaussian bootstrap campaign protocol; its local
executors, source lock, public downloads and bundle; rendered tutorial policy
checks; and anonymous-review packaging in ignored `MS/`.

This does NOT cover a full remote campaign, empirical percentile intervals,
frequentist coverage, rank or model-selection uncertainty, non-Gaussian
responses, manuscript submission, Overleaf synchronization, public deployment
of the current uncommitted revision, or author-owned publication metadata.
