## 1. Goal

Close the bootstrap attempt-ledger evidence gap before any remote uncertainty campaign. Every attempted refit must retain the health evidence specified in the approved uncertainty plan, for both engines, and the public tutorial copies must reproduce the same source.

## 2. Implemented

The primary `glmmTMB` and paired `gllvmTMB` ledgers now use declared empty schemas and row constructors. Each raw attempt records its engine, objective and gradient finite-status flags, an explicit boundary status, Hessian availability, matrix-check result, acceptance decision and failure reason. Resume and aggregation paths reject a ledger with a changed schema, missing required fields, contradictory finite-status fields or invalid boundary labels. The source lock was refreshed and every changed source, test and campaign note was copied into the public download bundle.

## 3a. Decisions and Rejected Alternatives

The initially identified gap concerned the primary `glmmTMB` ledger, but the same evidential standard applies to the paired `gllvmTMB` concordance check. Both were repaired together. We retained an explicit `not_evaluated` label when a fit or matrix extraction does not make a boundary assessment possible; we did not infer a passed Hessian or a non-boundary result from absent output. No bootstrap refits, confidence intervals, remote capacity check or Totoro launch were performed here.

## 4. Files Touched

- `analysis/23_campaign_common.R`
- `analysis/24_glmm_campaign_shard.R`
- `analysis/25_aggregate_glmm_campaign.R`
- `analysis/26_gllvm_paired_concordance.R`
- `analysis/BOOTSTRAP.md`
- `analysis/BOOTSTRAP-CAMPAIGN.md`
- `analysis/results/bootstrap/campaign-executor-lock-20260907.sha256`
- `analysis/tests/test_bootstrap_campaign.R`
- `tutorial/downloads/23_campaign_common.R`
- `tutorial/downloads/24_glmm_campaign_shard.R`
- `tutorial/downloads/25_aggregate_glmm_campaign.R`
- `tutorial/downloads/26_gllvm_paired_concordance.R`
- `tutorial/downloads/bootstrap/23_campaign_common.R`
- `tutorial/downloads/bootstrap/24_glmm_campaign_shard.R`
- `tutorial/downloads/bootstrap/25_aggregate_glmm_campaign.R`
- `tutorial/downloads/bootstrap/26_gllvm_paired_concordance.R`
- `tutorial/downloads/bootstrap/BOOTSTRAP.md`
- `tutorial/downloads/bootstrap/BOOTSTRAP-CAMPAIGN.md`
- `tutorial/downloads/bootstrap/campaign-executor-lock-20260907.sha256`
- `tutorial/downloads/bootstrap/test_bootstrap_campaign.R`
- `tutorial/downloads/bootstrap/tests/test_bootstrap_campaign.R`
- `docs/dev-log/jae-completion/BOOTSTRAP-LEDGER-REPAIR-2026-09-08.md`

## 5. Checks Run

- `Rscript analysis/tests/test_bootstrap_campaign.R`: pass (`BOOTSTRAP_CAMPAIGN_FRAMEWORK_PASS`).
- `Rscript analysis/tests/test_bootstrap_helpers.R`: pass (`bootstrap structural extractor regression: PASS`).
- `bash analysis/27_totoro_campaign.sh --dry-run`: pass; validates all six locked executors, deterministic partitions and makes no remote call.
- `shasum -a 256 -c analysis/results/bootstrap/campaign-executor-lock-20260907.sha256`: all six source files pass.
- `python3 tools/build_companion_bundle.py`, `quarto render tutorial`, `python3 tools/test_public_bundle_policy.py` and `python3 tools/verify_completion.py --check site`: pass; the site has twelve substantive pages and the public bundle remains redacted.
- `python3 tools/verify_completion.py --check all`: pass for privacy, PDF references, site resources and saved empirical analysis checks.
- `git diff --check`: pass.
- Exact byte comparisons between every campaign source and both public download copies: pass (`PUBLIC_COPY_SYNC_PASS`).

## 6. Tests of the Tests

The campaign framework regression includes no-fit resume fixtures and schema-tamper checks. It rejects a ledger missing the new fields and a ledger whose recorded finite-status flags contradict retained numerical values. The source-lock test independently detects changed executors; the dry run proves the repaired lock and deterministic workload partitions are reachable without touching Totoro. The public-policy checker retains positive controls for private-link detection, so a passing rendered site is meaningful rather than merely an empty scan.

## 7a. Issue Ledger

Resolved: P2 pre-launch evidence defect in which raw attempt rows did not retain explicit engine, objective-finite, gradient-finite and boundary-status fields despite the health code calculating them. The repair covers the primary and paired engines, their resume paths and their aggregators.

Deferred: the approval-gated full campaign, live Totoro capacity check, empirical refits, interval calculation and any manuscript/tutorial interval claim.

## 8. Consistency Audit

The repair was applied to both sibling engines rather than only the reported primary path. The schemas are checked at initialization/resume and again before aggregation; aggregators require the recorded fields when deciding eligibility. Documentation distinguishes the `glmmTMB` total-variance boundary from the `gllvmTMB` unique-component boundary, and the rendered public copies are byte-identical to their sources. An independent statistical review verified the schema, validators, tamper rejection, refreshed lock and dry run after the repair.

## 9. What Did Not Go Smoothly

An initial standalone test source of the paired-engine script attempted to run its command-line entry point. Loading it with `GLLVM_CAMPAIGN_LIBRARY_ONLY=1`, as its own interface requires for library use, isolated the schema test and confirmed the expected behavior. The broader framework test was already configured correctly and passed unchanged.

## 10. Known Residuals

The full bootstrap campaign has not been launched. No interval, coverage, recovery, sample-size or calibration claim is earned. Before any remote work, the user must explicitly authorize the source-locked launch and a live Totoro capacity check must pass. The ledger repair establishes auditability of a future campaign; it does not establish the scientific adequacy of the frozen Gaussian models or of the proposed bootstrap approximation.

## 11. Team Learning

Memory receipt: Existing project/manuscript privacy and public-tutorial boundaries were recalled before the repair; no brain-vault or global-memory write was made because the user did not authorize one.

Golden Set: campaign schema, source-lock, resume and public-copy regressions were in scope and run; package-estimator recovery or coverage campaigns were not in scope.

When acceptance relies on a row-level ledger, calculated fit-health values must be stored as evidence rather than reconstructed from incomplete output later. A fix in the primary estimator requires an immediate sibling audit of paired engines, resume paths, aggregators, locked public copies and teaching documentation.

## 12. Cross-Product Coverage

Covers: both primary and paired-engine attempt schemas; failed and fitted rows; checkpoint/resume validation; aggregation eligibility; source locks; public script and note copies; local site build and redaction policy.

This does NOT cover a live Totoro capacity check, a remote campaign, empirical bootstrap output, confidence intervals, model-selection uncertainty, recovery or coverage performance, source-data permissions, deployment to `main`, Overleaf synchronization or journal submission.
