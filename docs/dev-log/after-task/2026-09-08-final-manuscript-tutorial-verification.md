# Final manuscript and tutorial verification — 2026-09-08

## 1. Goal

Bring the private JAE manuscript revision and the public behavioural-syndrome
companion tutorial to a review-ready, internally consistent state. Preserve the
manuscript as a biological how-to paper, use its notation as the authority, and
keep conditional uncertainty work honest and approval-gated.

## 2. Implemented

- The private manuscript pair uses `\boldsymbol{\Psi}_B` and
  `\boldsymbol{\Psi}_W` for unique-variance matrices and now permits the
  author-requested, cited one-sentence disclosure of `glmmTMB`, `rr()`, and the
  matched `gllvmTMB` companion in the Worked Examples orientation. The manuscript
  retains the exact source-specific Data availability boundary supplied by the
  author; no raw data, manuscript source, PDF, or Overleaf link entered the public
  repository.
- The tutorial and its downloadable specification were aligned to the manuscript
  symbols, including the random-slope extension. The notation checker now checks
  source and rendered HTML, and the completion verifier uses an explicit narrow
  software-disclosure policy rather than the superseded blanket ban.
- The public bundle was rebuilt from the final source and the 12 rendered tutorial
  pages were regenerated. It retains code, aggregate outputs, non-row-level
  figures, source-specific data-access guidance, and no raw empirical inputs or
  row-level derivatives.
- Conditional-bootstrap evidence was hardened: final smoke and pilot receipts,
  timing receipt, executor lock, source copies, and ledger tests are retained.
  The final pilot contains 50 attempted primary calls, 40 accepted refits, and an
  engineering forecast of 40,065 seconds (about 11.1 serial hours) for 2,000
  attempts per dataset. It is not an interval result.
- A fresh visual review found weak white text on light-orange correlation cells.
  `analysis/07_render_plots.R` now selects label colour from the rendered fill
  luminance, proves at least 4.5:1 contrast for the selected black/white label,
  and regenerated all correlation figures and their public copies. A desktop and
  390-pixel browser check confirmed the revised reader-facing layout.

## 3a. Decisions and Rejected Alternatives

The manuscript may name `glmmTMB` and its `rr()` parameterisation once because the
author explicitly requested transparent analytical attribution. Package code,
comparison mechanics, and troubleshooting remain in the companion; a broad
software manual in the manuscript was rejected. The full 2,000-refit campaign was
not launched: it has a measured forecast above 30 minutes and requires separate
authorisation, a live capacity check, and the retained source lock. Raw empirical
data were not added to GitHub or the public bundle because availability and reuse
terms differ by source. The figure repair uses background luminance rather than a
correlation-magnitude threshold, because magnitude is not a contrast measure.

## 4. Files Touched

The public repository paths changed or added in this close-out are:

- `AGENTS.md`
- `README.md`
- `analysis/07_render_plots.R`
- `analysis/21_bootstrap_uncertainty.R`
- `analysis/22_gllvm_refit_timing_smoke.R`
- `analysis/23_campaign_common.R`
- `analysis/27_totoro_campaign.sh`
- `analysis/BOOTSTRAP-CAMPAIGN.md`
- `analysis/BOOTSTRAP.md`
- `analysis/SPEC.md`
- `analysis/extensions/SYMBOLIC-MODEL.md`
- `analysis/results/bootstrap/SUPERSEDED.md`
- `analysis/results/bootstrap/campaign-executor-lock-20260908.sha256`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T051938.113419-32344/attempts.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T051938.113419-32344/forecast_100_refits.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T051938.113419-32344/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T051938.113419-32344/manifest.json`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T064242.788971-58343/attempts.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T064242.788971-58343/forecast_100_refits.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T064242.788971-58343/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323/attempts.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323/forecast_100_refits.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323/manifest.json`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/attempts.csv`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/full_campaign_forecast.csv`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/manifest.json`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/reference_matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/sensitivity_refits.csv`
- `analysis/results/bootstrap/pilot-20260908T050716.679053-7912/targets.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/attempts.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/full_campaign_forecast.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/manifest.json`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/reference_matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/sensitivity_refits.csv`
- `analysis/results/bootstrap/pilot-20260908T052531.632608-44649/targets.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/attempts.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/full_campaign_forecast.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/manifest.json`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/reference_matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/sensitivity_refits.csv`
- `analysis/results/bootstrap/pilot-20260908T054521.045830-78206/targets.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/attempts.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/full_campaign_forecast.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/manifest.json`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/reference_matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/sensitivity_refits.csv`
- `analysis/results/bootstrap/pilot-20260908T061550.090859-24447/targets.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/attempts.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/full_campaign_forecast.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/manifest.json`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/reference_matrix_checks.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/sensitivity_refits.csv`
- `analysis/results/bootstrap/pilot-20260908T063457.648164-46370/targets.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/attempts.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/full_campaign_forecast.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/manifest.json`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/reference_matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/sensitivity_refits.csv`
- `analysis/results/bootstrap/smoke-20260908T050448.581114-99921/targets.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/attempts.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/full_campaign_forecast.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/manifest.json`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/reference_matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/sensitivity_refits.csv`
- `analysis/results/bootstrap/smoke-20260908T052254.520780-40483/targets.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/attempts.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/full_campaign_forecast.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/manifest.json`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/reference_matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/sensitivity_refits.csv`
- `analysis/results/bootstrap/smoke-20260908T054230.218348-72128/targets.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/attempts.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/full_campaign_forecast.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/manifest.json`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/reference_matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/sensitivity_refits.csv`
- `analysis/results/bootstrap/smoke-20260908T061301.268234-21983/targets.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/attempts.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/full_campaign_forecast.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/manifest.json`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/reference_matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/sensitivity_refits.csv`
- `analysis/results/bootstrap/smoke-20260908T062946.308767-39313/targets.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/attempts.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/dogs_residual_temporal_check.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/frozen_dataset_replicate_seeds.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/full_campaign_forecast.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/manifest.json`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/reference_matrix_checks.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/sensitivity_matrix_comparison.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/sensitivity_refits.csv`
- `analysis/results/bootstrap/smoke-20260908T063214.319591-42100/targets.csv`
- `analysis/results/charr_correlation_heatmap.pdf`
- `analysis/results/charr_correlation_heatmap.png`
- `analysis/results/charr_correlation_matrix_B_upper_W_lower.pdf`
- `analysis/results/charr_correlation_matrix_B_upper_W_lower.png`
- `analysis/results/charr_repeatability.pdf`
- `analysis/results/dogs_correlation_heatmap.pdf`
- `analysis/results/dogs_correlation_heatmap.png`
- `analysis/results/dogs_correlation_matrix_B_upper_W_lower.pdf`
- `analysis/results/dogs_correlation_matrix_B_upper_W_lower.png`
- `analysis/results/dogs_repeatability.pdf`
- `analysis/results/manifest.csv`
- `analysis/results/red_knots_correlation_heatmap.pdf`
- `analysis/results/red_knots_correlation_heatmap.png`
- `analysis/results/red_knots_correlation_matrix_B_upper_W_lower.pdf`
- `analysis/results/red_knots_correlation_matrix_B_upper_W_lower.png`
- `analysis/results/red_knots_repeatability.pdf`
- `analysis/tests/test_bootstrap_smoke_ledger.R`
- `analysis/tests/test_gllvm_timing_smoke_ledger.R`
- `docs/dev-log/after-task/2026-09-08-final-manuscript-tutorial-verification.md`
- `docs/dev-log/jae-completion/COMPLETION.md`
- `docs/dev-log/jae-completion/PLAN.md`
- `docs/dev-log/phase-snapshot-archive.md`
- `tools/build_companion_bundle.py`
- `tools/check_manuscript_tutorial_notation.py`
- `tools/test_public_bundle_policy.py`
- `tools/verify_completion.py`
- `tutorial/charr.qmd`
- `tutorial/diagnostics.qmd`
- `tutorial/dogs.qmd`
- `tutorial/downloads.qmd`
- `tutorial/downloads/07_render_plots.R`
- `tutorial/downloads/21_bootstrap_uncertainty.R`
- `tutorial/downloads/22_gllvm_refit_timing_smoke.R`
- `tutorial/downloads/23_campaign_common.R`
- `tutorial/downloads/27_totoro_campaign.sh`
- `tutorial/downloads/DATA-AVAILABILITY.md`
- `tutorial/downloads/SPEC.md`
- `tutorial/downloads/bootstrap/21_bootstrap_uncertainty.R`
- `tutorial/downloads/bootstrap/22_gllvm_refit_timing_smoke.R`
- `tutorial/downloads/bootstrap/23_campaign_common.R`
- `tutorial/downloads/bootstrap/27_totoro_campaign.sh`
- `tutorial/downloads/bootstrap/BOOTSTRAP-CAMPAIGN.md`
- `tutorial/downloads/bootstrap/BOOTSTRAP.md`
- `tutorial/downloads/bootstrap/SUPERSEDED.md`
- `tutorial/downloads/bootstrap/campaign-executor-lock-20260907.sha256`
- `tutorial/downloads/bootstrap/campaign-executor-lock-20260908.sha256`
- `tutorial/downloads/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323/attempts.csv`
- `tutorial/downloads/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323/forecast_100_refits.csv`
- `tutorial/downloads/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323/frozen_dataset_replicate_seeds.csv`
- `tutorial/downloads/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323/manifest.json`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/attempts.csv`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/dogs_residual_temporal_check.csv`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/frozen_dataset_replicate_seeds.csv`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/full_campaign_forecast.csv`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/manifest.json`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/matrix_checks.csv`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/reference_matrix_checks.csv`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/sensitivity_matrix_comparison.csv`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/sensitivity_refits.csv`
- `tutorial/downloads/bootstrap/pilot-20260908T063457.648164-46370/targets.csv`
- `tutorial/downloads/bootstrap/test_bootstrap_smoke_ledger.R`
- `tutorial/downloads/bootstrap/test_dogs_temporal_diagnostic.R`
- `tutorial/downloads/bootstrap/test_fit_provenance.R`
- `tutorial/downloads/bootstrap/test_gllvm_timing_smoke_ledger.R`
- `tutorial/downloads/bootstrap/tests/test_bootstrap_smoke_ledger.R`
- `tutorial/downloads/bootstrap/tests/test_dogs_temporal_diagnostic.R`
- `tutorial/downloads/bootstrap/tests/test_fit_provenance.R`
- `tutorial/downloads/bootstrap/tests/test_gllvm_timing_smoke_ledger.R`
- `tutorial/downloads/charr_correlation_heatmap.pdf`
- `tutorial/downloads/charr_correlation_heatmap.png`
- `tutorial/downloads/charr_correlation_matrix_B_upper_W_lower.pdf`
- `tutorial/downloads/charr_correlation_matrix_B_upper_W_lower.png`
- `tutorial/downloads/charr_repeatability.pdf`
- `tutorial/downloads/dogs_correlation_heatmap.pdf`
- `tutorial/downloads/dogs_correlation_heatmap.png`
- `tutorial/downloads/dogs_correlation_matrix_B_upper_W_lower.pdf`
- `tutorial/downloads/dogs_correlation_matrix_B_upper_W_lower.png`
- `tutorial/downloads/dogs_repeatability.pdf`
- `tutorial/downloads/manifest.csv`
- `tutorial/downloads/red_knots_correlation_heatmap.pdf`
- `tutorial/downloads/red_knots_correlation_heatmap.png`
- `tutorial/downloads/red_knots_correlation_matrix_B_upper_W_lower.pdf`
- `tutorial/downloads/red_knots_correlation_matrix_B_upper_W_lower.png`
- `tutorial/downloads/red_knots_repeatability.pdf`
- `tutorial/framework.qmd`
- `tutorial/house-sparrows.qmd`
- `tutorial/preparation.qmd`
- `tutorial/random-slopes.qmd`
- `tutorial/red-knots.qmd`
- `tutorial/report-reproduce.qmd`

Ignored private manuscript files were edited and compiled locally under
`MS/revision-2026-09-07/`; they are deliberately not staged or published.

## 5. Checks Run

- `latexmk -xelatex -interaction=nonstopmode -halt-on-error main.tex` and the
  anonymised equivalent: completed successfully earlier in this revision; current
  PDF/log checks passed through `python3 tools/verify_completion.py --check all`.
- `python3 tools/verify_completion.py --check all`: passed privacy positive
  controls, manuscript PDF/reference/scope checks, all 12 rendered tutorial pages,
  and the retained six-fit covariance/repeatability/communality/engine agreement
  audit.
- `python3 tools/check_manuscript_tutorial_notation.py --rendered`: passed.
- `python3 tools/test_public_bundle_policy.py`: passed after the final bundle build.
- `python3 tools/build_companion_bundle.py`: passed, reporting 614 public
  source/output files and no manuscript or fitted-object cache.
- `quarto render tutorial`: completed successfully after the final source and
  figure refresh.
- `Rscript analysis/tests/test_bootstrap_smoke_ledger.R`: passed.
- `Rscript analysis/tests/test_gllvm_timing_smoke_ledger.R`: passed.
- `Rscript analysis/tests/test_bootstrap_campaign.R` and
  `bash analysis/27_totoro_campaign.sh --dry-run`: passed; all six executor hashes
  and deterministic partitions verified, with `NO_REMOTE_CALL` recorded.
- `Rscript analysis/07_render_plots.R`, a luminance probe, source/public byte
  comparisons, and manifest MD5 verification: passed.
- `git diff --check`: passed.
- Independent reviews: Astra claims/statistical audit passed; Rose visual audit
  found and then confirmed the contrast repair. Root also inspected the refreshed
  red-knot matrix and the live local tutorial at desktop and 390-pixel width.

## 6. Tests of the Tests

`verify_completion.py --check selftest` now includes a positive control that
accepts the exact permitted Worked Examples disclosure but rejects `glmmTMB` added
outside that orientation. The privacy test still detects deliberately supplied
private links. The bootstrap ledger tests reject schema, hash, route, and manifest
count tampering; the campaign dry run independently validates the six locked
executors without remote access. The contrast probe verifies that a 0.76
orange-cell label is dark while a deep-blue label is light, and the renderer stops
if its selected foreground has less than 4.5:1 contrast.

## 7a. Issue Ledger

Resolved: stale completion policy that contradicted the author's permitted package
disclosure; manuscript/tutorial symbol drift; data-availability wording that could
be read as a blanket licence claim; stale rendered notation; a syntax omission in
the gllvmTMB timing manifest writer; stale campaign pilot/lock pointers; and the
final visual contrast defect in correlation matrices.

Deferred: the approval-gated full bootstrap and paired implementation refits;
interval calculation; coverage, recovery, rank, missingness, and design
simulation; external verification of data licences and permanent archive accessions;
main-branch merge/Pages deployment; Overleaf synchronization; and manuscript
submission.

## 8. Consistency Audit

The Rose audit treated the first notation and visual defect as a class: it swept
source pages, public Markdown mirrors, generated HTML, downloadable scripts, ZIP
contents, sibling correlation matrices, and provenance manifests. The final source
and public copies of the plotting code and manifest are byte-identical. The active
manuscript is the notation authority; all core tutorial pages and the random-slope
extension now follow it. Claims/statistical review found no statement that converts
the pilot into confidence intervals, cross-engine bootstrap agreement, or a
licensing assertion. The main branch is intentionally untouched while a separate
direct-to-main lane remains active.

## 9. What Did Not Go Smoothly

The generic close-out generator resolved its own Shinichi-brain root and tried to
write outside this repository, so it was not used for output. This report was
created in the repository and checked directly with the structural validator.
A first regular-expression version of the software-scope policy over-escaped TeX
braces; its manuscript test failed immediately and the corrected narrow policy now
has a positive-control self-test. Local browser preview required a localhost server
outside the sandbox; it was started solely for inspection and terminated after the
check.

## 10. Known Residuals

The private manuscript remains a draft for the author's final textual work. The
full bootstrap is not run and no manuscript or website confidence interval is
claimed. Its final pilot forecast is about 11.1 serial hours before any capacity
routing, so a separate approved campaign plan remains necessary. The tutorial is
checked locally on this branch; GitHub Pages deploys only from `main`, which has an
active foreign direct-to-main lane. The current public Pages URL therefore remains
the previously deployed version until the reviewed branch is merged. Source data
permissions and permanent archives remain source-owner/pre-submission decisions.

## 11. Team Learning

Memory receipt: the task used the recalled private-manuscript/public-tutorial
boundary, source-specific data-provenance rule, approval-gated compute rule, and
Rose principle. No external brain-vault or global-memory write was made because the
user did not explicitly request one.

Golden Set: manuscript-private-link, source/rendered notation, public-bundle
redaction, bootstrap ledger, timing receipt, campaign executor lock, and
correlation-label contrast cases were checked. Broad inferential simulation,
external licensing, live Pages deployment, and journal submission were not in
scope.

A reader-facing verification rule must reflect an explicit author decision rather
than preserve an earlier blanket policy. For gradient colour scales, choose label
colour from the actual fill luminance and prove contrast; an effect-size threshold
cannot establish accessibility.

## 12. Cross-Product Coverage

Covers: private manuscript compilation and scope checks; the narrowly disclosed
analysis implementation; source and rendered notation across core tutorials;
public-code/data redaction; bootstrap smoke/pilot/timing receipt integrity;
locked deferred-campaign executors; aggregate point-summary figures; source/public
copy parity; desktop and 390-pixel local browser layout; and fresh independent
claims and visual review.

This does NOT cover empirical bootstrap intervals, coverage or recovery evidence,
rank-selection uncertainty, a live Totoro capacity check or remote run, new
empirical data acquisition or reuse permission, permanent archives/Zenodo,
GitHub main merge or Pages deployment, Overleaf synchronization, or journal
submission.
