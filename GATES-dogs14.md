# Fourteen-score dog analysis: acceptance ledger

OWNS: GATES-dogs14.md, analysis/dogs14/**, docs/dev-log/dogs14-audit/**, MS/**, tutorial/**, docs/dev-log/after-task/**

Scope: Reproducible two-level analysis of all fourteen annual dog scores, with a manuscript example only if the model, observation and uncertainty gates qualify.

- [x] D1: Freeze the exact private input hash, 14 score names, 900 annual rows, 100 dogs, nine records per dog, zero fractions and year support without publishing raw restricted data.
  EVIDENCE: `docs/dev-log/dogs14-audit/README.md`, `trait-audit.csv` and `nonzero-by-year.csv`; SHA-256 6990e9aa38751a0e19836bfdc3192579685de51d56fcda1dac3c2b8fe3fbecac; all 12,600 score cells observed; no raw rows or identifiers in the audit artifacts.

- [x] D2: Use one 12,600-value design and trait-specific linear year model for all 16 separately chosen between/within rank candidates. Retain objectives, fit-health diagnostics, boundaries and failed attempts.
  EVIDENCE: `analysis/cache/dogs14/grid-20260922T202203Z/{attempts,candidate_summary}.csv` and 16 retained receipts; independent `Rscript analysis/dogs14/test_grid.R analysis/cache/dogs14/grid-20260922T202203Z` returned PASS, including two deliberately corrupted negative controls. Nine first-pass fits exceed the 0.01 gradient threshold and remain in the ledger; no candidate was silently removed.

- [x] D3: Reconstruct symmetric positive-semidefinite B and W matrices from each healthy fit; compare independent starts and report AIC/BIC using the stated sample-size convention. Record a reasoned rank choice.
  EVIDENCE: `analysis/dogs14/results/rank_grid_refined.csv`, `refinement_attempts.csv`, and the private matrix-check receipts. All 16 B/W reconstructions passed symmetry, PSD and declared rank checks. Healthy local restarts reproduced B1_W1 and B3_W3 objectives and matrices; one B3_W3 restart retained a false-convergence warning. Within the examined 0:3 grid AIC favours B3_W3 (at the grid boundary), whereas BIC with software `nobs = 12600` favours B1_W1. No biological rank is selected for manuscript inference.

- [x] D4: Review zero-heavy scores, residuals, year-specific non-zero support and influential dogs. Record an explicit promote-or-retain verdict for the Gaussian working model, without a mechanical zero cutoff.
  EVIDENCE: `analysis/dogs14/results/{score_audit,score_by_year,trait_residual_screen,observation_screen_summary,rank_change_summary,suite11_change_summary}.csv`; the one-dog-row-per-record diagnostic is private in ignored `analysis/cache/dogs14/`. Strong residual skew/tails and rank/score-set sensitivity affect central correlations, while repeatability is comparatively stable. Astra independently recommends RETAIN the four-score manuscript and use 14 scores as an exploratory online lesson. This is an evidence judgment, not a zero-percentage cutoff.

- [x] D5: If promoted, validate the bootstrap generator, retain five-smoke and 20-pilot attempts, forecast runtime, and complete the primary 2,000-attempt campaign with at least 1,500 usable refits and stable headline endpoints. Retain all failures and compare a feasible paired gllvmTMB subset.
  EVIDENCE: NOT APPLICABLE because D4 returned RETAIN. No fourteen-score bootstrap was launched on the local computer, Totoro or DRAC. No fourteen-score 95% interval is claimed. The user's no-local-bootstrap routing is preserved for any later campaign.

- [x] D6: If promoted, create print-readable rank, level-specific ordination/loading, covariance-comparison and trait-uncertainty figures; make their numerical values traceable to frozen output. Otherwise preserve the four-score manuscript example and teach the 14-score diagnostic result online.
  EVIDENCE: D4 retained the manuscript example. `tutorial/dogs-fourteen.qmd` teaches the full-score data audit, B/W rank conflict, residual screen, score-set sensitivity, provisional engine check and limits without a new CI claim. `tutorial/figures/dogs14-zero-profile.*` and separate mobile-readable `dogs14-rank-grid-{aic,bic}.*` are generated from public aggregate ledgers by checked R scripts; no dog-level ordination points are published.

- [x] D7: Reconcile the supplied single-file manuscript as editing authority, preserve unaffected author wording, mark changed prose with \rev{}, compile the private PDF and visually inspect the affected pages.
  EVIDENCE: `MS/revision-2026-09-07/main.tex` is the copied latest author-supplied single-file source; the previous modular source is preserved privately as `main-modular-pre-dogs14-20260922.tex`. Because D4 retained the four-score example, only two short exploratory qualifiers and an initial capital were changed, each inside `\rev{}`; the dog results were otherwise preserved. `latexmk -pdf -interaction=nonstopmode -halt-on-error main.tex` produced a 24-page private PDF; pages 12–14, including both correlation figures and dog Table 3, were visually checked. The existing source retains a nonfatal end-of-document group warning.

- [x] D8: Render the complete online 14-score lesson and audit the start, rank, dog, diagnostics, uncertainty, report and downloads pages for consistent data, models, results, links, figures, notation and source code. Keep raw dog CSV and MS/ private.
  EVIDENCE: `quarto render tutorial` passed for all 24 pages; `python3 tools/check_site_links.py tutorial/_site` passed for all local file targets; `python3 tools/test_public_bundle_policy.py` and `Rscript analysis/dogs14/test_public_privacy.R` passed. The desktop and phone-width reader checks prompted a split AIC/BIC figure and two short display equations. The existing two broken Downloads PNG links were corrected; the check was added to the Pages deployment workflow. The raw CSV, fit cache and `MS/` remain ignored and absent from the ZIP/site.

- [x] D9: Complete Sol statistical review, Luna cross-surface audit, one Astra independent claim review, Rose reader review and print/mobile visual inspection. Report each discrepancy and disposition.
  EVIDENCE: Sol retained all fit attempts and provided the statistical review; Luna corrected navigation and downloads; Astra independently returned RETAIN; Rose's final re-read passed the rendered lesson, code path, captions, fixed-effect CSV, links, privacy boundary and manuscript qualifiers. The visual read at desktop and 390-pixel mobile width led to separate rank figures and split equations. Rose found missing refinement commands, incomplete captions and fixed-effect summaries; each was fixed and rechecked. A mismatched refinement receipt was deliberately injected and shown ineligible before the public ledger was restored.

- [ ] D10: Write the repo-visible after-task report, reconcile every gate against actual outputs, and commit/push public tutorial material only after verification.
  EVIDENCE: pending
