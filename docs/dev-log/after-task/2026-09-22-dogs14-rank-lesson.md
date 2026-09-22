## 1. Goal

Run the approved fourteen-score, two-level dog analysis; promote it into the manuscript only if its model, rank, and uncertainty gates qualify; otherwise teach the qualified findings online without overstating them.

## 2. Implemented

- Froze the authorised 100-dog, nine-year, fourteen-score design and audited all 12,600 observed scores, exact zeros, and year-specific non-zero support. Restricted rows and fits remain under ignored paths.
- Fit all 16 between/within rank pairs with the same mean-model formula and data, retained initial and refinement attempts, reconstructed covariance matrices, and compared criterion-leading ranks and the eleven-score sensitivity.
- Recorded a RETAIN verdict: the four-score dog result remains the manuscript example; the fourteen-score exercise is an exploratory online lesson. No fourteen-score bootstrap was launched or interval claimed.
- Added reader-first lesson text, rank and zero-profile figures, aggregate fixed-effect point estimates, reproducible scripts, downloads, and local-link/privacy checks. Marked only the necessary manuscript references to the exploratory lesson with `\rev{}` and recompiled its private PDF.

## 3a. Decisions and Rejected Alternatives

- AIC prefers B3_W3 within the examined grid; BIC using `glmmTMB`'s 12,600-response `nobs` convention prefers B1_W1. Strong residual skew/tails and score-set sensitivity keep either rank from becoming a manuscript biological claim.
- A Gaussian parametric bootstrap could quantify conditional uncertainty, but would not validate the zero-heavy observation model or include rank-selection uncertainty. Because the promote gate failed, the approved conditional bootstrap was not run on the Mac, Totoro, or DRAC.
- The existing four-score dog manuscript result and red-knot analysis were not reanalysed. No fourteen-row manuscript table or dog-level ordination was published.

## 4. Files Touched

- Acceptance: `GATES-dogs14.md`.
- Analysis and public aggregate outputs: `analysis/dogs14/` (specification, scripts, result record, nineteen aggregate CSVs); `docs/dev-log/dogs14-audit/`.
- Tutorial and figures: `tutorial/dogs-fourteen.qmd`, `tutorial/_quarto.yml`, `tutorial/index.qmd`, `tutorial/dogs.qmd`, `tutorial/complexity.qmd`, `tutorial/downloads.qmd`, `tutorial/figures/make-dogs14-{rank,zero-profile}.R`, `tutorial/figures/dogs14-{rank-grid-aic,rank-grid-bic,zero-profile}.{png,pdf}`, `tutorial/downloads/dogs14/`, `tutorial/downloads/make-dogs14-{rank,zero-profile}.R`.
- Publication checks: `tools/build_companion_bundle.py`, `tools/check_site_links.py`, `.github/workflows/deploy-tutorial.yml`.
- Private ignored manuscript only: `MS/revision-2026-09-07/main.tex`, `main.pdf`. Raw `analysis/data/dogs.csv` and `analysis/cache/dogs14/` remain ignored.
- This report: `docs/dev-log/after-task/2026-09-22-dogs14-rank-lesson.md`.

## 5. Checks Run

- `Rscript analysis/dogs14/test_grid.R analysis/cache/dogs14/grid-20260922T202203Z`: passed identical-design, dispersion, covariance symmetry/PSD, and rank checks across all 16 candidates.
- `Rscript analysis/dogs14/export_aggregate_results.R analysis/cache/dogs14/grid-20260922T202203Z`: passed; 56 selected-route fixed-effect point estimates exported across two ranks.
- `Rscript analysis/dogs14/test_public_privacy.R`: passed for nineteen aggregate CSVs.
- `python3 tools/build_companion_bundle.py`: passed, 497 files, no raw empirical inputs. `python3 tools/test_public_bundle_policy.py`: passed after the bundle finished. `quarto render tutorial`: passed for all 24 pages. `python3 tools/check_site_links.py tutorial/_site`: passed. `git diff --check`: passed.
- `latexmk -pdf -interaction=nonstopmode -halt-on-error main.tex` in the private manuscript folder: exit 0, 24-page PDF. The existing end-inside-group warning remains.
- Desktop and 390-pixel mobile review of the rendered lesson showed legible figures and equations after splitting the AIC/BIC displays and equation. Rose's independent final read passed full figure captions and alt text, code path, fixed-effect download, manuscript qualifiers, links, and privacy.
- The after-task structure validator passed. The wrapper closeout compiler could not return green because it also scans two unrelated, pre-existing active ledgers at `.unlazy/jae-completion/GATES.md` and `GATES.md`; this dog arc did not alter those gates.
- Public commit `4c54afc` was pushed to `origin/main`; GitHub Pages run `35786187843` completed successfully. The live lesson served its new title, full AIC caption, no-interval statement and fixed-effect link; the live CSV had one header and 56 estimate rows, and the live grid script contained the path receipt.

## 6. Tests of the Tests

- The rank test deliberately corrupted two candidate-design/covariance cases and rejected both.
- A fabricated refinement receipt with a mismatched input-fit hash was retained in the ledger but excluded from fit eligibility; it was removed and the real public ledger re-exported.
- The site-link checker initially caught two pre-existing broken Downloads PNG paths; those paths were corrected and the checker then passed.
- A bundle-policy scan run concurrently with ZIP creation hit an incomplete archive; rerunning it after the builder finished passed. Bundle build and scan are now treated as sequential checks.

## 7a. Issue Ledger

- FIXED: rank-one candidate initially lacked a qualifying gradient; healthy refinement was retained and eligible AIC/BIC differences recalculated.
- FIXED: source-matching for refinement receipts, full rendered captions, complete documented refinement commands, coefficient summaries, consistent manuscript notation, and misleading wording about re-estimation.
- RETAINED: nine first-pass fits exceeded the declared gradient threshold; one local B3_W3 restart reported false convergence; two gllvmTMB point routes had close reconstructed matrices but did not pass their fit-health checks.
- CARRIED OVER, outside this approved dog scope: the author-supplied red-knot prose still quotes some older point estimates (for example body-mass repeatability 0.715), whereas its current table gives 0.682. It needs a separate manuscript consistency correction before submission.

## 8. Consistency Audit

The new dog lesson, rank chapter, four-score dog lesson, start page, Downloads page, generated figures, CSVs, scripts, ZIP, site HTML, manuscript dog references, and deployed-site workflow were checked as one reader path. The lesson distinguishes exploratory fourteen-score point estimates from the four-score manuscript results and their existing intervals. Public files contain no restricted dog rows, identifiers, or fitted objects. The PDF preserves the author's unrelated prose.

## 9. What Did Not Go Smoothly

The first figure design was too small at phone width; AIC and BIC became separate figures. Quarto ignored the initial `fig-cap` attribute on inline images, so full captions moved into image text. The first copyable workflow omitted the final selected refinement seeds. The package-policy check briefly raced the ZIP builder; a sequential rerun passed.
The hub closeout wrapper checks every local unlazy ledger, so it reported unrelated active JAE gates after this report itself passed structural validation.

## 10. Known Residuals

The fourteen-score Gaussian observation model is not validated for the most zero-heavy scores; rank and score-set sensitivities affect some correlations and direct B-minus-W contrasts. There are no fourteen-score 95% intervals, no qualified gllvmTMB replication, and no established biological ordination. The source manuscript also has pre-existing non-dog consistency and copy-editing issues, including the red-knot estimate mismatch above, outside this focused pass.

## 11. Team Learning

Memory receipt: repo route.py was run and returned no LOAD-FIRST manifest; the repository AGENTS, preparation record, prior result records, and brain read-only retrieval shaped privacy, compute routing, acceptance, and author-voice choices. The project rule prohibits writing the brain vault without explicit approval, so no brain memory was edited.

Golden Set: no hub Golden-Set regression was in scope; numerical negative controls, source-hash exclusion, privacy checks, and reader-side link checks were used for this research/tutorial slice.

A rank grid can be numerically reproducible yet biologically unstable when observation shape and trait inclusion change. Publication should show the failed attempts and the decision boundary, not only the criterion winner.

## 12. Cross-Product Coverage

Covers: fourteen-score dog data and model specification, separate B/W rank grid, candidate and failure ledgers, selected-route fixed-effect point estimates, rank and score-set sensitivity, exploratory figures, tutorial navigation/downloads, private manuscript dog cross-references, and public privacy/link checks.

does NOT cover: a qualified fourteen-score manuscript result, fourteen-score bootstrap intervals, mixed-family modelling, uncertainty from rank selection, a full red-knot manuscript correction, or a new general simulation study.
