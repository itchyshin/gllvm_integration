## 1. Goal

Implement the approved local companion tutorial and reproducible empirical workflows, with manuscript work kept private in ignored MS/.

## 2. Implemented

A Quarto website with twelve substantive lessons and a downloads page; matched glmmTMB/gllvmTMB analyses for red knots, dogs and charr; a house-sparrow censoring audit; and tutorial-only single-realisation simulated random slopes. Code, actual outputs, interpretation, diagnostic figures, source inputs and downloadable scripts are connected. A complete reproducibility ZIP preserves the folder structure and every helper script. The requested Nakagawa et al. response-matrix EcoEvoRxiv preprint is cited in the framework and dog lesson.

## 3a. Decisions and Rejected Alternatives

The user selected simple red-knot and dog examples for the paper, leaving charr and random-slope demonstrations to the companion. Gaussian maximum likelihood, fixed rows/scales/designs and rank-one-plus-diagonal covariance define each paired comparison. Equivalent trait-specific within-level dispersion resolved the dog/charr glmmTMB numerical difficulty. No package development or gllvm2lev dependency was introduced. Simulation examples remain tutorial-only and do not establish a universal sample-size requirement.

## 4. Files Touched

See FILES.txt for the complete public file inventory. Main groups are analysis/, tutorial/, tools/verify_completion.py, tools/render_teaching_diagram.R, this directory, README.md, .gitignore and phase pointers. Manuscript source, PDF and private reports are excluded from this inventory and remain ignored/untracked. Preparation notes already belonging to this project are retained.

## 5. Checks Run

- Fresh-directory `Rscript analysis/run_all.R`: PASS in approximately 283 seconds, with no cached fits copied. Six selected fits accepted; all displayed three-decimal summaries reproduced. Red knots and dogs reproduced identically; charr's seeded multistart rerun differed slightly below displayed precision. See reproduction.json.
- Literal reader-code checks: red knots, dogs and charr PASS, including fresh paired fits and covariance extraction. See the three reader-check receipts.
- `Rscript analysis/extensions/random-slopes.R`: executed as two deterministic teaching fits, one univariate and one multivariate. Their displayed covariance and pointwise-repeatability calculations are reproducible, but they make no recovery, sample-size, coverage or calibration claim.
- Descriptive marginal residual and quantile figures generated from accepted empirical fits; departures are interpreted explicitly and are not presented as validation of Gaussian adequacy.
- `quarto render tutorial`: PASS, fourteen rendered content files including twelve top-level pages.
- `python3 tools/verify_completion.py --check all`: checks privacy, PDF references, tutorial resources, six selected fits, covariance reconstruction/positive semidefiniteness, repeatability, communality and cross-engine agreement.
- Independent Astra scientific review: no remaining blocker for local checked-draft delivery after historical diagnostic labels were corrected. Private numerical-transfer checks pass separately.
- The public and private after-task reports pass the structural validator with all six acceptance gates satisfied. The shared closeout wrapper resolves the brain vault as its root; this task uses the project-root structural/ledger check instead.
- The final isolated Chromium audit passed all twelve pages at 1400px and 390px, including mathematical rendering, images, page width, package tabs, navigation and an actual bundle download. See browser-audit.json. The Mac remained locked; the isolated browser verified our generated local site without accessing the active desktop.

- Final revised-code `run_all.R` rerun: six healthy selected fits, successful run/hash receipts and unchanged displayed summaries; see final-rerun.json. Candidate slots were invalidated before fitting, so old fits could not be reused.
- Failure regressions: stale same-name fits, wrong hashes, missing/corrupt run receipts and diagnostic table/fit mismatches are rejected. Independent Sol review approved the final safeguards.
- Florence saw all 18 unique public tutorial figures; Tufte checked all six core charts at native and reader widths. The repaired charr panel and final figure copies pass. See figure-audit.json.
- Five advanced figures and four input/variance/censoring figures were rebuilt with ggplot2 and vector PDF outputs; deterministic numerical values remain unchanged. Figure enlargement and mobile lightboxes pass in the browser.

- Final teaching additions: four executed R table-check chunks, a current automatic health table, twelve covariance-block checks, a worked dog reporting example and an adaptable methods/results template. Independent Astra review and Quarto compilation pass; simulations remain the final lesson.

## 6. Tests of the Tests

The privacy verifier detects deliberately supplied private-link positive controls. The resource checker caught newly introduced raw-data links missing from the render; source downloads and resource copying repaired them. A script-copy audit found nine missing helper downloads; all are now included and byte-compared with the sources. The numerical checks caught the difference between historical successful optimizer messages and actual paired agreement; old attempts remain labelled historical. Reader-code execution exposed missing warm starts, undefined prepared objects and extraction issues, which were repaired before delivery. A clean-directory run exercised paths containing spaces.

## 7a. Issue Ledger

Resolved: missing dog warm start; incomplete raw-data/extraction teaching; stale charr mismatch wording; historical diagnostics labelled as current; raw-data download links; literal inline math delimiters; loading-sign comparisons; three-trait rank-two identification wording; misleading simulated fit denominators; absent requested preprint citation. The final independent bundle audit found the sparrow script/input missing from the checksum manifest; both entries are now present and all 30 hashes pass. Source identity and publication permissions remain explicit boundaries.

## 8. Consistency Audit

Current acceptance and covariance outputs agree across all three paired examples. The final framework audit added the missing explicit repeatability definition and its contrast with communality; the chasing illustration matches accepted outputs and passed independent scientific review. Tutorial source, rendered pages, figure inputs and downloads were checked together. Software teaching is confined to the companion; no private manuscript source or project link enters the website. The complete reconstruction remains separate from rendering. A prior GitHub Pages deployment serves commit `8cae0a5`; the newer local revision has not been deployed, pending confirmation of the public-data boundary.

## 9. What Did Not Go Smoothly

Initial dog/charr parameterisations found poor or nonstationary optima. An equivalent residual-dispersion formulation plus declared optimizers resolved the matched point fits. Some page text lagged behind the repaired fits and needed a global sweep. The first standalone diagnostic script tried to reconstruct a saved call's missing data symbol; using the retained fit frame and explicit newdata fixed it. Quarto requires the approved unsandboxed local renderer on this host. The locked Mac prevented the active-desktop resweep, so an isolated headless browser completed the final checks. That audit caught and verified fixes for wide equations and tables on phone screens. Independent review also caught an R data-masking ambiguity in the marginal diagnostic filter; explicit column references repaired it.

## 10. Known Residuals

These are conditional descriptive Gaussian examples, without empirical confidence intervals, rank uncertainty or a dedicated performance study. Marginal residual plots reveal departures and do not validate temporal independence. Charr's composite biological identity needs source-owner confirmation before publication. Installed package versions are recorded, but the installed builds did not retain source commit metadata. Publication, data-use permissions and permanent hosting remain separate. Private manuscript submission decisions are documented only inside MS/.

Conditional-bootstrap preparation, including the verified 20-replicate pilot,
is recorded separately in `UNCERTAINTY-PREPARATION-2026-09-07.md`. The full
campaign remains unlaunched and neither manuscript nor tutorial makes an
interval claim.

## 11. Team Learning

Memory receipt: brain recall, the project preparation/routing context, manuscript-first teaching conventions, privacy instructions and compute estimates shaped the implementation. The response-matrix citation was verified from public metadata and local full text after brain recall. No global memory or brain-vault writes were made; this is the repo-local findable distillation.

Golden Set: package-estimator regression campaigns were not in scope. Local verifier positive controls, a clean reconstruction and independently executed reader code supply the relevant regression evidence here.

Equivalent covariance targets can have materially different numerical parameterisations. Verify the reconstructed matrix, not loading signs or optimizer status alone. A reader's executable page is a separate deliverable from the script that produced the result: test both. Label historical diagnostic records so retained failures do not masquerade as current selected fits.

## 12. Cross-Product Coverage

Covers: Gaussian ML paired point summaries for the three frozen datasets; local LaTeX/PDF transfer checks; Quarto source/render/resources; the limited, explicitly simulated tutorial extensions; manuscript privacy.

This does NOT cover non-Gaussian family equivalence, interval calibration, temporal independence, rank-selection uncertainty, package releases, new package capabilities, online deployment, Overleaf synchronization or journal submission.
