## 1. Goal

Implement the approved local companion tutorial and reproducible empirical workflows, with manuscript work kept private in ignored MS/.

## 2. Implemented

A Quarto website with eleven substantive lessons and a downloads page; matched glmmTMB/gllvmTMB analyses for red knots, dogs and charr; a house-sparrow censoring audit; and tutorial-only single-realisation simulated random slopes. Code, aggregate result tables, non-row-level figures, bootstrap-engineering records, interpretation, and downloadable scripts are connected. The redacted reproducibility bundle preserves the public code and derived artifacts needed to inspect the workflow; raw empirical inputs and empirical row-level residual derivatives are deliberately withheld pending reuse-term verification. The requested Nakagawa et al. response-matrix EcoEvoRxiv preprint is cited in the framework and dog lesson.

## 3a. Decisions and Rejected Alternatives

The user selected simple red-knot and dog examples for the paper, leaving charr and random-slope demonstrations to the companion. Gaussian maximum likelihood, fixed rows/scales/designs and rank-one-plus-diagonal covariance define each paired comparison. Equivalent trait-specific within-level dispersion resolved the dog/charr glmmTMB numerical difficulty. No package development or gllvm2lev dependency was introduced. Simulation examples remain tutorial-only and do not establish a universal sample-size requirement.

## 4. Files Touched

See FILES.txt for a local-source inventory, not a public release manifest. It intentionally lists local raw inputs and row-level derivatives that the checked Pages artifact and reproducibility bundle exclude. The public release boundary is enforced by `tools/test_public_bundle_policy.py`; manuscript source, PDF and private reports remain excluded in ignored `MS/`. Preparation notes already belonging to this project are retained.

## 5. Checks Run

- Fresh-directory `Rscript analysis/run_all.R`: PASS in approximately 283 seconds, with no cached fits copied. Six selected fits accepted; all displayed three-decimal summaries reproduced. Red knots and dogs reproduced identically; charr's seeded multistart rerun differed slightly below displayed precision. See reproduction.json.
- Literal reader-code checks: red knots, dogs and charr PASS, including fresh paired fits and covariance extraction. See the three reader-check receipts.
- `Rscript analysis/extensions/random-slopes.R`: executed as two deterministic teaching fits, one univariate and one multivariate. Their displayed covariance and pointwise-repeatability calculations are reproducible, but they make no recovery, sample-size, coverage or calibration claim.
- Local-only descriptive marginal residual and quantile derivatives were generated from accepted empirical fits; departures are interpreted explicitly and are not presented as validation of Gaussian adequacy. These row-level derivatives and their empirical point plots are withheld from the public Pages artifact and reproducibility bundle.
- `quarto render tutorial`: PASS, with twelve substantive rendered HTML pages and its linked download documents.
- `python3 tools/verify_completion.py --check all`: checks privacy, PDF references, tutorial resources, six selected fits, covariance reconstruction/positive semidefiniteness, repeatability, communality and cross-engine agreement.
- Independent Astra scientific review: no remaining blocker for local checked-draft delivery after historical diagnostic labels were corrected. Private numerical-transfer checks pass separately.
- The public and private after-task reports pass the structural validator with all six acceptance gates satisfied. The shared closeout wrapper resolves the brain vault as its root; this task uses the project-root structural/ledger check instead.
- A historical isolated Chromium audit passed all twelve pages at 1400px and 390px, including mathematical rendering, images, page width, package tabs, navigation and a then-current bundle download. See `browser-audit.json`. Its visual evidence is retained, but it is superseded as a statement about current public contents by the redacted release-policy check below. The Mac remained locked; the isolated browser verified the generated local site without accessing the active desktop.
- `python3 tools/test_public_bundle_policy.py`: PASS for the current redacted `tutorial/_site` and `tutorial/downloads/reproduction.zip`. It rejects raw empirical inputs, empirical row-level derivatives, direct links to those materials, and local absolute-path signatures.
- Deferred campaign runtime-contract regression: `BOOTSTRAP_CAMPAIGN_FRAMEWORK_PASS` and the structural-extraction regression pass. The checks reject a changed R/package runtime, missing or incompatible checkpoint receipt, and a tampered primary-runtime provenance record before any model fit. The separately retained gllvmTMB version record is bound by a public SHA-256 lock.

- Conditional-uncertainty campaign outcome, 8 September 2026: the approved source-locked primary Totoro campaign completed 2,000 nominal generated data sets for each example under R 4.5.3 and `glmmTMB` 1.1.14. It retained 1,898 accepted red-knot refits from 3,116 raw calls and 1,993 accepted dog refits from 2,000 raw calls. The declared headline correlations, paired B-minus-W contrasts, repeatabilities, and between-level communalities met the endpoint-stability rule. A separate read-only release script therefore publishes their 95% percentile intervals as conditional on the frozen model and analysis specification. Thirteen ancillary covariance or communality endpoints did not meet that stability tolerance; their bounds remain visible with `stable = FALSE` and are not used for decisive interpretation. The first 100 paired `gllvmTMB` refits completed, but the original locked aggregation rejected a 5e-16 CSV round-trip difference in a stored subtraction. The fixed checker and regression test are retained for a future locked campaign; the paired aggregate remains a future implementation check.
- Current Pages deployment: merge commit `20a9f43` completed GitHub Actions run 34250377968 successfully. The build reconstructed the public bundle, rendered the tutorial, passed public-output verification, and deployed Pages. The live framework and Downloads pages contain the manuscript-aligned notation and current bootstrap-withholding statement.

- Final revised-code `run_all.R` rerun: six healthy selected fits, successful run/hash receipts and unchanged displayed summaries; see final-rerun.json. Candidate slots were invalidated before fitting, so old fits could not be reused.
- Failure regressions: stale same-name fits, wrong hashes, missing/corrupt run receipts and diagnostic table/fit mismatches are rejected. Independent Sol review approved the final safeguards.
- Florence and Tufte completed the retained visual review recorded in `figure-audit.json`, including native and reader-width checks of the core charts. The prior figure and PDF counts belong to the pre-redaction artifact and are superseded; they are not an inventory of the current public bundle or Pages artifact.
- The retained pre-redaction ggplot/PDF export record documents the visual work, but its figure set is not a claim about the current redacted release. Current public output is limited to the policy-allowed non-row-level figures and derived summaries.

- Final teaching additions: four executed R table-check chunks, a current automatic health table, twelve covariance-block checks, a worked dog reporting example and an adaptable methods/results template. Independent Astra review and Quarto compilation pass; simulations remain the final lesson.
- The dog temporal screen aggregates B-conditional, W-unsubtracted residuals by year and records descriptive lag-one values. Its current-fit provenance, four-score annual grid, finite outputs and non-interval interpretation are tested; it does not claim temporal independence or prescribe an AR1 model.

## 6. Tests of the Tests

The privacy verifier detects deliberately supplied private-link positive controls. The resource checker first exposed raw-data links; the current release replaces them with authorised-acquisition guidance and `tools/test_public_bundle_policy.py` rejects raw inputs, row-level derivatives, and direct rendered links to them. A script-copy audit found nine missing helper downloads; the public code copies are now included and byte-compared with their local sources. The numerical checks caught the difference between historical successful optimizer messages and actual paired agreement; old attempts remain labelled historical. Reader-code execution exposed missing warm starts, undefined prepared objects and extraction issues, which were repaired before delivery. A clean-directory run exercised paths containing spaces.

## 7a. Issue Ledger

Resolved: missing dog warm start; incomplete raw-data/extraction teaching; stale charr mismatch wording; historical diagnostics labelled as current; raw-data download links replaced by authorised-acquisition guidance; literal inline math delimiters; loading-sign comparisons; three-trait rank-two identification wording; misleading simulated fit denominators; the absent requested preprint citation; and deferred-campaign runtime/provenance gaps. The former 30-hash manifest and its raw-input entries remain useful local reproducibility evidence, but are superseded as proof of public-bundle contents because the redacted release deliberately withholds those inputs and row-level derivatives. Source identity and publication permissions remain explicit boundaries.

## 8. Consistency Audit

Current acceptance and covariance outputs agree across all three paired examples. The final framework audit added the missing explicit repeatability definition and its contrast with communality; the chasing illustration matches accepted outputs and passed independent scientific review. Tutorial source, rendered pages, figure inputs and downloads were checked together. The manuscript transparently names the cited `glmmTMB`/`rr()` analysis once in the Worked Examples orientation and points to the matched `gllvmTMB` companion; package teaching remains in the companion. No private manuscript source or project link enters the website. The redacted Pages/bundle release began at `ea8b286`; the conditional-interval update is recorded by commit `5a12094` and pull request #11. The public framework page contains the manuscript-aligned notation, and the Downloads page links the conditional interval ledgers with their endpoint-stability flags. The policy covers the Pages artifact and bundle. Repository source-tree visibility is a separate access-control boundary; the GitHub repository was observed private immediately before deployment.

## 9. What Did Not Go Smoothly

Initial dog/charr parameterisations found poor or nonstationary optima. An equivalent residual-dispersion formulation plus declared optimizers resolved the matched point fits. Some page text lagged behind the repaired fits and needed a global sweep. The first standalone diagnostic script tried to reconstruct a saved call's missing data symbol; using the retained fit frame and explicit newdata fixed it. Quarto requires the approved unsandboxed local renderer on this host. The locked Mac prevented the active-desktop resweep, so an isolated headless browser completed the final checks. That audit caught and verified fixes for wide equations and tables on phone screens. Independent review also caught an R data-masking ambiguity in the marginal diagnostic filter; explicit column references repaired it.

## 10. Known Residuals

These are conditional descriptive Gaussian examples. The public ledgers provide model-conditional percentile intervals for the declared headline targets, while 13 ancillary endpoints remain flagged as unstable; neither result supplies rank uncertainty, coverage calibration, or a dedicated performance study. Marginal residual plots reveal departures and do not validate temporal independence. Charr's composite biological identity needs source-owner confirmation before publication. A reader needs authorised copies of the empirical inputs to run the complete workflows; the public release deliberately withholds those files and row-level derivatives. Installed package versions are recorded, but the installed builds did not retain source commit metadata. Publication, data-use permissions and permanent hosting remain separate. Private manuscript submission decisions are documented only inside `MS/`.

Conditional-bootstrap preparation, including the verified 20-replicate pilot,
is recorded separately in `UNCERTAINTY-PREPARATION-2026-09-07.md`. The full
campaign subsequently completed. Its headline target intervals are published as
model-conditional percentile summaries; 13 ancillary endpoints remain explicitly
flagged as unstable and are not used for decisive interpretation.

## 11. Team Learning

Memory receipt: brain recall, the project preparation/routing context, manuscript-first teaching conventions, privacy instructions and compute estimates shaped the implementation. The response-matrix citation was verified from public metadata and local full text after brain recall. No global memory or brain-vault writes were made; this is the repo-local findable distillation.

Golden Set: package-estimator regression campaigns were not in scope. Local verifier positive controls, a clean reconstruction and independently executed reader code supply the relevant regression evidence here.

Equivalent covariance targets can have materially different numerical parameterisations. Verify the reconstructed matrix, not loading signs or optimizer status alone. A reader's executable page is a separate deliverable from the script that produced the result: test both. Label historical diagnostic records so retained failures do not masquerade as current selected fits.

## 12. Cross-Product Coverage

Covers: Gaussian ML paired point summaries for the three frozen datasets; local LaTeX/PDF transfer checks; Quarto source/render/resources; the checked redacted Pages/bundle policy; the limited, explicitly simulated tutorial extensions; and manuscript privacy.

This does NOT cover non-Gaussian family equivalence, interval calibration, temporal independence, rank-selection uncertainty, package releases, new package capabilities, a later change in repository access control, Overleaf synchronization or journal submission.
