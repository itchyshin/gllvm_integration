## 1. Goal

Publish the approved conditional bootstrap uncertainty record in the public tutorial, while keeping its claims, symbols, empirical-input boundary, and private manuscript boundary clear to readers.

## 2. Implemented

Added a read-only interval-release script, headline target tables for red knots and dogs, the full endpoint-stability ledger, and mirrored public downloads. The tutorial explains the \`gllvmTMB::latent(..., unique = TRUE)\` target beside the matching \`glmmTMB::rr() + diag()\` construction. Displayed formulae use the manuscript notation: \(\mathbf{u}_i\), \(\mathbf{e}_{ij}\), \(\mathbf{s}_{B,i}\), \(\mathbf{s}_{W,ij}\), \(\boldsymbol{\Sigma}\), and \(\boldsymbol{\Psi}\).

## 3a. Decisions and Rejected Alternatives

The primary point displays remain compact heatmaps. Intervals belong in linked tables because putting two percentile bounds in every matrix cell would make the B/W distinction harder to read. We released intervals only for declared headline targets that passed the retained endpoint-stability rule. The 13 unstable ancillary endpoints remain downloadable with \`stable = FALSE\`; they are not hidden or treated as decisive.

## 4. Files Touched

- \`analysis/29_release_interval_tables.R\` and retained interval results
- \`analysis/BOOTSTRAP-CAMPAIGN.md\`
- \`tools/build_companion_bundle.py\`
- Framework, red-knot, dog, diagnostics, downloads, and reporting tutorial pages
- mirrored public downloads and this report

## 5. Checks Run

- interval-release script: \`INTERVAL_RELEASE_PASS targets=184 unstable=13\`
- R parser check for the release script: PASS
- source/download mirror byte comparison: PASS
- Quarto build: 19 sources rendered, including all executable diagnostic cells
- \`python3 tools/build_companion_bundle.py\`: PASS
- \`python3 tools/test_public_bundle_policy.py\`: PASS
- rendered HTML scan: manuscript-aligned formulae and interval links present; malformed wrapped inline equations absent
- figure inspection: compact red-knot matrix labels readable at print scale
- \`git diff --check\`: PASS

## 6. Tests of the Tests

The release script refuses to publish if any headline correlation, paired B-minus-W contrast, repeatability, or B-level communality endpoint is unstable. Its input records retain every accepted draw and the endpoint-stability fields, so altering the stability ledger can change the release verdict. The public-bundle checker rejects raw empirical inputs, row-level derivatives, manuscript material, and local paths.

## 7a. Issue Ledger

Resolved: point-only tutorial wording after completed uncertainty calculations; omission of downloadable interval tables; ambiguity about \`unique = TRUE\` versus \`rr() + diag()\`; and two wrapped inline equations that lost their symbols in rendered HTML.

Deferred: a locked paired \`gllvmTMB\` interval campaign; calibration, coverage, rank-selection, and design-performance evaluation; data-use permission confirmation; manuscript submission; and Overleaf synchronisation.

## 8. Consistency Audit

The framework, worked examples, diagnostics, downloads, reporting template, and public CSVs agree on the same target: model-conditional percentile intervals from the retained \`glmmTMB\` campaign. The website follows the manuscript notation. \`MS/\` remains ignored and was not staged.

## 9. What Did Not Go Smoothly

The installed Quarto launcher probes macOS hardware in a sandboxed environment, and the temporary render home hid installed R packages. Calling Quarto’s bundled engine directly with an isolated cache and the normal R library produced a full successful render. The stale local preview server was not used as rendering evidence.

## 10. Known Residuals

The intervals are conditional on frozen data preparation, Gaussian response models, fixed effects, group keys, rank, and refit/acceptance rules. They do not establish coverage, causal interpretation, temporal independence, or general performance. The 13 ancillary unstable endpoints should not be used for decisive interpretation.

## 11. Team Learning

The reader-facing audit caught a formatting defect that source review alone missed. For mathematical tutorials, inspect rendered equations as well as their source and teach the scientific covariance target before presenting package syntax.

## 12. Cross-Product Coverage

Covers the public interval release, public tutorial rendering, notation alignment, downloadable code/results, and current privacy boundary. It does not cover the private manuscript’s authorial revision, the pending upstream \`gllvmTMB\` bootstrap fix, or a methodological performance paper.
