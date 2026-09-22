# Closeout: available-response red knots and reader-facing companion audit

## 1. Goal

Reanalyse red knots using all observed responses, retain model-conditional uncertainty records, and make the manuscript figures and public tutorial describe the same analysis in clear reader-facing language.

## 2. Implemented

- Replaced the 387-period complete-case red-knot analysis with an available-response analysis of 464 periods from 58 birds: 464 body-mass, 464 gizzard-mass, 387 BMR, and 464 exploration observations.
- Kept 77 BMR cells missing without imputation, retained the other responses from those periods, and recorded the response mask and missingness audit.
- Retained the rank-one shared-plus-unique covariance target. `glmmTMB` supplies the reported fit and model-conditional percentile intervals; `gllvmTMB` remains the paired implementation check.
- Rebuilt the manuscript correlation figures and table fragments from the canonical available-response campaign, with estimates above and intervals below the diagonal.
- Rebuilt the public download bundle around the current campaign, removed Arctic-charr material and retired campaign scripts, and preserved dog-only legacy intervals in a clearly labelled separate directory.
- Corrected tutorial notation rendering, the sex-group correlation labels, the two-axis ordination layout, and the stale generated-site propagation path.

## 3a. Decisions and Rejected Alternatives

The red-knot primary analysis uses available observed responses rather than complete occasions because discarding the other measured traits is not required by this Gaussian likelihood. It does not impute BMR or establish ignorable missingness. The old complete-case result is retained only as an online comparison, not as a competing manuscript analysis. The interval wording remains model-conditional; no coverage claim is made.

## 4. Files Touched

Public changes cover `analysis/`, `tutorial/`, `tools/build_companion_bundle.py`, generated public results and figures, and this report. Private manuscript changes remain only in ignored `MS/revision-2026-09-07/` and were not staged.

## 5. Checks Run

- `Rscript analysis/tests/test_bootstrap_helpers.R` passed.
- `Rscript analysis/tests/test_red_knots_available_response.R` passed, confirming 464 periods, 1,779 observed response values, and the retained mask hash.
- `Rscript analysis/30_render_manuscript_ci_materials.R --output-dir /private/tmp/ci-materials-available-response` returned `MANUSCRIPT_CI_MATERIALS_PASS`.
- `python3 tools/build_companion_bundle.py` returned `BUNDLE_PASS`.
- ZIP inspection confirmed 384 entries, the current available-response receipt, and no Arctic-charr or retired campaign scripts.
- `python3 tools/check_tutorial_math_delimiters.py` returned `TUTORIAL_MATH_DELIMITER_PASS`.
- A clean `quarto render tutorial --output-dir /private/tmp/gllvm-integration-clean-render` completed after deleting the obsolete generated site; assertions confirmed no nested `_site` directory.
- `latexmk -pdf -interaction=nonstopmode -halt-on-error main.tex` produced the private 23-page manuscript PDF.
- `git diff --check` passed.

## 6. Tests of the Tests

The available-response regression test checks the data counts and immutable mask. The bootstrap-helper regression test exercises structural covariance reconstruction. The bundle inspection independently rejects raw inputs, retired scripts, and removed-example material. The clean-render assertion detects the exact stale-site failure found by Rose.

## 7a. Issue Ledger

- Resolved: public material combined available-response point estimates with old complete-case paths.
- Resolved: a generated nested `_site` could copy obsolete 387-period tutorial files into an external render.
- Resolved: the sex-group teaching plot rendered `NA` rather than human-readable trait pairs.
- Resolved: the rank-two ordination had an unnecessarily wide, visually heavy layout.

## 8. Consistency Audit

Rose checked scientific and reader-facing consistency; Pat followed the tutorial as a new user; Florence checked figure accessibility; a Tufte-style visual review checked hierarchy, redundancy, and print-scale legibility. The final review passed. Red-knots, dogs, diagnostics, uncertainty, reporting, downloads, public scripts, figures, and the reproduction ZIP now refer to the same current red-knot analysis. The only visual residual is that the long dog attachment/attention-seeking label is dense at narrow width, though readable and accompanied by a mobile-readable table.

## 9. What Did Not Go Smoothly

The first clean external render copied an ignored, stale `tutorial/_site` directory, so its nested legacy files could have been published. The review caught it before publication. The directory was removed, the preview was rebuilt from an empty directory, and the absence of nested `_site` was asserted.

## 10. Known Residuals

The final red-knot campaign has one unstable endpoint: the within-individual body-mass communality interval. It remains recorded transparently online but is not a basis for interpretation. The public bundle excludes raw empirical input data. Live GitHub Pages deployment still needs external confirmation after push; no manuscript submission or Overleaf upload occurred.

## 11. Team Learning

A clean render must begin with no generated output directories in the source tree. Reader-visible data labels must be generated from the same semantic names that the analysis exports; changing only the plotting factor is insufficient. A visual review is an acceptance gate, not a cosmetic finishing step.

## 12. Cross-Product Coverage

Covered: source analysis, target-level bootstrap ledger, manuscript-derived figures, tutorial prose, code, downloads, ZIP contents, notation, clean render, and independent reader/visual audits. Not covered: a missingness-mechanism model, imputation, frequentist coverage study, manuscript submission, Overleaf transfer, raw-data redistribution, or live Pages deployment verification.
