# Closeout: complete examples and companion scope

## 1. Goal

Make the public behavioural-syndrome companion complete for the red-knot and dog examples, remove the non-GLLVM house-sparrow lesson, and keep manuscript material local.

## 2. Implemented

- Added a checked export of all dog intercepts and score-specific linear year effects, with Wald intervals.
- Added complete model-conditional interval tables for red knots and dogs, including direct B-minus-W correlation contrasts.
- Removed the house-sparrow descriptive lesson and every public navigation, script, downloadable artifact, result record, manifest entry, and data-availability reference associated with it.
- Rebuilt the companion bundle and rendered the 12-chapter tutorial site.

## 3a. Decisions and Rejected Alternatives

The manuscript keeps its selected illustrative results and interval figures; the companion retains the complete empirical records and executable materials. The house-sparrow lesson was removed because it was a descriptive suitability audit, not a fitted GLLVM example. It was not retained as a generic cautionary page because it would imply that every site chapter is part of the demonstrated GLLVM workflow.

## 4. Files Touched

Public source changes are recorded in commit `a698f33`, including `analysis/`, `tutorial/`, `tools/`, `README.md`, and `.gitignore`. Deleted paths include the house-sparrow page, audit scripts, derived result CSVs, and latency-figure scripts. New paths include `analysis/30_export_dogs_fixed_effects.R`, its test, and public copies of the fixed-effect CSV and export script.

## 5. Checks Run

- `Rscript analysis/06_write_results.R` completed.
- `Rscript analysis/18_write_manifest.R` completed.
- `python3 tools/build_companion_bundle.py` returned `BUNDLE_PASS`.
- `python3 tools/test_public_bundle_policy.py` returned `PUBLIC_BUNDLE_POLICY_PASS`.
- `quarto render tutorial` completed successfully.
- `python3 tools/verify_completion.py --check all` returned privacy, paper, site, and analysis pass verdicts.
- A source and rendered-site search found no remaining house-sparrow references; the stale rendered page was absent.

## 6. Tests of the Tests

The public-bundle policy test scans the generated bundle for local paths and withheld empirical material. The completion verifier independently checks the tutorial inventory, resource resolution, privacy boundary, manuscript PDF, and retained analysis outputs. The rendered site check confirmed the two new complete-interval headings and no house-sparrow HTML page.

## 7a. Issue Ledger

- Resolved: the prior tutorial included a non-GLLVM house-sparrow descriptive audit.
- Resolved: full dog fixed-effect output was not exported as a reproducible public result.
- Resolved: extended empirical intervals were only available as download ledgers rather than displayed within both worked-example lessons.

## 8. Consistency Audit

Searched all tutorial navigation, preparation, reproduction, download, manifest, bundle-policy, and generated-result surfaces for the removed lesson. All source references were removed before rendering. The Start page now declares 12 teaching chapters, matching the sidebar and verifier inventory. Red-knots and dogs each display complete trait and correlation/contrast interval records.

## 9. What Did Not Go Smoothly

The manuscript transfer and repository work use different roots. The standard brain closeout helper attempted to write into the brain repository, so this project-local report was written directly instead. The Quarto render requires execution outside the restricted sandbox because it queries the operating-system architecture.

## 10. Known Residuals

The live GitHub Pages deployment was not independently reachable from the available web reader after the push. The pushed source and locally rendered site are verified; GitHub Pages deployment status remains external-state confirmation. Manuscript sources and the current Overleaf ZIP remain ignored under `MS/` and are intentionally absent from the public commit.

## 11. Team Learning

When a teaching lesson falls outside the claimed method family, remove its whole dependency graph: page, navigation, scripts, data documentation, generated records, manifests, build exclusions, and rendered output. A complete empirical tutorial needs the reader-visible tables as well as downloadable ledgers.

## 12. Cross-Product Coverage

The public companion scope change covers ✓ source QMD pages, navigation, download bundle, reconstruction scripts, manifests, generated results, policy tests, local render, and public Git commit. It does NOT cover ✗ publication, a GitHub Pages deployment receipt, manuscript submission, Overleaf upload, raw empirical data redistribution, or a new statistical analysis campaign.
