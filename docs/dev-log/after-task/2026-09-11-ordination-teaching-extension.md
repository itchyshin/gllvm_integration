## 1. Goal

Implement the accepted tutorial-only ordination extension: teach how the fitted
shared B and W structures can be displayed without changing the manuscript or
making unearned empirical claims.

## 2. Implemented

Added a reader-led Ordination lesson, linked it from the navigation, framework,
and both empirical lessons, and supplied reproducible rank-one and rank-two
figures. The rank-one material teaches the selected empirical setting. The
rank-two material is an explicitly known-truth, six-trait simulation, with
complete R source, data, and a symbol-to-code alignment sheet.

## 3a. Decisions and Rejected Alternatives

The manuscript was left unchanged. No empirical ordination plot was invented
from saved correlation summaries because model score objects and authorized raw
inputs are not public. The lesson instead gives executable code for readers who
refit the authorized empirical examples. It labels the rendered figures as
known simulation truth, rather than as recovered fitted values.

## 4. Files Touched

- `tutorial/ordination.qmd` and navigation in `tutorial/_quarto.yml`
- framework, red-knot, and dog cross-links
- `tutorial/downloads/make-ordination-teaching.R`
- simulated data, truth ledger, symbolic-alignment sheet, and PNG/PDF figures
- this report and the current phase snapshot

## 5. Checks Run

- the deterministic figure script completed successfully
- the six-trait data contain 480 records; the B/W truth ledger has 12 rows
- Quarto rendered all 24 tutorial sources successfully
- the rendered ordination page contains the two figures, code, notation sheet,
  and downloads
- all 283 local links and assets on that page resolve
- both figures were visually inspected at rendered size
- the manuscript verifier was updated for the user-supplied `figure-v2.png`
  and its private PDF check passed
- `git diff --check` passed

## 6. Tests of the Tests

The data-dimension check fails if the intended 80-individual, six-occasion
simulation or its B/W truth ledger is not produced. The link checker resolves
every local page asset in the rendered HTML and would fail for a broken
download, figure, or navigation target. The visual inspection specifically
caught and corrected a two-axis subtitle collision before release.

## 7a. Issue Ledger

Resolved: no reader-facing explanation of why rank-one ordination has only one
axis; no honest two-axis teaching display; no single source connecting the
symbols, simulation, code, and figures; and missing cross-links from the
empirical lessons.

Deferred: empirical score-uncertainty intervals after sign/rotation alignment;
an empirical rank-two analysis; a simulation study of recovery or coverage;
and any manuscript change.

## 8. Consistency Audit

The new page uses the manuscript's $\boldsymbol{\Sigma}$,
$\boldsymbol{\Lambda}$, $\boldsymbol{\Psi}$, $\mathbf u$, and $\mathbf e$
notation. It explains `unique = TRUE` as the trait-specific component and
preserves the existing rule that reconstructed covariance and uncertainty, not
raw loading signs, carry the empirical interpretation.

## 9. What Did Not Go Smoothly

The sandboxed Quarto launcher could not query local architecture, so rendering
used the native local Quarto installation. A first visual rendering exposed a
subtitle collision in the two-axis figure; the source was shortened and the
figure regenerated before the final page render. The repository verifier also
still expected the superseded `figure.pdf`; it now accepts the supplied
`figure-v2.png` used by the private manuscript.

## 10. Known Residuals

The rank-two figure is deliberately a teaching simulation and does not claim
model recovery. The empirical fitting code is displayed but not run during the
site build because public empirical input files and fitted score objects are
not bundled. Score and loading uncertainty require explicit alignment across
bootstrap refits before they should be shown.

## 11. Team Learning

An ordination is most useful when it follows the covariance target. Showing
known simulation truth makes the link from loadings and scores to
$\boldsymbol{\Lambda}\boldsymbol{\Lambda}^{\mathsf T}+\boldsymbol{\Psi}$
clear without implying that one empirical fit has been validated by a picture.

## 12. Cross-Product Coverage

Covers public tutorial navigation, notation, figures, reproducible simulation
code, downloadable outputs, and reader-facing limitations. It does not cover
private manuscript revision, empirical data permissions, bootstrap calibration,
or GitHub Pages deployment.
