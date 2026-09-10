# Astra review revisions — 2026-09-10

## 1. Goal

Implement the focused manuscript and companion-tutorial revisions identified by the
independent scientific review, without changing the empirical results or making a
new performance claim.

## 2. Implemented

- Added purple `\rev{}` manuscript text that states rank one is a pre-specified
  teaching restriction, distinguishes bootstrap endpoint stability from precision,
  gives nominal, raw-call and accepted-refit denominators, and connects each
  empirical sensitivity result to the relevant reported contrast.
- Added a pre-submission provenance boundary: the archive must document source
  route, supplied accession or version where available, access terms, and teaching
  subset derivation before submission.
- Added an own-data lesson that decomposes a predictor into individual mean and
  within-individual deviation before the paired `glmmTMB` and `gllvmTMB` examples.
  It explicitly maps `unique = TRUE` to `rr()` plus `diag()`.
- Added a bounded rank-grid template, public data-provenance checklist, and precise
  distinction between point summaries and model-conditional bootstrap intervals.

## 3a. Decisions and Rejected Alternatives

The manuscript continues to report the existing selected-model conditional intervals
rather than adding a new simulation study or presenting sensitivity fits as confirmatory.
The rank grid is guidance-only because it has not been fitted to a reader's data.
Raw empirical files and an invented permanent accession were rejected because neither
is authorised or verified for public redistribution.

## 4. Files Touched

- Private ignored manuscript sources: `MS/revision-2026-09-07/main.tex`,
  `MS/revision-2026-09-07/redknots-example.tex`, and
  `MS/revision-2026-09-07/dogs-example.tex`; the compiled private `main.pdf` was
  regenerated locally.
- `tutorial/use-your-data.qmd`
- `tutorial/complexity.qmd`
- `tutorial/diagnostics.qmd`
- `tutorial/downloads.qmd`
- `docs/dev-log/after-task/2026-09-10-astra-review-revisions.md`

## 5. Checks Run

- `latexmk -pdf -interaction=nonstopmode -halt-on-error main.tex` passed and
  produced a 19-page private PDF with resolved references.
- The within/between helper was run on known values and passed.
- All four generated rank-grid formula variants parsed with `glmmTMB` loaded.
- `quarto render tutorial --to html` passed in the native macOS environment.
- `git diff --check` passed; generated HTML contains every new heading and revised
  uncertainty statement.
- Rendered manuscript pages were visually inspected at print scale; purple revision
  text, interval matrices, and the data-availability paragraph remained legible.

## 6. Tests of the Tests

The predictor helper test checks the exact individual means and deviations for two
known individuals, so reversing subtraction or grouping rows incorrectly would fail.
The rank-grid construction exercises all four combinations of zero and one shared
axis; malformed `rr()` or `diag()` construction would fail formula parsing. Rendering
the full site checks the edited QMD pages within the navigation and shared theme.

## 7a. Issue Ledger

- Fixed: the own-data page asked about between/within predictor effects but its model
  example silently used one combined coefficient.
- Fixed: the tutorial described exported tables as point-only without distinguishing
  the linked interval ledger.
- Fixed: the manuscript stated accepted bootstrap counts but did not give the
  red-knot raw-call denominator or explain that endpoint stability is not precision.
- Deferred: a locked paired `gllvmTMB` bootstrap concordance run and an external
  reader completing an own-data analysis remain separate evidence tasks.

## 8. Consistency Audit

The notebook-style own-data, rank-choice, diagnostics, and downloads pages were
searched as one uncertainty and notation class. The manuscript remains the notation
authority: it uses `\boldsymbol{\Psi}` for unique-variance matrices and the tutorial
continues to use the same notation. The public pages retain the same selected-model,
model-conditional interpretation as the manuscript; no interval is relabelled as
coverage or a causal result.

## 9. What Did Not Go Smoothly

The sandboxed Quarto launcher could not read macOS hardware information and stopped
before rendering. The same command rendered successfully in the approved native
macOS environment. The generic closeout generator was rooted to the separate brain
repository, so this project report was written locally and checked with project tools.

## 10. Known Residuals

The exact source version or accession for the combined red-knot file and dog teaching
subset remains a pre-submission requirement. The rank grid is executable guidance,
not an empirical rank-selection result. The generic own-data bootstrap uses the
package-supported `gllvmTMB` route; the retained full `glmmTMB` campaign is specific
to the frozen empirical analyses.

## 11. Team Learning

Memory receipt: project privacy and manuscript/tutorial scope were recalled before
editing; they required that manuscript material remain under ignored `MS/` and that
public pages never redistribute raw empirical data.

Golden Set: not in scope; this change did not alter a registered software capability
or a known production failure class.

## 12. Cross-Product Coverage

Covers: the manuscript and public tutorial now agree about pre-specified rank,
model-conditional bootstrap interpretation, estimator-specific roles, and required
provenance records. The public tutorial covers both its `glmmTMB` formula and matched
`gllvmTMB` syntax for the own-data target.

Does NOT cover: the changes do NOT cover bootstrap coverage across data-generating
processes, a successful paired `gllvmTMB` concordance campaign, data access approval,
or empirical validation of a chosen rank for a future reader's study.
