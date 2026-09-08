# After-task report: JAE closeout and tutorial reproducibility boundaries

## 1. Goal

Close the remaining factual, build-format and reader-facing reproducibility gaps
in the JAE manuscript/tutorial revision without changing empirical results,
launching the withheld bootstrap campaign, publishing the manuscript, or
touching the active direct-to-main lane.

## 2. Implemented

- Repaired the between-individual correlation definition in both private
  manuscript variants so that it is explicitly the corresponding covariance
  divided by the two between-individual standard deviations.
- Updated the private uncertainty record to distinguish the completed smoke and
  pilot evidence from the unlaunched primary campaign.
- Added a checked XeLaTeX and PDF-1.6 `xdvipdfmx` route for named, anonymous,
  supporting-information and title-page PDFs. The local blind archive now
  contains the anonymous XeLaTeX-built PDFs.
- Clarified the public tutorial's reproducibility boundaries: recorded package
  versions are not a locked environment; installing `gllvmTMB` today retrieves
  its current development build rather than the historical 0.7.1 source state;
  and the downloadable bundle requires separately obtained authorised empirical
  inputs.

## 3a. Decisions and Rejected Alternatives

- Kept interval estimates and interval figures withheld. The retained pilot is
  engineering evidence only; the 2,000-dataset campaign still needs explicit
  approval and a live capacity check.
- Used XeLaTeX plus `xdvipdfmx -V 6 -E` for the JAE non-pdfTeX route. We did
  not down-convert the supplied PDF-1.6 conceptual figure or make unsupported
  claims about a future ScholarOne upload.
- Kept the tutorial as a reproducible record rather than representing it as a
  turnkey rerun, because the empirical inputs are intentionally absent and the
  recorded development build has no immutable source SHA.

## 4. Files Touched

- Private ignored manuscript sources, readiness notes and local blind-review
  archive were updated locally only; none were staged.
- `README.md`, `tutorial/index.qmd`, `tutorial/report-reproduce.qmd`, and
  `tutorial/downloads.qmd` were updated and rendered.
- This report records the public-facing closeout.

## 5. Checks Run

- Rebuilt named, anonymous, supporting-information and title-page PDFs through
  PDFLaTeX and XeLaTeX; XeLaTeX PDFs are PDF 1.6 and retain 19 named / 24
  anonymous main-manuscript pages.
- Confirmed no unresolved citations, references, box diagnostics or LaTeX
  warnings in the final XeLaTeX logs.
- Rebuilt the anonymous local review archive and verified its anonymous main
  (24 pages) and supplement (7 pages) with `pdfinfo`.
- Raster-inspected the XeLaTeX authorial title, Introduction, notation table
  and Figure 1 pages, plus the blind title page, for clipped text, overlap and
  notation drift.
- Ran `python3 tools/build_companion_bundle.py`, `quarto render tutorial`,
  `python3 tools/test_public_bundle_policy.py`, and
  `python3 tools/verify_completion.py --check site` / `--check privacy`.

## 6. Tests of the Tests

- The public-bundle policy test scans the source tree, rendered site and ZIP,
  so its pass tests more than the rendered HTML alone.
- The rendered HTML was searched for each reader-facing version and source
  boundary, confirming that the source edits reached the site.
- PDF metadata and page counts were inspected independently of LaTeX exit
  status.

## 7a. Issue Ledger

| Item | Status | Evidence |
|---|---|---|
| Correlation equation | Resolved | Both private variants now define the correlation from the covariance matrix. |
| XeLaTeX route | Resolved locally | PDF-1.6 outputs were built with `xdvipdfmx`. |
| Tutorial wording | Resolved locally | Rendered index and downloads pages contain the new language. |
| Full uncertainty intervals | Deferred by gate | Pilot passes; the approval-gated campaign remains unlaunched. |
| Current GitHub Pages deployment | Pending merge/deploy | Pages deploys from `main`; this branch must not merge across the active direct-main lane. |

## 8. Consistency Audit

The private manuscript, retained pilot ledger and public tutorial all retain
the same claim boundary: empirical summaries are point estimates; any future
bootstrap intervals would be conditional on the specified model and do not
establish coverage. The tutorial wording now also agrees with the public-data
policy: source code and retained summaries are supplied, while authorised
empirical inputs are not.

## 9. What Did Not Go Smoothly

The first Quarto render was blocked by a sandboxed macOS architecture query.
It was rerun with the required elevated local-render authorization and then
completed successfully. The initial XeLaTeX route defaulted to PDF 1.5, which
would have down-versioned the supplied PDF-1.6 figure; configuring
`xdvipdfmx -V 6` produced the verified PDF-1.6 outputs.

## 10. Known Residuals

- The final inclusive JAE word count still needs author-led trimming or a
  justified exception if it remains above the journal's approximate guidance.
- Exact data accession/version, permissions, author contributions,
  corresponding-author designation and ethics/permit wording remain deliberately
  unfilled until source-owner confirmation.
- A real clean-clone rerun with authorised empirical inputs and a pinned
  development-build source SHA is not yet retained.
- The tutorial source is checked on this branch, but the `main` deployment
  remains pending the active lane's safe integration decision.

## 11. Team Learning

Independent manuscript, uncertainty and tutorial audits caught one
mathematical tautology, a stale private campaign note, misleadingly broad
bundle wording, and a stale build-record statement. A final Astra review
confirmed the repaired equation, XeLaTeX route and rendered wording; a second
Astra review then checked the plain-language source-version clarification.

## 12. Cross-Product Coverage

This slice covers the manuscript's notation/build boundary and the tutorial's
reader-facing reproducibility boundary. It does NOT cover a completed
simulation study, implementation-concordance campaign, journal submission,
Overleaf synchronization, public deployment, or broad recovery/coverage
validation.
