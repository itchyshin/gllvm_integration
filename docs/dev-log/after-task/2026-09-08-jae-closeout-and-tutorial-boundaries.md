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
- Rechecked the live JAE guidance, corrected the private readiness record's
  obsolete journal link and word-count rule, and added the required final
  ``Synthesis and applications'' label to both numbered Summaries. The updated
  named and anonymous convenience PDFs now match the verified XeLaTeX outputs.
- Clarified the public tutorial's reproducibility boundaries: recorded package
  versions are not a locked environment; installing `gllvmTMB` today retrieves
  its current development build rather than the historical 0.7.1 source state;
  and the downloadable bundle requires separately obtained authorised empirical
  inputs.
- Made the core empirical lessons explicit that their preparation and fit code
  is recorded rather than run while the site renders, and made the reporting
  page's output table legible at narrow mobile widths.
- Hardened the unexecuted bootstrap executor. A paired `gllvmTMB` check now
  withholds concordance when either example has no retained paired target grid;
  the primary RSS guard is source-locked, retains a timestamped breach or
  withholding receipt, signals only a freshly revalidated PID/start-time pair
  after a measured breach, and fails closed if its receipt cannot be written.
- Added the no-fit, no-network RSS regression to the public bundle, including
  tests for an unreadable or changed process identity, a sampled memory breach,
  and a failed audit-receipt write.
- Made the Downloads and deferred-campaign pages easier to use with distinct
  PDF link labels, named supersession links, short campaign sections, a
  body-level Downloads contents list, and no empty breadcrumb or decorative
  download icon.
- Reconciled the final independent audits: the supersession record now names
  the specific invalid and obsolete pilot artifacts rather than inferring their
  status from directory dates; the public mirror, ZIP and rendered page were
  regenerated. The closeout audit now records the actual named/anonymised PDF
  page counts and citations, and the private readiness note labels old pdfTeX
  logs as historical rather than current diagnostics.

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
- Kept the deferred campaign unlaunched. The hardened launcher is an
  approval-gated execution framework, not bootstrap evidence or a substitute
  for a dedicated coverage and recovery study.

## 4. Files Touched

- Private ignored manuscript sources, readiness notes and local blind-review
  archive were updated locally only; none were staged.
- `README.md`, `tutorial/index.qmd`, `tutorial/report-reproduce.qmd`,
  `tutorial/red-knots.qmd`, `tutorial/dogs.qmd`, `tutorial/charr.qmd`,
  `tutorial/downloads.qmd`, and `tutorial/styles.css` were updated and rendered.
- `analysis/26_gllvm_paired_concordance.R`,
  `analysis/campaign_capacity_common.sh`, `analysis/27_totoro_campaign.sh`,
  `analysis/BOOTSTRAP-CAMPAIGN.md`, their locked public copies, and the
  companion-bundle builder now retain the reviewed deferred-campaign boundary.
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
  and Figure 1 pages, the updated Summary and Conclusions pages, plus the blind
  title page, for clipped text, overlap and notation drift.
- Ran `python3 tools/build_companion_bundle.py`, `quarto render tutorial`,
  `python3 tools/test_public_bundle_policy.py`,
  `python3 tools/verify_completion.py --check all`, and the bootstrap framework
  regression checks.
- Recomputed and checked the six-file executor SHA-256 lock; ran the shell
  syntax check, no-fit RSS guard regression, capacity self-test, no-network
  partition dry run, structural extraction regression, retained-pilot
  verification, and campaign-framework regression.
- After the reconciliation, reran `python3 tools/build_companion_bundle.py`,
  `quarto render tutorial`, `python3 tools/test_public_bundle_policy.py`, and
  `python3 tools/verify_completion.py --check all`; all passed. Source,
  public-download and ZIP copies of the supersession record are byte-identical.

## 6. Tests of the Tests

- The public-bundle policy test scans the source tree, rendered site and ZIP,
  so its pass tests more than the rendered HTML alone.
- The rendered HTML was searched for each reader-facing version and source
  boundary, confirming that the source edits reached the site.
- An independent visual review checked the updated output table at 390 px and
  confirmed the empirical-code status labels in every affected core lesson.
- PDF metadata and page counts were inspected independently of LaTeX exit
  status.
- The RSS regression substitutes a fake `/proc` tree and a fake signal sink,
  so it proves the critical withholding paths without touching a live worker,
  fitting a model, or contacting Totoro. Astra independently reproduced the
  receipt-write failure and confirmed the repaired status is 75 with no signal.

## 7a. Issue Ledger

| Item | Status | Evidence |
|---|---|---|
| Correlation equation | Resolved | Both private variants now define the correlation from the covariance matrix. |
| XeLaTeX route | Resolved locally | PDF-1.6 outputs were built with `xdvipdfmx`. |
| Current JAE format record | Resolved locally | The Summary label and current guideline link/word-count rule are recorded; article type remains author/editor-confirmed. |
| Tutorial wording | Resolved locally | Rendered index and downloads pages contain the new language. |
| Tutorial mobile/status clarity | Resolved locally | The narrow report table wraps and empirical-code labels distinguish retained analysis from site rendering. |
| Deferred campaign safety | Resolved as framework only | Locked no-fit regressions cover breach, identity change, unreadable accounting and audit-receipt withholding; no campaign has run. |
| Downloads accessibility | Resolved locally | Descriptive link labels, section hierarchy, no breadcrumb landmark and no unlabelled download icon are present in the rendered pages. |
| Supersession and closeout records | Resolved locally | Explicit artifact status replaces the ambiguous date rule; current manuscript page/citation evidence and historical-log status are recorded. |
| Full uncertainty intervals | Deferred by gate | Pilot passes; the approval-gated campaign remains unlaunched. |
| Current GitHub Pages deployment | Pending merge/deploy | Pages deploys from `main`; this branch must not merge across the active direct-main lane. |

## 8. Consistency Audit

The private manuscript, retained pilot ledger and public tutorial all retain
the same claim boundary: empirical summaries are point estimates; any future
bootstrap intervals would be conditional on the specified model and do not
establish coverage. The tutorial wording now also agrees with the public-data
policy: source code and retained summaries are supplied, while authorised
empirical inputs are not. The deferred campaign documentation uses the same
boundary: source-locked safeguards are public, but its intervals, paired
concordance results and resource use remain unexecuted.

## 9. What Did Not Go Smoothly

The first Quarto render was blocked by a sandboxed macOS architecture query.
It was rerun with the required elevated local-render authorization and then
completed successfully. The initial XeLaTeX route defaulted to PDF 1.5, which
would have down-versioned the supplied PDF-1.6 figure; configuring
`xdvipdfmx -V 6` produced the verified PDF-1.6 outputs.

The first Astra campaign review found two safety defects: a stored PID could
be reused before a cleanup signal, and an audit-receipt write failure could be
masked. Both were repaired before the executor lock and all public mirrors
were regenerated. The first visual review found ambiguous PDF links and a
dense campaign page; these were repaired and checked in the rendered HTML.

## 10. Known Residuals

- The intended JAE article type still needs author/editor confirmation. For a
  Research Article, the final inclusive count must include title-page, abstract,
  tables and figure legends but exclude references and Supporting Information.
- Exact data accession/version, permissions, author contributions,
  corresponding-author designation, ethics/permit wording, and a truthful
  author-approved AI-use disclosure remain deliberately unfilled until
  source-owner confirmation.
- A real clean-clone rerun with authorised empirical inputs and a pinned
  development-build source SHA is not yet retained.
- A second live-browser screenshot after the final text-only accessibility
  changes was unavailable because the local Mac locked. The initial 1440 px
  and 390 px audit found no overflow; the final rendered DOM check confirms
  the repaired labels, hierarchy and navigation semantics.
- The tutorial source is checked on this branch, but the `main` deployment
  remains pending the active lane's safe integration decision.

## 11. Team Learning

Independent manuscript, uncertainty and tutorial audits caught one
mathematical tautology, a stale private campaign note, misleadingly broad
bundle wording, and a stale build-record statement. A final Astra review
confirmed the repaired equation, XeLaTeX route and rendered wording; a second
Astra review then checked the plain-language source-version clarification. An
independent visual audit caught and confirmed the mobile table and code-status
repairs. In the deferred campaign, Astra's adversarial review caught the
PID-reuse and receipt-withholding defects before they reached the public
launcher; the Florence/Tufte visual audit caught the link-label and hierarchy
repairs.

## 12. Cross-Product Coverage

This slice covers the manuscript's notation/build boundary and the tutorial's
reader-facing reproducibility boundary, including an approval-gated bootstrap
executor. It does NOT cover a completed simulation study,
implementation-concordance campaign, journal submission, Overleaf
synchronization, public deployment, or broad recovery/coverage validation.
