## 1. Goal
Refresh the checked behavioural-syndrome tutorial and retained analysis after a
structural Charr covariance-extraction defect was found, while keeping the
manuscript private and the full uncertainty campaign approval-gated.

## 2. Implemented
The structural extractor now uses the frozen declared W-variance source for
all three examples: an explicit diagonal block for red knots and trait-specific
Gaussian dispersion for dogs and Charr. The report finalizer now screens the
unique variance that dispersion represents. A five-replicate smoke and a fresh
20-replicate source-locked pilot passed; the latter retained 50 raw calls, 40
accepted nominal refits, and a 37,980.65-second serial forecast. The tutorial
now includes an accessible dog time screen, its code and retained aggregate
outputs, an explicit free-y-scale label, and synchronized downloadable
bootstrap source/test files.

## 3a. Decisions and Rejected Alternatives
The previous pilot was not relabelled as current after the frozen helper and
specification changed. It remains retained for audit, while the campaign utility
uses the fresh source-locked pilot. The full 2,000-replicate campaign was not
started: it still requires explicit user authorization and a live Totoro
capacity check. The new dog screen is descriptive; it does not provide an
interval, establish temporal independence, or justify an AR1 model.

## 4. Files Touched
`analysis/bootstrap_helpers.R`, `analysis/05_finalize_results.R`, the bootstrap
and dog-temporal tests, `analysis/results/`, `analysis/results/bootstrap/`,
`tutorial/diagnostics.qmd`, `tutorial/downloads/`,
`tools/build_companion_bundle.py`, and the JAE completion records. Ignored
`MS/` was checked but not tracked, copied, synchronized, or published.

## 5. Checks Run
`Rscript analysis/tests/test_bootstrap_helpers.R`,
`Rscript analysis/tests/test_bootstrap_campaign.R`,
`Rscript analysis/tests/test_dogs_temporal_diagnostic.R`, and
`Rscript analysis/21_bootstrap_uncertainty.R --verify` for the current pilot
all passed. `python3 tools/verify_completion.py --check all`,
`python3 tools/test_public_bundle_policy.py`, `python3 tools/build_companion_bundle.py`,
`quarto render tutorial`, and `git diff --check` also passed. The figure was
viewed at export scale; a subtitle clipping defect was fixed and rechecked.

## 6. Tests of the Tests
The campaign framework's resume fixture initially failed because the frozen
hash guard correctly rejected the older pilot after the helper changed. A fresh
smoke and pilot restored a coherent source lock. The dog temporal test rejects
missing or non-consecutive annual records. The public-bundle build now checks
that the nested tutorial copies of the extractor and its tests are synchronized
from analysis rather than relying on a manually stale snapshot.

## 7a. Issue Ledger
Resolved: Charr's declared dispersion W diagonal was incorrectly treated as a
missing `diag()` block during fresh finalization; stale nested public bootstrap
files; incomplete dispersion-boundary reporting; a missing residual-by-year
screen; and a clipped figure subtitle. Deferred: all claim-bearing interval
estimates, paired 100-data-set gllvmTMB concordance, and broad recovery or
coverage simulations.

## 8. Consistency Audit
The current pilot's five frozen source/fit hashes match its manifest. The six
selected paired point fits reconstruct B/W covariance, repeatability, and
communality. The downloadable nested bootstrap code matches the analysis
source byte for byte, current pilot links resolve after rendering, and the
policy check finds no manuscript, raw empirical input, row-level derivative,
or local-path leak.

## 9. What Did Not Go Smoothly
The fresh report run exposed an extractor branch that covered dogs but not
Charr. The appropriate repair was a declared source map, not a numerical
heuristic. That changed the pilot's frozen source hash, so the old pilot could
not honestly remain campaign-eligible. A visual review then found that adding
the y-scale note overflowed the figure subtitle; splitting it over two lines
and increasing figure height resolved the export-scale layout problem.

## 10. Known Residuals
The updated tutorial revision is locally rendered, checked and deployed. Public
commit `22eaed2` completed GitHub Actions run 34189727498 successfully; the
homepage, Downloads page, diagnostics page and current pilot manifest returned
HTTP 200, while the removed raw-data path returned HTTP 404. The manuscript is
a checked private draft, not a submission-ready package: its publication
metadata, permissions, author declarations, and final author-led prose remain
outside this slice.

## 11. Team Learning
An independent extractor review caught stale nested downloads and missing
formula-semantics regression coverage. A Florence/Tufte visual review caught
the need to label free y-scales, and direct export inspection caught the
resulting subtitle overflow. A fresh Astra review confirmed the current
source lock, conditional uncertainty wording, analysis boundaries, and public
privacy boundary. Keeping the source lock fail-closed made the required pilot
rerun visible instead of letting stale engineering evidence look current.

## 12. Cross-Product Coverage
Covers: structural covariance extraction for the selected Gaussian point fits;
bounded simulate-refit smoke/pilot evidence; report-level boundary handling;
the dog descriptive temporal screen; rendered tutorial links, figures,
downloads, and public redaction; and private-manuscript exclusion.

This does NOT cover a completed 2,000-replicate campaign, percentile intervals,
frequentist coverage, rank-selection uncertainty, non-Gaussian equivalence,
temporal-independence inference, raw-data redistribution permission, Overleaf
synchronization or journal submission.
