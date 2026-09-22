# Closeout: public deployment ledger repair

## 1. Goal

Repair the failed GitHub Pages deployment without reducing the available-response public record.

## 2. Implemented

- Split the 53.25 MB target-level bootstrap ledger into two ordered public CSV parts, each about 25 MB.
- Added a manifest stating each part's row count and first and last attempt identifier.
- Updated the aggregation source, tutorial links, companion-record README, bundle builder, and deployment verifier.
- Removed retired top-level campaign scripts that a clean build could otherwise include.

## 3a. Decisions and Rejected Alternatives

The complete target-level record remains public. It was split rather than omitted or replaced by summary statistics so readers can reconstruct the published interval calculations.

## 4. Files Touched

Public analysis aggregation, generated campaign records, tutorial downloads, bundle builder, deployment verifier, and this closeout report.

## 5. Checks Run

`python3 tools/build_companion_bundle.py`, `quarto render tutorial`, and `python3 tools/test_public_bundle_policy.py` all passed locally. The verifier checks that both draw parts share headers, agree with their manifest, and appear identically in the download directory, ZIP, and rendered site.

## 6. Tests of the Tests

The failed remote log identified an outdated campaign-sync policy. The replacement validates the actual available-response sources and rejects all retired executable names and the unsplit `target_draws.csv`.

## 7a. Issue Ledger

Resolved: deployment verifier expected deleted 2026-09-08 materials. Resolved: a complete public draw ledger exceeded GitHub's recommended per-file limit.

## 8. Consistency Audit

Aggregation code writes the same two file names the tutorial links, the builder copies, the ZIP contains, and the verifier reads.

## 9. What Did Not Go Smoothly

The initial public deployment rendered successfully but failed at a stale policy verifier. The failure was useful: it exposed a mismatch between the new public record and old checks.

## 10. Known Residuals

The follow-up commit still needs the GitHub Pages workflow to complete. No raw empirical inputs or manuscript files are included.

## 11. Team Learning

When a campaign record changes shape, update the delivery verifier in the same commit. A public reproducibility ledger needs platform-size-aware partitioning.

## 12. Cross-Product Coverage

Covered: aggregation source, public files, reader links, ZIP, rendered site, and deployment verifier. Not covered: rerunning the 2,000-replicate campaign or altering its statistical results.
