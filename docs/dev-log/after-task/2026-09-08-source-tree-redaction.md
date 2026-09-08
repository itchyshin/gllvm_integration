## 1. Goal

Align the Git-tracked tutorial source tree with the documented withholding of
empirical inputs and row-level derivatives, while retaining the local files
needed for authorised analysis reruns.

## 2. Implemented

Removed raw empirical inputs, duplicated input workbooks, row-level residual
tables, and their point-based diagnostic figures from this branch's Git index.
The files remain byte-for-byte in the local working tree and are now ignored.
The public-policy checker now also scans `git ls-files`, so an excluded Quarto
resource cannot remain downloadable through the repository source. Reader
guidance now explains that a clean clone needs parent data directories created
before an authorised input is placed at its documented path.

## 3a. Decisions and Rejected Alternatives

All current empirical inputs were withheld, including the local Arctic charr
workbook. Dryad's CC0 policy supports later redistribution in principle, but
the local workbook has not yet been re-downloaded and matched to the official
record. Keeping it local is therefore the consistent conservative choice.
History rewriting and a direct merge to `main` were rejected: the current
repository is private, an active direct-main lane exists, and ordinary
untracking does not erase historical blobs. No raw file was deleted locally.

## 4. Files Touched

- `.gitignore`
- `README.md`
- `tools/test_public_bundle_policy.py`
- `tutorial/preparation.qmd`
- `tutorial/downloads.qmd`
- `tutorial/downloads/DATA-AVAILABILITY.md`
- `analysis/data/`, `data/`, and `tutorial/downloads/data/` (untracked only;
  local bytes retained)
- `analysis/results/marginal_residuals.csv`, plus withheld residual and input
  preview assets under `tutorial/downloads/` and `tutorial/figures/` (untracked
  only; local bytes retained)
- this report

## 5. Checks Run

- `python3 tools/build_companion_bundle.py` — PASS; 464 public source/output
  files and no manuscript or fitted-object cache.
- `quarto render tutorial` — PASS; 19 sources rendered.
- `python3 tools/test_public_bundle_policy.py` — PASS for the Git index, ZIP,
  rendered site, public links, local-path signatures, and campaign-copy sync.
- `python3 tools/verify_completion.py --check all` — PASS for privacy, PDF,
  12 rendered substantive pages, and retained point-analysis checks.
- `git check-ignore` confirmed every removed raw input and derivative is
  ignored; `git ls-files` found no policy-matched input or derivative path.
- `git diff --check` — PASS.

## 6. Tests of the Tests

Temporarily force-staged `analysis/data/dogs.csv`, then ran the policy checker.
It failed with `Git source tree tracks withheld empirical material:
analysis/data/dogs.csv`. The path was immediately removed from the index and
the checker passed again. Existing policy fixtures continue to test local-path
and private-ControlMaster detection.

## 7a. Issue Ledger

Resolved: tracked-source exposure of raw dog, red-knot, charr, house-sparrow,
and prospective-study inputs; duplicate tutorial inputs; row-level residual
tables; and point-based empirical diagnostic files.

Deferred: direct verification and redistribution of the official Arctic charr
download; source-holder permission for dogs, red knots, and house sparrows;
removal from older Git history; and integration into `main` after the active
direct-main lane is clear.

## 8. Consistency Audit

The audit swept the three policy-protected raw-input roots, all policy-named
derivatives, rendered-site filenames, ZIP members, and direct HTML links.
The tutorial's data-availability page, root README, preparation page, and
Downloads page now all describe the same source-tree/site/bundle boundary.
The scripts that regenerate locally withheld diagnostics remain public; the
redacted rendered pages do not reference their output assets.

## 9. What Did Not Go Smoothly

The existing checker covered the rendered site and bundle but not the Git
source tree, which revealed the discrepancy late in the final audit. The
repository lane-lease and generic closeout helpers attempted to write outside
the workspace and were blocked by filesystem permissions; the report was
created directly in the repository. Quarto's architecture probe also required
the approved local escalation before it could render.

## 10. Known Residuals

This change affects the current branch's next commit only. `origin/main`,
earlier commits, and older remote branch tips still contain the historical
blobs. The live repository was verified private on 2026-09-08; that is not a
substitute for a deliberate history/access decision before changing
visibility. The full bootstrap campaign and any interval claims remain
unlaunched and withheld.

## 11. Team Learning

Memory receipt: the routed behavioural-syndrome record required private
manuscript material and a public reproducible tutorial, with privacy and
provenance rechecked before edits. Two independent reviews (Astra and Rose)
confirmed the source-tree gap, the conservative data decision, and the need to
scope claims to the next committed branch. Golden Set: not applicable; no
estimator or mathematical implementation changed.

## 12. Cross-Product Coverage

Covers: current-index exclusion of raw empirical inputs and row-level
derivatives; ignored local rerun inputs; source-tree, ZIP, site, direct-link,
and local-path policy checks; and clean-clone acquisition guidance.

This does NOT cover source-holder reuse permission, verification of a fresh
official charr download, removal from Git history or other remote refs, a
merge/deployment to `main`, a completed bootstrap campaign, empirical
intervals, manuscript submission, or Overleaf synchronization.
