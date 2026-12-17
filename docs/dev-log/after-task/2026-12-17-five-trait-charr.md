# Charr with five traits and two shared axes at each level

## 1. Goal

Revise the manuscript and tutorial around the checked five-trait Charr fit and its bootstrap. Provide a private preview for review.

## 2. Implemented

The manuscript and lesson use distance, exit time, centre visits, border duration and angular velocity. They describe the two fixed variance components, the 20-minute trial and 383 retained refits. Figure 2 uses the same estimates, scores and intervals.

## 3a. Decisions and Rejected Alternatives

The manuscript candidate starts from the December full-width-key build. The tutorial starts from the published review build. The existing nine-trait preparation script still audits the workbook. The new fit script selects the five traits and applies the checked covariance constraints.

## 4. Files Touched

The manuscript Charr section and Figure 2, the Charr lesson and related tutorial pages, the fitting and figure scripts, and the figure inputs and saved bootstrap target draws.

## 5. Checks Run

The 33-page manuscript compiled and Figure 2 was inspected in the PDF. A fresh ZIP extraction prepared and refitted Charr, reproduced both focal correlations within 0.000001, recalculated 50 bootstrap summaries and redrew Figure 2. The 35 figure intervals agree with the replay to within 0.000000000001. Chrome opened the key pages at 1,440 and 390 pixels. All twenty correlation asterisks agree with the unrounded intervals. The bundle policy and site link checks passed.

## 6. Tests of the Tests

The first manifest regeneration used CRLF and failed the whitespace check. The writer now uses LF. The bundle policy caught a stale copy of the manifest builder in the preview, which was updated before replaying the check.

## 7a. Issue Ledger

| Finding | Revision |
|---|---|
| The nine-trait 2/2 fit distorted focal correlations and repeatabilities | The five-trait 2/2 fit agrees closely with the matched diagnostic reference. |
| Late emergence reduces time to accumulate distance | The fixed 20-minute window is explained beside the conclusion. |
| Bootstrap refits frequently reached a variance boundary | The fit and bootstrap use the same two small fixed variances and report 383 of 400 retained refits. |

## 8. Consistency Audit

The same figure PDF supplies the manuscript and the tutorial download. Conditional mean scores were calculated from the fitted Gaussian covariance and rotated with the loadings. The 1,185 fish scores and 2,370 trial scores omit identifiers. The Dogs figure and input files remained on the base versions.

## 9. What Did Not Go Smoothly

The constrained fit uses a parameter map that depends on the checked package versions. The script verifies those versions and both fixed variance values before writing fresh results.

## 10. Known Residuals

The new fit command was exercised on macOS. Its publication candidate remains local. Bootstrap percentile intervals describe the fitted model and retained refits.

## 11. Team Learning

Compare a reduced-rank example with the same-trait reference and the available univariate results before using it to teach biological interpretation. Describe fixed measurement windows beside the result they affect.

## 12. Cross-Product Coverage

This covers the private manuscript PDF, the local tutorial and its ZIP. This does NOT cover a native Windows refit, a new coverage simulation or a live deployment.
