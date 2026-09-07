# Red-knots reader-block check — 2026-09-06

Scope: `tutorial/red-knots.qmd` only. No site rendering was requested or run.

## Self-contained preparation

The page now reads `data/bird/knot_data.csv` directly, cites the supplied
red-knot readme, makes `RNR:year:replicate` before filtering, retains the 387
four-trait complete rows, standardises each selected response, and creates the
shared long data frame. It loads both fitting packages explicitly and no longer
uses an RDS object for the primary preparation or fitting path.

## Executed reader code

Ran the visible raw-preparation, glmmTMB, gllvmTMB, and covariance-extraction
blocks with R 4.6.0, glmmTMB 1.1.14, and gllvmTMB 0.7.1. Wall time for the
successful fit-and-extract check was 11.8 seconds.

| engine | objective | maximum absolute difference from accepted total/shared/unique B/W matrices |
|---|---:|---:|
| glmmTMB | 1803.354202164870 | 4.72e-16 |
| gllvmTMB | 1803.354202333269 | 4.996e-16 |

The comparison covered all 12 engine × tier × covariance-part matrices after
aligning the saved CSV's alphabetical trait order to the fitted matrix order.
The page now exposes B/W total, shared, and unique matrices for both engines,
plus correlations, repeatability, and communalities. The input-preview and
reusable heatmap scripts are visible in expandable sections.

The prose values also match the accepted gllvmTMB point summaries after
rounding: B correlations mass--gizzard 0.759, mass--BMR 0.541, and
gizzard--BMR 0.411; W off-diagonal correlations range from 0.056 to 0.125;
repeatabilities are 0.715, 0.155, 0.161, and 0.410.

The runtime emitted gllvmTMB's expected tiny `sigma_eps` informational message;
the tutorial extractor uses `link_residual = "none"`, matching the accepted
component covariance tables.
