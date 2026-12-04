# Companion records

The current worked examples are nine-trait Arctic charr and ten-score dogs. The reproduction ZIP includes the inputs under `tutorial/data/`, the fitting and plotting scripts, and the saved results. The charr and dog draws in `tutorial/downloads/bootstrap/main-examples/` support recalculating the published interval endpoints from retained targets. See the tutorial's Report and reproduce page for the commands.

## Archived four-trait red-knot campaign

The earlier adjusted red-knot model used 464 periods and 1,779 observed responses with its fixed BMR response mask. Its preparation, fitting, bootstrap and aggregation scripts are retained with the archived result. This campaign is distinct from the current six-trait intercept-only red-knot lesson.

The archived target-level bootstrap ledger is split into `target_draws_part_01.csv` and `target_draws_part_02.csv` under `tutorial/downloads/bootstrap/available-response/`. The parts retain the original row order. `target_draws_manifest.csv` records the row counts and first and last attempt identifiers. Concatenate the rows in part-number order using the same columns.

The files in `tutorial/downloads/bootstrap/dogs-legacy/` belong to the earlier four-score dog analysis. Use `tutorial/downloads/bootstrap/main-examples/` for the manuscript dog model.
