# Fourteen-score dog trait-loading ordinations

The public figures show trait-loading coordinates from two Gaussian fits that passed the numerical checks and were favoured by different criteria: rank `(1, 1)` had the lowest BIC and rank `(3, 3)` had the lowest AIC in the tested grid. AIC and BIC disagree, and rank three is the upper edge of the grid, so neither display establishes a biological rank. These plots have no fourteen-score confidence intervals.

The coordinates come from an eigendecomposition of the fitted shared covariance matrices, `Lambda %*% t(Lambda)`. This gives a reproducible display basis; it does not mean that PCA was fitted. Signs can reverse, and axes can rotate when eigenvalues are close. Between-dog and within-dog coordinates are separate.

Only trait-level loading coordinates are exported. The static rank-three figures shorten a few long trait labels for readability; the downloadable loading data retain every full score name. The source data, individual dog scores, and annual-record scores remain private. The interactive HTML files plot fourteen trait-loading endpoints per level and contain no dog points.

## Rebuild from an authorised local analysis

From the repository root, use the exact grid directory reported by your run:

```sh
Rscript analysis/dogs14/export_aggregate_results.R analysis/cache/dogs14/grid-YYYYMMDDTHHMMSSZ
Rscript analysis/dogs14/export_selected_matrices.R analysis/cache/dogs14/grid-YYYYMMDDTHHMMSSZ
Rscript tutorial/figures/make-dogs14-ordination.R \
  analysis/dogs14/results/model_canonical_loadings.csv tutorial/figures
```

The matrix exporter reads the refined fit routes from `rank_grid_refined.csv`, verifies that each refinement came from the corresponding grid fit, and records the selected fit-file hash in `ordination_source_manifest.csv`. It never refits a model. The figure script requires `ggplot2`, `ggrepel`, `plotly`, and `htmlwidgets`.

Run the aggregate checks after exporting:

```sh
Rscript analysis/dogs14/test_selected_ordination_export.R
python3 analysis/dogs14/test_ordination_public_assets.py
```

The independent dog-level fit-health and observation-model limitations are recorded in [`RESULTS.md`](RESULTS.md). Similar-looking loadings from another engine are not evidence of implementation agreement unless that engine's fit passes the declared convergence and gradient checks.
