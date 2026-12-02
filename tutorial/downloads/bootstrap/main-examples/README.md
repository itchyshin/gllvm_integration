# Recalculate the charr and dog bootstrap intervals

These two compressed files contain derived target values from the retained paired parametric-bootstrap refits. Each row is one target from one retained refit. The `draw` number was freshly assigned after shuffling; it is not the campaign's original replicate number. Rows from the same draw remain together so that between-minus-within contrasts retain their pairing.

The files contain no animal records, subject IDs, seeds, fitted model objects, campaign replicate numbers, or response hashes. They are analysis results, not the raw study data.

| Example | Attempted refits | Retained paired draws | Included targets |
|---|---:|---:|---|
| Arctic charr | 2,000 | 1,066 | Between- and within-fish correlations, their direct contrasts, communalities, communality contrasts, and repeatabilities |
| Dogs | 1,200 | 1,095 | Between- and within-dog correlations, their direct contrasts, communalities, communality contrasts, and repeatabilities |

Run the included base-R script from the repository root:

```sh
Rscript --vanilla tutorial/downloads/bootstrap/main-examples/summarise-draws.R charr
Rscript --vanilla tutorial/downloads/bootstrap/main-examples/summarise-draws.R dogs
```

The script writes percentile summaries to `analysis/cache/tutorial-data/`. It uses the 2.5th, 50th, and 97.5th percentiles with R's default type 7 quantile rule. The retained draws reproduce the saved intervals for the selected model fits. They do not let a reader rerun the original simulate-and-refit campaigns, inspect failed refits, or establish interval coverage. The intervals remain conditional on each fitted model, response pattern, rank, and recorded retention rules.

The exact campaign archives are not included. A separate private export receipt records how these draw-only files were made and which archived summaries they reproduce.
