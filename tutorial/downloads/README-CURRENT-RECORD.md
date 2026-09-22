# Current companion record

This public bundle supports the current red-knot available-response analysis and the unchanged dog teaching example. It contains no empirical raw-data files.

For red knots, use `01_freeze_data.R`, `02_fit_paired_models.R`, `21_bootstrap_uncertainty.R`, `35_totoro_available_response_campaign.sh`, and `36_aggregate_available_response_campaign.R`. Their companion result is the 464-period, 1,779-observation analysis with its fixed BMR response mask.

The dog interval files are retained separately under `tutorial/downloads/bootstrap/dogs-legacy/` because the dog analysis was unchanged in this revision. They must not be used as red-knot evidence.

Arctic-charr material and retired campaign scripts are intentionally excluded from this bundle because they are not part of the current tutorial.


## Target-level bootstrap draws

The complete target-level draw ledger is split into `target_draws_part_01.csv` and `target_draws_part_02.csv` so that each public GitHub file remains below the platform size limit. The parts retain the original row order. `target_draws_manifest.csv` records the row counts and first and last attempt identifiers for each part. Read both files with the same columns and concatenate their rows in part-number order.
