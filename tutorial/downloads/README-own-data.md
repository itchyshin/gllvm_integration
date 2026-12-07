# Start with your own repeated-trait data

Download `own_data_starter.R` into your analysis folder. It uses base R, reads
your CSV, checks its structure, and returns a prepared long data frame and an
audit. It does not fit models or change your original CSV.

Your CSV should have one row per individual, recorded occasion, and trait:

| animal_id | visit | trait | value | temperature |
|---|---|---|---:|---:|
| bird_1 | first | boldness | 2.3 | 15 |
| bird_1 | first | activity | 4.1 | 15 |
| bird_1 | first | exploration | 1.2 | 15 |
| bird_1 | first | aggression | 0.6 | 15 |
| bird_1 | second | boldness | 2.8 | 18 |

This is a layout illustration, not enough observations to fit a model. Include
the remaining traits and repeated occasions for your individuals. A visit label
such as `first` may repeat across individuals: the script combines the individual
and visit into a globally unique occasion key. Use a recorded period that makes
biological sense for joint trait measurements. If individuals are numbered anew
within each site, first create a globally unique individual identifier.

In R, run:

```r
source("own_data_starter.R")
prepared <- prepare_own_data(
  csv_path = "my_traits.csv",
  individual_col = "animal_id", occasion_col = "visit",
  trait_col = "trait", value_col = "value",
  traits = c("boldness", "activity", "exploration", "aggression"),
  predictor_cols = "temperature", # character() when there are no predictors
  missing = "stop", standardise = TRUE,
  design_col = NULL                 # e.g. "year", to audit coverage by year
)
my_long <- prepared$data
head(my_long)
prepared$audit
prepared$trait_audit
prepared$repeats
prepared$scaling
```

Replace the file path and column names with yours. Trait names must exactly match
the values in your trait column; their specified order becomes the matrix order.
For categorical predictors, choose factors and their reference levels explicitly
after preparation. For example, `my_long$sex <- factor(my_long$sex,
levels = c("female", "male"))` applies only if you included a `sex` predictor with
those labels. Check the spelling and levels against your original data first.

The script stops on duplicate individual–occasion–trait rows, missing identifiers,
text in the numeric response column, infinite values, constant retained traits,
or a lack of repeated structure. Predictors must be constant across trait rows
within an occasion. It reports missing values and absent trait rows separately.
It retains single-occasion individuals with a warning when other individuals do
have repeats, and reports the full retained repeat distribution.

Incomplete occasions stop the default run after printing trait-pair coverage.
Compare the count of animals with both traits somewhere in their records, visits
with both traits measured together, and animals with at least two such visits.
Setting `design_col` to an existing occasion-level variable such as `year` or
`treatment` gives you the same counts by group. Add it to `predictor_cols` only
if you want it available for the mean model.

- Choose `missing = "complete_occasions"` if your question is addressed by visits
  for which all selected traits and predictors were measured. The audit counts
  the observed measurements lost when you remove incomplete visits.
- Choose `missing = "observed_responses"` for the tutorial's checked Gaussian
  `gllvmTMB` route when you want to retain each observed measurement, including
  from partially measured visits. Visits with zero observed selected traits
  are omitted. Supply complete, consistent predictor values for every visit that
  contributes a response. Repair missing or inconsistent predictors or revise
  your mean model explicitly before proceeding.

After rerunning, compare input and retained rows in `pair_audit`. If you set
`design_col`, also compare them in `design_pair_audit`. For the six Red Knots
traits, observed responses retain 464 visits and 2,101 measurements versus
161 visits and 966 measurements with the complete-occasion rule. Both rules
leave 0 joint gizzard–feeding visits in year 0 and 161 in year 1. Consider why
values are missing and revisit the comparison if either choice leaves little
joint coverage where you need it.

If temperature varies both between animals and across their visits, run
`my_long <- add_within_between(my_long, "temperature")` to create columns for
the animal mean and the visit's departure from that mean. Use your own numeric
predictor name and change both terms in the model formula. The helper uses one
temperature value per retained visit to calculate each animal's mean.

Standardisation is performed separately for each trait on the retained rows. The
means and standard deviations are saved so you can explain the response scale.
It does not make bounded, censored, or strongly non-Gaussian data Gaussian. Apply
scientifically justified transformations before this step and retain their code.

The output has `value`, `trait`, `individual`, and `occasion` columns, ready to
replace the corresponding long data frame in the tutorial's model formulas.
Keep the model's mean predictors aligned with the columns you prepared. If you
want to bootstrap a fit with the tutorial's named occasion, follow the setup
on the Use your own data page for the checked 0.9.1 build of `gllvmTMB`. A
rank-one-plus-unique structure is not automatically identifiable for every trait
count; read the rank lesson before choosing a rank for your own response set. The audit does
not establish sufficient sample size or model adequacy. Continue with fitting,
fit-object diagnostics, and uncertainty before interpreting estimates.

To run from a terminal, edit `settings` near the top of the R script and use:

```sh
Rscript own_data_starter.R my_traits.csv
```

This writes `own-data-prepared/` in your current directory, including a
`prepared.rds` file that preserves factor levels. It also writes the prepared
data, row summary, trait counts, repeat counts, scaling, overall pair audit
and design-group pair audit as CSV files. It refuses to overwrite an existing output folder. Keep these local outputs
under your own data-sharing permissions; the script does not upload anything.

If your data have one row per visit and a column per trait, the tutorial's
[wide-to-long example](../use-your-data.html#convert-one-row-per-visit-to-long-format)
shows how to retain IDs, year and missing values before the audit.
