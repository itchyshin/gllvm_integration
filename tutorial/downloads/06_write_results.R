#!/usr/bin/env Rscript

# Render a human-readable account from the finalized machine-readable results.
root <- normalizePath(getwd(), mustWork = TRUE)
read_csv <- function(name) utils::read.csv(file.path(root, "analysis", "results", name), check.names = FALSE)
acc <- read_csv("acceptance.csv")
comparison <- read_csv("engine_comparison.csv")
audit <- read_csv("data_audit.csv")
dogs_audit <- read_csv("dogs_data_audit.csv")
sparrow <- read_csv("house_sparrow_descriptive_audit.csv")

format_table <- function(x) paste(capture.output(print(x, row.names = FALSE)), collapse = "\n")
pair_text <- function(dataset) {
  z <- comparison[comparison$dataset == dataset, , drop = FALSE]
  sprintf("%s: objective difference %.3g; maximum total-covariance differences B %.3g and W %.3g.",
          dataset, abs(z$glmmTMB_objective - z$gllvmTMB_objective),
          z$max_abs_covariance_difference_B, z$max_abs_covariance_difference_W)
}
charr_comparison <- comparison[comparison$dataset == "charr", , drop = FALSE]
charr_statement <- if (nrow(charr_comparison) == 1L &&
  max(charr_comparison$max_abs_covariance_difference_B, charr_comparison$max_abs_covariance_difference_W) < 1e-4) {
  "Charr is an additional accepted, matched tutorial example under the equivalent trait-specific W-dispersion parameterization. Its local composite identity is still pending source-owner confirmation before publication; the earlier failed, non-positive-Hessian, and bad-local-optimum candidates remain in the retained attempt files."
} else {
  "Charr remains a companion, locally composite-identity example. Its selected fits clear the per-engine numerical gate, but the objective or covariance comparison is not close enough to describe it as cross-engine agreement. Earlier failed and non-positive-Hessian candidates remain in the retained attempt files."
}
lines <- c(
  "# Empirical example results", "",
  "These are reproducible ML Gaussian point fits from `analysis/SPEC.md`. They report adjusted between-individual (B) and within-period/occasion (W) covariance; they do not estimate random slopes, establish calibrated uncertainty, or support causal interpretation.", "",
  "## Numerical acceptance and paired agreement", "",
  "A fit is accepted only when its optimizer reports convergence, its Hessian is positive definite, and its raw maximum gradient is at most 0.01. `accepted = FALSE` retains a useful failed attempt, not a result for substantive comparison.", "",
  "```text", format_table(acc), "```", "", "```text", format_table(comparison), "```", "",
  "The main matched teaching examples are red knots and dogs. ", pair_text("red_knots"), " ", pair_text("dogs"),
  " The dogs glmmTMB fit uses trait-specific Gaussian dispersion as the W diagonal and an `rr()` W component; this is the same marginal rank-one-plus-diagonal W covariance target as `unique = TRUE` in gllvmTMB, adopted after the observation-level diagonal representation produced a near-zero-noise numerical problem. Comparisons use B/W latent-plus-unique components and exclude gllvmTMB's separate tiny Gaussian epsilon residual; a maximum covariance difference below `1e-4` is the declared numerical agreement tolerance.", "",
  charr_statement, " ", pair_text("charr"), "",
  "## Frozen data decisions", "", "```text", format_table(audit), "```", "", "```text", format_table(dogs_audit), "```", "",
  "Red knots use mass, gizzard mass, BMR, and exploration. The period key is `RNR:year:replicate`; BMR is measured separately from the exploration observation, so W is within-period covariance, not an assertion that all traits are simultaneous. Dogs use four supplied C-BARQ scores on all 900 repeated records (100 dogs by nine annual observations), with score-specific linear year trends. Charr uses the verified local composite `Indiv:Treatment:Morph:Tank` as the analysis identity because raw `Indiv` labels recur across composites. Its three responses are log1p velocity, raw exit time, and log angular velocity, with standardized temperature in the fixed design. The composite identity needs source-owner confirmation before publication.", "",
  "## Outputs for the manuscript and tutorial", "",
  "- covariance.csv: B/W total, shared, and unique covariance matrices.",
  "- repeatability.csv: trait-level point repeatability.",
  "- communalities.csv: shared variance divided by total variance at each tier.",
  "- acceptance.csv: the numerical gate and selected-attempt provenance.",
  "- engine_comparison.csv: likelihood/objective and B/W covariance agreement checks.",
  "- *_correlation_matrix_B_upper_W_lower.png and *_repeatability.png: point-summary figures.",
  "- fit_attempts.csv, charr_repair_attempts.csv, and dogs_*attempt*.csv: retained optimizer and warning history.", "",
  "## House sparrow descriptive caution", "",
  "No model was fitted to the house-sparrow workbook. The source is Kimball and Lattin (2023), *Behavioural Processes* 210:104913, DOI 10.1016/j.beproc.2023.104913. The audit makes the censoring/nonresponse issue concrete:", "",
  "```text", format_table(sparrow), "```", "",
  "Approach and feeding times recorded at 3,600 seconds, and `Status = 0`, should not be silently treated as ordinary uncensored continuous response values."
)
writeLines(lines, file.path(root, "analysis", "results", "RESULTS.md"))
