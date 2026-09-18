#!/usr/bin/env Rscript

root <- normalizePath(getwd(), mustWork = TRUE)
path <- file.path(root, "analysis", "results", "dogs_fixed_effects.csv")
stopifnot(file.exists(path))
x <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
stopifnot(
  nrow(x) == 8L,
  identical(sort(unique(x$trait)), sort(traits)),
  identical(sort(unique(x$effect)), sort(c("expected_score_at_study_year_0", "linear_change_per_study_year"))),
  all(table(x$trait) == 2L),
  all(is.finite(x$estimate)),
  all(is.finite(x$standard_error) & x$standard_error > 0),
  all(is.finite(x$lower_95_wald) & is.finite(x$upper_95_wald)),
  all(x$lower_95_wald < x$estimate & x$estimate < x$upper_95_wald),
  all(x$engine == "glmmTMB"),
  all(x$selected_attempt == "glmmTMB_W_dispersion_BFGS")
)
cat("DOG_FIXED_EFFECTS_PASS: eight retained intercept and study-year coefficients have valid Wald intervals.\n")
