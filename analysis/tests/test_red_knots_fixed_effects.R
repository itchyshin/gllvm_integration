#!/usr/bin/env Rscript

root <- normalizePath(getwd(), mustWork = TRUE)
path <- file.path(root, "analysis", "results", "red_knots_fixed_effects.csv")
stopifnot(file.exists(path))
x <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
traits <- c("mass", "gizzard", "BMR_W", "exploration")
effects <- c("expected_value_at_year_0_diet_H", "year_1_minus_year_0", "diet_T_minus_diet_H")
stopifnot(
  nrow(x) == 12L,
  identical(sort(unique(x$trait)), sort(traits)),
  identical(sort(unique(x$effect)), sort(effects)),
  all(table(x$trait) == 3L),
  all(is.finite(x$estimate)),
  all(is.finite(x$standard_error) & x$standard_error > 0),
  all(is.finite(x$lower_95_wald) & is.finite(x$upper_95_wald)),
  all(x$lower_95_wald < x$estimate & x$estimate < x$upper_95_wald),
  all(x$engine == "glmmTMB"),
  all(x$selected_attempt == "glmmTMB_BFGS")
)
cat("RED_KNOT_FIXED_EFFECTS_PASS: twelve retained intercept, year, and diet coefficients have valid Wald intervals.\n")
