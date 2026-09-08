#!/usr/bin/env Rscript

# Structural regression for the bootstrap/point-estimate covariance extractor.
# It deliberately checks the declared rr()/diag() term metadata rather than
# numerical off-diagonal size, which is not a model-structure identifier.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
suppressPackageStartupMessages(library(glmmTMB))

unwrap_fit <- function(x) if (is.list(x) && !inherits(x, "glmmTMB") && "fit" %in% names(x)) x$fit else x

red <- unwrap_fit(readRDS(file.path(root, "analysis", "cache", "red_knots_glmmTMB_ml.rds")))
dogs <- unwrap_fit(readRDS(file.path(root, "analysis", "cache", "dogs_glmmTMB_W_dispersion_BFGS.rds")))

red_mats <- declared_glmm_matrices(red, "red_knots",
  c("mass", "gizzard", "BMR_W", "exploration"))
dogs_mats <- declared_glmm_matrices(dogs, "dogs",
  c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking"))

stopifnot(max(abs(red_mats$B__unique[row(red_mats$B__unique) != col(red_mats$B__unique)])) == 0)
stopifnot(max(abs(red_mats$W__unique[row(red_mats$W__unique) != col(red_mats$W__unique)])) == 0)
stopifnot(max(abs(dogs_mats$W__unique[row(dogs_mats$W__unique) != col(dogs_mats$W__unique)])) == 0)
stopifnot(all(diag(dogs_mats$W__unique) > 0))
stopifnot(identical(names(attr(VarCorr(red)$cond[["individual"]], "blockCode"))[1L], "rr"))
stopifnot(identical(names(attr(VarCorr(red)$cond[["individual.1"]], "blockCode"))[1L], "diag"))
stopifnot(isTRUE(matrix_validation(red_mats)$ok), isTRUE(matrix_validation(dogs_mats)$ok))

# The declared-term extractor must preserve the accepted point exports.
point_matrix <- function(dataset, tier, mats) {
  saved <- utils::read.csv(file.path(root, "analysis", "results", paste0(dataset, "_covariance.csv")), check.names = FALSE)
  saved <- saved[saved$engine == "glmmTMB" & saved$tier == tier & saved$part == "total", ]
  target <- mats[[paste0(tier, "__total")]]
  observed <- matrix(saved$estimate, nrow = nrow(target), dimnames = dimnames(target))
  stopifnot(max(abs(observed - target)) < 1e-10)
}
point_matrix("red_knots", "B", red_mats); point_matrix("red_knots", "W", red_mats)
point_matrix("dogs", "B", dogs_mats); point_matrix("dogs", "W", dogs_mats)

# Row-vector draws must satisfy cov(Z A) = A' A.  This fixed-seed check catches
# placing eigenvectors on the wrong side of sqrt(D), which would recover D.
RNGkind("L'Ecuyer-CMRG"); set.seed(20260908)
synthetic <- matrix(c(1.7, 0.55, 0.55, 0.8), 2L, 2L)
synthetic_draws <- draw_mvn(100000L, synthetic)
synthetic_check <- covariance_recovery_check(synthetic_draws, synthetic, multiplier = 5)
stopifnot(isTRUE(synthetic_check$match), synthetic_check$max_standardized_error <= 1)

# Recover the declared B/W shared and total targets under a deterministic large
# draw.  These are generator tests, separate from finite per-replicate checks.
for (name in c("B__shared", "W__shared", "B__total", "W__total")) {
  RNGkind("L'Ecuyer-CMRG"); set.seed(20260908 + match(name, c("B__shared", "W__shared", "B__total", "W__total")))
  for (mats in list(red_mats, dogs_mats)) {
    recovery <- covariance_recovery_check(draw_mvn(60000L, mats[[name]]), mats[[name]], multiplier = 5)
    stopifnot(isTRUE(recovery$match), recovery$max_standardized_error <= 1)
  }
}

cat("bootstrap structural extractor regression: PASS\n")
