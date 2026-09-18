#!/usr/bin/env Rscript

# Export every fitted fixed-effect coefficient from the accepted primary dog
# model.  The empirical scores are standardised, so intercepts are expected
# standardised scores at study year zero and slopes are change per study year.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
suppressPackageStartupMessages(library(glmmTMB))

candidate <- candidate_reference(root, "dogs", "glmmTMB_W_dispersion_BFGS")
receipt <- current_candidate_receipt(candidate)
fit <- read_current_candidate(candidate)
if (is.null(receipt) || is.null(fit) || !inherits(fit, "glmmTMB")) {
  stop("The accepted glmmTMB dog fit is unavailable or its provenance receipt is invalid.", call. = FALSE)
}

traits <- c(
  score_trainability = "Trainability",
  score_chasing = "Chasing",
  score_excitability = "Excitability",
  score_attachment_attention_seeking = "Attachment/attention seeking"
)
beta <- glmmTMB::fixef(fit)$cond
V <- as.matrix(stats::vcov(fit)$cond)
if (!identical(names(beta), rownames(V)) || !identical(names(beta), colnames(V))) {
  stop("The fixed-effect covariance matrix does not align with the coefficient vector.", call. = FALSE)
}

rows <- lapply(names(traits), function(trait) {
  intercept_term <- paste0("trait", trait)
  slope_term <- paste0(intercept_term, ":year_in_study")
  if (!all(c(intercept_term, slope_term) %in% names(beta))) {
    stop("Missing declared fixed-effect terms for ", trait, ".", call. = FALSE)
  }
  data.frame(
    dataset = "dogs",
    engine = "glmmTMB",
    selected_attempt = receipt$candidate,
    run_id = receipt$run_id,
    fit_md5 = receipt$fit_md5,
    trait = trait,
    trait_label = unname(traits[[trait]]),
    effect = c("expected_score_at_study_year_0", "linear_change_per_study_year"),
    term = c(intercept_term, slope_term),
    estimate = unname(beta[c(intercept_term, slope_term)]),
    standard_error = sqrt(diag(V)[c(intercept_term, slope_term)]),
    stringsAsFactors = FALSE
  )
})
out <- do.call(rbind, rows)
z <- stats::qnorm(0.975)
out$lower_95_wald <- out$estimate - z * out$standard_error
out$upper_95_wald <- out$estimate + z * out$standard_error
out$response_scale <- "standardised supplied score"
out$interval_method <- "Wald 95% interval from the accepted glmmTMB fit"

utils::write.csv(out, file.path(root, "analysis", "results", "dogs_fixed_effects.csv"), row.names = FALSE)
cat("Exported", nrow(out), "dog fixed-effect coefficients.\n")
