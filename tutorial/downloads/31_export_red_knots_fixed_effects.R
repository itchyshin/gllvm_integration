#!/usr/bin/env Rscript

# Export every fitted fixed-effect coefficient from the accepted primary red-knot
# model. Responses are centred and scaled using each trait's available observed values;
# intercepts refer to year 0 and diet H, while contrasts are year 1 minus
# year 0 and diet T minus diet H on that prepared response scale.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
suppressPackageStartupMessages(library(glmmTMB))

candidate <- candidate_reference(root, "red_knots", "glmmTMB_BFGS")
receipt <- current_candidate_receipt(candidate)
record <- read_current_candidate(candidate)
fit <- if (is.list(record) && inherits(record$fit, "glmmTMB")) record$fit else NULL
if (is.null(receipt) || is.null(fit)) {
  stop("The accepted glmmTMB red-knot fit is unavailable or its provenance receipt is invalid.", call. = FALSE)
}

traits <- c(
  mass = "Body mass",
  gizzard = "Gizzard mass",
  BMR_W = "Basal metabolic rate",
  exploration = "Exploration"
)
beta <- glmmTMB::fixef(fit)$cond
V <- as.matrix(stats::vcov(fit)$cond)
if (!identical(names(beta), rownames(V)) || !identical(names(beta), colnames(V))) {
  stop("The fixed-effect covariance matrix does not align with the coefficient vector.", call. = FALSE)
}

rows <- lapply(names(traits), function(trait) {
  prefix <- paste0("trait", trait)
  terms <- c(prefix, paste0(prefix, ":year1"), paste0(prefix, ":dietT"))
  if (!all(terms %in% names(beta))) {
    stop("Missing declared fixed-effect terms for ", trait, ".", call. = FALSE)
  }
  data.frame(
    dataset = "red_knots",
    engine = "glmmTMB",
    selected_attempt = receipt$candidate,
    run_id = receipt$run_id,
    fit_md5 = receipt$fit_md5,
    trait = trait,
    trait_label = unname(traits[[trait]]),
    effect = c("expected_value_at_year_0_diet_H", "year_1_minus_year_0", "diet_T_minus_diet_H"),
    term = terms,
    estimate = unname(beta[terms]),
    standard_error = sqrt(diag(V)[terms]),
    stringsAsFactors = FALSE
  )
})
out <- do.call(rbind, rows)
z <- stats::qnorm(0.975)
out$lower_95_wald <- out$estimate - z * out$standard_error
out$upper_95_wald <- out$estimate + z * out$standard_error
out$response_scale <- "centred and scaled from each trait's observed values"
out$interval_method <- "Wald 95% interval from the accepted glmmTMB fit"

utils::write.csv(out, file.path(root, "analysis", "results", "red_knots_fixed_effects.csv"), row.names = FALSE)
cat("Exported", nrow(out), "red-knot fixed-effect coefficients.\n")
