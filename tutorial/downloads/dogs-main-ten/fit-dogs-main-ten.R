#!/usr/bin/env Rscript
# Fit the main ten-score, year-adjusted dog model in both R packages.
# Run from the repository root after tutorial/data/prepare-dogs.R.
# This refits point estimates only. It does not regenerate bootstrap intervals.

source("tutorial/downloads/charr/read-fresh-fit.R")
engines <- c("glmmTMB", "gllvmTMB")
specs <- stats::setNames(lapply(engines, function(engine) {
  teaching_fit_spec("dogs", engine)
}), engines)
run_ids <- vapply(specs, begin_teaching_fit, character(1))
prepared_path <- specs$glmmTMB$prepared_path
dir.create(dirname(prepared_path), recursive = TRUE, showWarnings = FALSE)
pair_path <- file.path(dirname(prepared_path), "dogs-main-ten-fresh-pairs.csv")
run_id <- basename(tempfile("dogs-fit-"))
# Invalidate the previous fresh-pair output before this run can fail.
utils::write.csv(data.frame(status = "pending"), pair_path, row.names = FALSE)
if (!file.exists(prepared_path)) {
  stop("Run Rscript --vanilla tutorial/data/prepare-dogs.R first.",
       call. = FALSE)
}
fit_inputs <- lapply(specs, teaching_fit_inputs)
prepared <- read_teaching_preparation(specs$glmmTMB, fit_inputs$glmmTMB)
d <- prepared$long
traits <- prepared$traits
suppressPackageStartupMessages({
  library(glmmTMB)
  library(gllvmTMB)
})
stopifnot(nrow(d) == 9000L, length(traits) == 10L,
          nlevels(d$individual) == 100L, nlevels(d$occasion) == 900L)

set.seed(20261130)

fit_gllvm <- gllvmTMB::gllvmTMB(
  value ~ 0 + trait + trait:year_c +
    latent(0 + trait | individual, d = 3, unique = TRUE) +
    latent(0 + trait | occasion, d = 3, unique = TRUE),
  data = d, trait = "trait", unit = "individual", unit_obs = "occasion",
  family = stats::gaussian(), REML = FALSE,
  control = gllvmTMB::gllvmTMBcontrol(
    optimizer = "nlminb", n_init = 1L, init_jitter = 0,
    start_method = list(method = "indep"),
    optArgs = list(control = list(iter.max = 1500L, eval.max = 2000L))
  )
)

dog_formula <- value ~ 0 + trait + trait:year_c +
  rr(0 + trait | individual, d = 3) +
  diag(0 + trait | individual) +
  rr(0 + trait | occasion, d = 3)
fit_glmm_initial <- glmmTMB::glmmTMB(
  dog_formula, data = d, family = stats::gaussian(),
  dispformula = ~ 0 + trait, REML = FALSE,
  control = glmmTMB::glmmTMBControl(
    optCtrl = list(iter.max = 1500L, eval.max = 2000L)
  )
)

# Map the gllvmTMB estimates to glmmTMB's parameterisation, then refine with
# BFGS. This is the paired-start comparison described in the lesson.
p <- fit_gllvm$opt$par
epsilon <- as.numeric(fit_gllvm$report$sigma_eps)
start_from_gllvm <- list(
  beta = unname(p[names(p) == "b_fix"]),
  theta = unname(c(p[names(p) == "theta_rr_B"],
                   p[names(p) == "theta_diag_B"],
                   p[names(p) == "theta_rr_W"])),
  betadisp = unname(log(sqrt(exp(2 * p[names(p) == "theta_diag_W"]) +
                                  epsilon^2)))
)
fit_glmm <- glmmTMB::glmmTMB(
  dog_formula, data = d, family = stats::gaussian(),
  dispformula = ~ 0 + trait, REML = FALSE, start = start_from_gllvm,
  control = glmmTMB::glmmTMBControl(
    optimizer = stats::optim, optArgs = list(method = "BFGS"),
    optCtrl = list(maxit = 3000L, reltol = 1e-12)
  )
)

source("tutorial/downloads/dogs-main-ten/fit-helpers.R")

matrices <- list(glmmTMB = extract_glmm(fit_glmm, traits),
                 gllvmTMB = extract_gllvm(fit_gllvm, traits))
matrices_glmm_initial <- extract_glmm(fit_glmm_initial, traits)
fit_checks <- rbind(
  screen_fit(fit_glmm_initial, "glmmTMB", "independent start",
             matrices_glmm_initial),
  screen_fit(fit_glmm, "glmmTMB", "gllvmTMB-mapped start", matrices$glmmTMB),
  screen_fit(fit_gllvm, "gllvmTMB", "independent start", matrices$gllvmTMB)
)
energy <- match("score_energy", traits)
fear <- match("score_dog_directed_fear", traits)
touch <- match("score_touch_sensitivity", traits)
if (anyNA(c(energy, fear, touch))) stop("Named teaching traits not found.")

summary_rows <- lapply(names(matrices), function(engine) {
  m <- matrices[[engine]]
  do.call(rbind, lapply(c("B", "W"), function(tier) {
    total <- m[[paste0(tier, "_total")]]
    shared <- m[[paste0(tier, "_shared")]]
    cor <- stats::cov2cor(total)
    data.frame(
      engine = engine,
      level = if (tier == "B") "Between dogs" else "Within dogs",
      fear_touch_correlation = cor[fear, touch],
      energy_communality = diag(shared)[energy] / diag(total)[energy],
      energy_variance = diag(total)[energy]
    )
  }))
})
point_results <- do.call(rbind, summary_rows)
main_fit_passes <- c(
  glmmTMB = fit_checks$passes_teaching_screen[
    fit_checks$fit == "gllvmTMB-mapped start"],
  gllvmTMB = fit_checks$passes_teaching_screen[
    fit_checks$engine == "gllvmTMB"]
)
point_results$fit_passes_teaching_screen <-
  unname(main_fit_passes[point_results$engine])
point_results$energy_repeatability <- NA_real_
for (engine in names(matrices)) {
  row <- point_results$engine == engine & point_results$level == "Between dogs"
  B <- matrices[[engine]]$B_total
  W <- matrices[[engine]]$W_total
  point_results$energy_repeatability[row] <- diag(B)[energy] /
    (diag(B)[energy] + diag(W)[energy])
}

fit_checks$fresh_pair_run <- run_id
utils::write.csv(fit_checks,
  file.path(dirname(prepared_path), "dogs-main-ten-fit-checks.csv"),
  row.names = FALSE)
utils::write.csv(point_results,
  file.path(dirname(prepared_path), "dogs-main-ten-point-results.csv"),
  row.names = FALSE)
qualified <- names(main_fit_passes)[!is.na(main_fit_passes) & main_fit_passes]
if (length(qualified)) {
  key <- utils::read.csv("tutorial/downloads/figure-gallery/data/dogs-figure4-trait-key.csv")
  pairs <- lapply(qualified, function(engine) {
    dog_fresh_pair_rows(matrices[[engine]], engine, traits, key, run_id)
  })
  utils::write.csv(do.call(rbind, pairs), pair_path, row.names = FALSE)
}
print(fit_checks, row.names = FALSE)
print(point_results, row.names = FALSE)
if (!all(main_fit_passes)) {
  cat("WARNING: at least one main fit failed the teaching screen; treat its",
      "derived point results as diagnostic only.\n")
}
fits <- list(glmmTMB = fit_glmm, gllvmTMB = fit_gllvm)
for (engine in engines) {
  payload <- list(
    fit = fits[[engine]], traits = traits, matrices = matrices[[engine]],
    diagnostics = fit_checks[fit_checks$engine == engine, , drop = FALSE],
    point_results = point_results[point_results$engine == engine, , drop = FALSE]
  )
  finish_teaching_fit(specs[[engine]], run_ids[[engine]], fit_inputs[[engine]],
                      payload, main_fit_passes[[engine]])
}
cat("Saved fresh fits and result tables under analysis/cache/tutorial-data/.\n")
cat("Fresh point estimates do not carry the archived bootstrap intervals.\n")
