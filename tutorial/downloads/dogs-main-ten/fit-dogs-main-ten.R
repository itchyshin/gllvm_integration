#!/usr/bin/env Rscript
# Fit the main ten-score, year-adjusted dog model in both R packages.
# Run from the repository root after tutorial/data/prepare-dogs.R.
# This refits point estimates only. It does not regenerate bootstrap intervals.

prepared_path <- file.path("analysis", "cache", "tutorial-data",
                           "dogs-ten-year-adjusted.rds")
if (!file.exists(prepared_path)) {
  stop("Run Rscript --vanilla tutorial/data/prepare-dogs.R first.",
       call. = FALSE)
}
prepared <- readRDS(prepared_path)
d <- prepared$long
traits <- prepared$traits
 suppressPackageStartupMessages({
  library(glmmTMB)
  library(gllvmTMB)
})
stopifnot(nrow(d) == 9000L, length(traits) == 10L,
          nlevels(d$individual) == 100L, nlevels(d$occasion) == 900L)

dir.create(dirname(prepared_path), recursive = TRUE, showWarnings = FALSE)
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
saveRDS(fit_gllvm, file.path(dirname(prepared_path),
                             "dogs-main-ten-gllvmTMB-fit.rds"), version = 3)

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
saveRDS(list(independent = fit_glmm_initial, mapped = fit_glmm),
        file.path(dirname(prepared_path), "dogs-main-ten-glmmTMB-fits.rds"),
        version = 3)

normal_matrix <- function(x, traits) {
  x <- as.matrix(x)
  if (!identical(dim(x), c(length(traits), length(traits)))) {
    stop("Covariance dimension does not match the trait list.")
  }
  rn <- rownames(x)
  cn <- colnames(x)
  strip <- function(z) sub("^trait", "", z)
  if (!is.null(rn) && !is.null(cn)) {
    if (!setequal(strip(rn), traits) || !setequal(strip(cn), traits)) {
      stop("Covariance labels do not match the prepared trait order.")
    }
    x <- x[match(traits, strip(rn)), match(traits, strip(cn)), drop = FALSE]
  }
  dimnames(x) <- list(traits, traits)
  x
}

extract_glmm <- function(fit, traits) {
  vc <- glmmTMB::VarCorr(fit)$cond
  out <- list()
  for (tier in c("B", "W")) {
    group <- if (tier == "B") "individual" else "occasion"
    keys <- names(vc)[sub("\\.[0-9]+$", "", names(vc)) == group]
    codes <- vapply(vc[keys], function(x) {
      names(attr(x, "blockCode"))[1L]
    }, character(1))
    rr <- keys[codes == "rr"]
    diagkeys <- keys[codes == "diag"]
    if (length(rr) != 1L) stop("Expected one shared covariance block at ", tier)
    shared <- normal_matrix(vc[[rr]], traits)
    if (tier == "B") {
      if (length(diagkeys) != 1L) stop("Expected one between-dog unique block.")
      unique <- normal_matrix(vc[[diagkeys]], traits)
    } else {
      if (length(diagkeys) != 0L) stop("Unexpected within-dog diagonal block.")
      beta <- glmmTMB::fixef(fit)$disp
      wanted <- paste0("trait", traits)
      if (length(beta) != length(traits) || !setequal(names(beta), wanted)) {
        stop("Expected one Gaussian dispersion parameter per trait.")
      }
      unique <- diag(exp(2 * beta[match(wanted, names(beta))]),
                     nrow = length(traits))
      dimnames(unique) <- list(traits, traits)
    }
    out[[paste0(tier, "_shared")]] <- shared
    out[[paste0(tier, "_unique")]] <- unique
    out[[paste0(tier, "_total")]] <- shared + unique
  }
  out
}

extract_gllvm <- function(fit, traits) {
  out <- list()
  for (tier in c("B", "W")) {
    level <- if (tier == "B") "unit" else "unit_obs"
    total <- normal_matrix(gllvmTMB::extract_Sigma(
      fit, level = level, part = "total", link_residual = "none")$Sigma,
      traits)
    shared <- normal_matrix(gllvmTMB::extract_Sigma(
      fit, level = level, part = "shared", link_residual = "none")$Sigma,
      traits)
    unique_result <- gllvmTMB::extract_Sigma(
      fit, level = level, part = "unique", link_residual = "none")
    unique <- if (is.null(unique_result$Sigma)) {
      diag(as.numeric(unique_result$s), nrow = length(traits))
    } else {
      normal_matrix(unique_result$Sigma, traits)
    }
    if (is.null(dimnames(unique))) dimnames(unique) <- list(traits, traits)
    if (tier == "W") {
      # gllvmTMB includes this small fixed Gaussian observation variance in
      # marginal within-dog variance. Add it once to the extracted components.
      observation_variance <- as.numeric(fit$report$sigma_eps)^2
      unique <- unique + diag(observation_variance, length(traits))
      total <- total + diag(observation_variance, length(traits))
    }
    out[[paste0(tier, "_shared")]] <- shared
    out[[paste0(tier, "_unique")]] <- unique
    out[[paste0(tier, "_total")]] <- total
  }
  out
}

validate_matrices <- function(matrices, rank = 3L, tolerance = 1e-8) {
  expected <- c("B_shared", "B_unique", "B_total",
                "W_shared", "W_unique", "W_total")
  if (!setequal(names(matrices), expected)) return(FALSE)
  for (tier in c("B", "W")) {
    shared <- matrices[[paste0(tier, "_shared")]]
    unique <- matrices[[paste0(tier, "_unique")]]
    total <- matrices[[paste0(tier, "_total")]]
    if (any(!is.finite(c(shared, unique, total))) ||
        max(abs(total - shared - unique)) > tolerance ||
        max(abs(unique - diag(diag(unique)))) > tolerance) return(FALSE)
    for (matrix in list(shared, unique, total)) {
      symmetric <- (matrix + t(matrix)) / 2
      if (max(abs(matrix - t(matrix))) > tolerance ||
          min(eigen(symmetric, symmetric = TRUE,
                    only.values = TRUE)$values) < -tolerance) return(FALSE)
    }
    shared_eigenvalues <- eigen((shared + t(shared)) / 2, symmetric = TRUE,
                                only.values = TRUE)$values
    if (sum(shared_eigenvalues > tolerance) > rank) return(FALSE)
  }
  TRUE
}

screen_fit <- function(fit, engine, label, matrices) {
  if (engine == "glmmTMB") {
    convergence <- fit$fit$convergence
    pd_hessian <- isTRUE(fit$sdr$pdHess)
    max_gradient <- max(abs(fit$obj$gr(fit$fit$par)))
    parameters <- fit$fit$par
  } else {
    convergence <- fit$fit_health$convergence
    pd_hessian <- isTRUE(fit$fit_health$pd_hessian)
    max_gradient <- fit$fit_health$max_gradient
    parameters <- fit$opt$par
  }
  ll <- as.numeric(stats::logLik(fit))
  finite_parameters <- all(is.finite(parameters))
  finite_log_likelihood <- is.finite(ll)
  covariance_valid <- validate_matrices(matrices)
  data.frame(
    fit = label, engine = engine, AIC = stats::AIC(fit),
    convergence = convergence, positive_hessian = pd_hessian,
    max_abs_gradient = max_gradient,
    finite_parameters = finite_parameters,
    finite_log_likelihood = finite_log_likelihood,
    covariance_valid = covariance_valid,
    passes_teaching_screen = identical(as.integer(convergence), 0L) &&
      pd_hessian && is.finite(max_gradient) && max_gradient <= 0.01 &&
      finite_parameters && finite_log_likelihood && covariance_valid,
    row.names = NULL
  )
}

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

utils::write.csv(fit_checks,
  file.path(dirname(prepared_path), "dogs-main-ten-fit-checks.csv"),
  row.names = FALSE)
utils::write.csv(point_results,
  file.path(dirname(prepared_path), "dogs-main-ten-point-results.csv"),
  row.names = FALSE)
print(fit_checks, row.names = FALSE)
print(point_results, row.names = FALSE)
if (!all(main_fit_passes)) {
  cat("WARNING: at least one main fit failed the teaching screen; treat its",
      "derived point results as diagnostic only.\n")
}
cat("Saved fresh fits and result tables under analysis/cache/tutorial-data/.\n")
cat("Fresh point estimates do not carry the archived bootstrap intervals.\n")
