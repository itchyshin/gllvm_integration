#!/usr/bin/env Rscript
# Simulated reaction norms for tutorial/random-slopes.qmd.  Run this script;
# website rendering only reads the files it writes.

args <- commandArgs(trailingOnly = TRUE)
mode <- sub("^--mode=", "", args[grepl("^--mode=", args)])
mode <- if (length(mode)) mode[[1]] else "all"
if (!mode %in% c("baseline", "all")) stop("--mode must be baseline or all")

root <- getwd()
if (!dir.exists(file.path(root, "tutorial"))) stop("Run from the repository root.")
out_analysis <- file.path(root, "analysis", "extensions", "outputs")
out_fig <- file.path(root, "tutorial", "figures", "extensions")
out_download <- file.path(root, "tutorial", "downloads", "extensions")
for (d in c(out_analysis, out_fig, out_download)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

`%||%` <- function(x, y) if (is.null(x)) y else x
require_namespace <- function(x) if (!requireNamespace(x, quietly = TRUE)) stop("Need package: ", x)
require_namespace("glmmTMB"); require_namespace("gllvmTMB"); require_namespace("MASS"); require_namespace("ggplot2")
suppressPackageStartupMessages(library(ggplot2))

Sigma_uni <- matrix(c(0.70^2, -0.45 * 0.70 * 0.30,
                      -0.45 * 0.70 * 0.30, 0.30^2), 2, 2,
                    dimnames = list(c("intercept", "slope"), c("intercept", "slope")))

make_univariate <- function(n_ind = 36L, n_rep = 7L, seed = 20260906L) {
  set.seed(seed)
  x <- seq(-1.5, 1.5, length.out = n_rep)
  b <- MASS::mvrnorm(n_ind, mu = c(0, 0), Sigma = Sigma_uni)
  d <- expand.grid(individual = factor(seq_len(n_ind)), replicate = seq_len(n_rep), KEEP.OUT.ATTRS = FALSE)
  d$temp_c <- rep(x, each = n_ind)
  d$value <- 3 + 0.40 * d$temp_c + b[as.integer(d$individual), 1] +
    b[as.integer(d$individual), 2] * d$temp_c + rnorm(nrow(d), 0, 0.55)
  d
}

fit_univariate <- function(d) {
  glmmTMB::glmmTMB(value ~ temp_c + (1 + temp_c | individual), data = d, family = gaussian())
}

extract_univariate <- function(fit, x = seq(-1.5, 1.5, length.out = 100L)) {
  S <- as.matrix(glmmTMB::VarCorr(fit)$cond$individual)
  resid <- sigma(fit)^2
  cov01 <- S["(Intercept)", "temp_c"]
  vb <- S["(Intercept)", "(Intercept)"] + 2 * x * cov01 + x^2 * S["temp_c", "temp_c"]
  data.frame(temp_c = x, between_variance = vb, residual_variance = resid,
             repeatability = vb / (vb + resid))
}

reaction_norm_rows <- function(fit, d) {
  re <- glmmTMB::ranef(fit)$cond$individual
  fe <- glmmTMB::fixef(fit)$cond
  g <- expand.grid(individual = rownames(re), temp_c = seq(min(d$temp_c), max(d$temp_c), length.out = 80L), KEEP.OUT.ATTRS = FALSE)
  g$prediction <- fe["(Intercept)"] + fe["temp_c"] * g$temp_c +
    re[g$individual, "(Intercept)"] + re[g$individual, "temp_c"] * g$temp_c
  g
}

# The same ggplot2 objects can be restyled and saved at publication resolution.
save_teaching_plot <- function(p, path, width = 8, height = 5.5) {
  p <- p + theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(), legend.position = "bottom",
          plot.title = element_text(face = "bold"))
  ggsave(path, p, width = width, height = height, dpi = 180)
  ggsave(sub("\\.png$", ".pdf", path), p, width = width, height = height)
}

plot_univariate <- function(d, lines, path) {
  ids <- levels(d$individual); keep <- ids[seq_len(min(12L, length(ids)))]
  # Small multiples let readers follow one animal without relying on 12 colours.
  p <- ggplot(d[d$individual %in% keep, ], aes(temp_c, value)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
    geom_point(colour = "#0072B2", alpha = .7, size = 1.5) +
    geom_line(data = lines[lines$individual %in% keep, ],
              aes(y = prediction, group = individual), colour = "#D55E00", linewidth = .8) +
    facet_wrap(~individual, ncol = 4, labeller = label_both) +
    labs(x = "Temperature relative to reference", y = "Behaviour",
         title = "Each animal has its own reaction norm",
         subtitle = "Points: simulated observations; lines: fitted individual responses")
  save_teaching_plot(p, path, width = 9, height = 6.5)
}

plot_repeatability <- function(tab, path) {
  p <- ggplot(tab, aes(temp_c, repeatability)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
    geom_line(colour = "#0072B2", linewidth = 1.2) +
    scale_y_continuous(limits = c(0, 1)) +
    labs(x = "Temperature relative to reference", y = "Pointwise repeatability",
         title = "Repeatability changes with temperature")
  save_teaching_plot(p, path)
}

run_univariate <- function() {
  d <- make_univariate(); started <- proc.time()[["elapsed"]]; fit <- fit_univariate(d)
  elapsed <- proc.time()[["elapsed"]] - started
  if (elapsed > 120) stop("First glmmTMB fit exceeded the 2-minute tutorial budget.")
  tab <- extract_univariate(fit); lines <- reaction_norm_rows(fit, d)
  S <- as.matrix(glmmTMB::VarCorr(fit)$cond$individual)
  result <- data.frame(term = c("intercept_variance", "slope_variance", "intercept_slope_covariance", "intercept_slope_correlation", "residual_variance", "fit_seconds"),
                       estimate = c(S[1,1], S[2,2], S[1,2], attr(S, "correlation")[1,2], sigma(fit)^2, elapsed))
  utils::write.csv(d, file.path(out_analysis, "univariate-input.csv"), row.names = FALSE)
  utils::write.csv(tab, file.path(out_analysis, "univariate-repeatability.csv"), row.names = FALSE)
  utils::write.csv(result, file.path(out_analysis, "univariate-results.csv"), row.names = FALSE)
  health <- data.frame(convergence = fit$fit$convergence,
    pd_hessian = isTRUE(fit$sdr$pdHess),
    max_gradient = max(abs(fit$obj$gr(fit$fit$par))))
  utils::write.csv(health, file.path(out_analysis, "univariate-fit-health.csv"), row.names = FALSE)
  plot_univariate(d, lines, file.path(out_fig, "univariate-reaction-norms.png"))
  plot_repeatability(tab, file.path(out_fig, "univariate-repeatability.png"))
  list(data = d, fit = fit, table = tab, elapsed = elapsed)
}

make_multivariate <- function(n_ind = 30L, n_rep = 6L, seed = 20260907L) {
  set.seed(seed); traits <- c("boldness", "exploration", "activity")
  # Rank-one-plus-diagonal truth, ordered intercept.trait then slope.temperature.trait.
  Lb <- c(0.65, 0.48, 0.36, 0.24, -0.18, 0.15); Sb <- tcrossprod(Lb) + diag(c(.14, .12, .11, .08, .08, .08)^2)
  Lw <- c(0.30, 0.20, 0.15); Sw <- tcrossprod(Lw) + diag(c(.24, .22, .20)^2)
  u <- MASS::mvrnorm(n_ind, rep(0, 6), Sb); w <- MASS::mvrnorm(n_ind * n_rep, rep(0, 3), Sw)
  z <- expand.grid(individual = factor(seq_len(n_ind)), session = seq_len(n_rep), trait = traits, KEEP.OUT.ATTRS = FALSE)
  z$trait <- factor(z$trait, levels = traits); z$session_id <- interaction(z$individual, z$session, drop = TRUE)
  z$temp_c <- rep(rep(seq(-1.25, 1.25, length.out = n_rep), each = n_ind), times = length(traits))
  ti <- as.integer(z$trait); ii <- as.integer(z$individual); si <- as.integer(z$session_id)
  beta0 <- c(3.2, 2.8, 3.5); beta1 <- c(.35, .20, -.15)
  z$value <- beta0[ti] + beta1[ti] * z$temp_c + u[cbind(ii, ti)] +
    u[cbind(ii, ti + 3L)] * z$temp_c + w[cbind(si, ti)]
  list(data = z, Sigma_B = Sb, Sigma_W = Sw, traits = traits)
}

fit_multivariate <- function(d) {
  # `latent()` is parsed from the formula; package qualification belongs on the fitter.
  latent <- gllvmTMB::latent
  gllvmTMB::gllvmTMB(
  value ~ 0 + trait + (0 + trait):temp_c +
    latent(0 + trait + (0 + trait):temp_c | individual, d = 1, unique = TRUE) +
    latent(0 + trait | session_id, d = 1, unique = TRUE),
  data = d, trait = "trait", unit = "individual", unit_obs = "session_id", family = gaussian(),
  control = gllvmTMB::gllvmTMBcontrol(se = TRUE), silent = TRUE)
}

multivariate_curves <- function(Sb, Sw, traits, x = seq(-1.25, 1.25, length.out = 100L)) {
  intercept <- paste0("intercept.", traits); slope <- paste0("slope.temp_c.", traits)
  # Current public extractor labels the predictor with its formula name; fail loudly if that changes.
  if (!all(intercept %in% rownames(Sb)) || !all(slope %in% rownames(Sb))) stop("Unexpected public gllvmTMB covariance labels.")
  out <- lapply(x, function(xx) {
    A <- cbind(diag(length(traits)), xx * diag(length(traits)))
    B <- Sb[c(intercept, slope), c(intercept, slope), drop = FALSE]
    V <- A %*% B %*% t(A)
    data.frame(temp_c = xx, trait = traits, between_variance = diag(V),
      repeatability = diag(V) / (diag(V) + diag(Sw[traits, traits, drop = FALSE])),
      cov_boldness_exploration = V[1, 2])
  })
  do.call(rbind, out)
}

plot_multivariate <- function(tab, path) {
  p <- ggplot(tab, aes(temp_c, repeatability, colour = trait, linetype = trait)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey70") +
    geom_line(linewidth = 1.2) + scale_y_continuous(limits = c(0, 1)) +
    scale_colour_manual(values = c(activity = "#009E73", boldness = "#0072B2", exploration = "#D55E00")) +
    labs(x = "Temperature relative to reference", y = "Pointwise repeatability",
         colour = "Trait", linetype = "Trait",
         title = "Three traits, three temperature-dependent patterns")
  save_teaching_plot(p, path)
}

plot_covariance <- function(tab, path) {
  p <- ggplot(tab[tab$trait == "boldness", ], aes(temp_c, cov_boldness_exploration)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
    geom_line(colour = "#009E73", linewidth = 1.2) +
    labs(x = "Temperature relative to reference", y = "Among-individual covariance",
         title = "Boldness and exploration can covary differently",
         subtitle = "The fitted association depends on the temperature at which it is evaluated")
  save_teaching_plot(p, path)
}

plot_recovery <- function(ans, path) {
  ans$design <- interaction(ans$n_ind, ans$n_rep, sep = " / ")
  shown <- ans[is.finite(ans$correlation), ]
  shown$fit_status <- ifelse(shown$status == "ok", "Converged", "Numerical warning")
  p <- ggplot(shown, aes(design, correlation)) +
    geom_hline(yintercept = -.45, linetype = "dashed", colour = "#D55E00", linewidth = .8) +
    geom_boxplot(outlier.shape = NA, fill = "#e2eef4", width = .55) +
    geom_point(aes(colour = fit_status, shape = fit_status), size = 2.2,
               position = position_jitter(width = .1, height = 0, seed = 27)) +
    scale_colour_manual(values = c(Converged = "#0072B2", `Numerical warning` = "#CC3311")) +
    scale_shape_manual(values = c(Converged = 16, `Numerical warning` = 4)) +
    scale_y_continuous(limits = c(-1, 1)) +
    labs(x = "Individuals / repeats", y = "Estimated intercept-slope correlation",
         colour = "Fit status", shape = "Fit status",
         title = "Small samples can give very different correlations",
         subtitle = "Twelve seeds per design; dashed line: generating correlation (-0.45)")
  save_teaching_plot(p, path, width = 8.5)
}

run_multivariate <- function() {
  x <- make_multivariate(); started <- proc.time()[["elapsed"]]; fit <- fit_multivariate(x$data); elapsed <- proc.time()[["elapsed"]] - started
  health <- gllvmTMB::check_gllvmTMB(fit)
  Sb <- gllvmTMB::extract_Sigma(fit, level = "unit_slope", part = "total")$Sigma
  Sw <- gllvmTMB::extract_Sigma(fit, level = "unit_obs", part = "total")$Sigma
  tab <- multivariate_curves(Sb, Sw, x$traits)
  utils::write.csv(x$data, file.path(out_analysis, "multivariate-input.csv"), row.names = FALSE)
  utils::write.csv(tab, file.path(out_analysis, "multivariate-curves.csv"), row.names = FALSE)
  utils::write.csv(health, file.path(out_analysis, "multivariate-fit-health.csv"), row.names = FALSE)
  utils::write.csv(Sb, file.path(out_analysis, "multivariate-unit-slope-covariance.csv"))
  utils::write.csv(Sw, file.path(out_analysis, "multivariate-session-covariance.csv"))
  plot_multivariate(tab, file.path(out_fig, "multivariate-repeatability.png"))
  plot_covariance(tab, file.path(out_fig, "multivariate-covariance.png"))
  elapsed
}

recovery_one <- function(n_ind, n_rep, seed) {
  d <- make_univariate(n_ind, n_rep, seed); ans <- tryCatch(fit_univariate(d), error = identity)
  if (inherits(ans, "error")) return(data.frame(n_ind, n_rep, seed, status = "error", convergence = NA_integer_, pd_hessian = NA, correlation = NA_real_))
  S <- as.matrix(glmmTMB::VarCorr(ans)$cond$individual)
  conv <- ans$fit$convergence
  pd <- isTRUE(ans$sdr$pdHess)
  data.frame(n_ind, n_rep, seed,
    status = if (identical(conv, 0L) && pd) "ok" else "warning",
    convergence = conv, pd_hessian = pd,
    correlation = attr(S, "correlation")[1, 2])
}

run_recovery <- function() {
  grid <- expand.grid(n_ind = c(18L, 54L), n_rep = c(3L, 9L), seed = 1:12, KEEP.OUT.ATTRS = FALSE)
  ans <- do.call(rbind, Map(recovery_one, grid$n_ind, grid$n_rep, 10100L + grid$seed + 100L * grid$n_ind + 10L * grid$n_rep))
  utils::write.csv(ans, file.path(out_analysis, "recovery-grid.csv"), row.names = FALSE)
  plot_recovery(ans, file.path(out_fig, "recovery-grid.png"))
}

u <- run_univariate()
if (mode == "all") { mv_seconds <- run_multivariate(); run_recovery() } else mv_seconds <- NA_real_
meta <- data.frame(component = c("univariate_first_fit", "multivariate_fit"), seconds = c(u$elapsed, mv_seconds), mode = mode)
utils::write.csv(meta, file.path(out_analysis, "runtime.csv"), row.names = FALSE)
file.copy(list.files(out_analysis, full.names = TRUE), out_download, overwrite = TRUE)
file.copy(list.files(out_fig, full.names = TRUE), out_download, overwrite = TRUE)
file.copy(file.path(root, "analysis", "extensions", "random-slopes.R"), out_download, overwrite = TRUE)
