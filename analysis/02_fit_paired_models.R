#!/usr/bin/env Rscript

# Execute the frozen, matched two-level Gaussian covariance examples.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
source(file.path(root, "analysis", "01_freeze_data.R"))
dir.create(file.path(root, "analysis", "cache"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root, "analysis", "results"), recursive = TRUE, showWarnings = FALSE)

suppressPackageStartupMessages({
  library(glmmTMB)
  library(gllvmTMB)
  library(ggplot2)
  library(jsonlite)
})

write_csv <- function(x, name) utils::write.csv(x, file.path(root, "analysis", "results", name), row.names = FALSE)

as_long <- function(data, traits) {
  pieces <- lapply(traits, function(trait_name) {
    out <- data
    out$value <- out[[trait_name]]
    out$trait <- trait_name
    out
  })
  out <- do.call(rbind, pieces)
  out$trait <- factor(out$trait, levels = traits)
  rownames(out) <- NULL
  out
}

fit_attempts <- data.frame(
  dataset = character(), engine = character(), status = character(),
  elapsed_seconds = numeric(), warnings = character(), error = character(),
  stringsAsFactors = FALSE
)

capture_fit <- function(dataset, engine, candidate_label, expression) {
  candidate <- begin_candidate(root, dataset, candidate_label)
  warnings <- character()
  started <- Sys.time()
  fit <- withCallingHandlers(
    tryCatch(force(expression), error = function(e) e),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  failed <- inherits(fit, "error")
  error_text <- if (failed) conditionMessage(fit) else ""
  fit_attempts <<- rbind(fit_attempts, data.frame(
    dataset = dataset, engine = engine,
    status = if (failed) "FAILED" else "FITTED",
    elapsed_seconds = elapsed,
    warnings = paste(unique(warnings), collapse = " | "), error = error_text,
    stringsAsFactors = FALSE
  ))
  if (failed) {
    mark_candidate_failed(candidate, error_text)
    writeLines(c(paste("ERROR:", error_text), unique(warnings)),
               file.path(root, "analysis", "cache", paste0(dataset, "_", engine, "_failure.txt")))
    return(list(fit = NULL, candidate = candidate))
  }
  attr(fit, "captured_warnings") <- unique(warnings)
  list(fit = fit, candidate = candidate)
}

matrix_rows <- function(mat, dataset, engine, tier, part) {
  out <- as.data.frame(as.table(mat), stringsAsFactors = FALSE)
  names(out) <- c("trait_row", "trait_col", "estimate")
  out$dataset <- dataset
  out$engine <- engine
  out$tier <- tier
  out$part <- part
  out[, c("dataset", "engine", "tier", "part", "trait_row", "trait_col", "estimate")]
}

tidy_matrix_set <- function(mats, dataset, engine) {
  do.call(rbind, lapply(names(mats), function(nm) {
    bits <- strsplit(nm, "__", fixed = TRUE)[[1]]
    matrix_rows(mats[[nm]], dataset, engine, bits[[1]], bits[[2]])
  }))
}

glmm_matrices <- function(fit, tiers = c("individual", "occasion")) {
  vc <- VarCorr(fit)$cond
  output <- list()
  for (tier in tiers) {
    candidates <- names(vc)[sub("\\.[0-9]+$", "", names(vc)) == tier]
    if (length(candidates) != 2L) stop("Expected rr and diag blocks for ", tier)
    mats <- lapply(candidates, function(x) as.matrix(vc[[x]]))
    off <- vapply(mats, function(x) sum(abs(x[row(x) != col(x)])), numeric(1))
    shared <- mats[[which.max(off)]]
    unique <- mats[[which.min(off)]]
    output[[paste0(if (tier == "individual") "B" else "W", "__shared")]] <- shared
    output[[paste0(if (tier == "individual") "B" else "W", "__unique")]] <- unique
    output[[paste0(if (tier == "individual") "B" else "W", "__total")]] <- shared + unique
  }
  output
}

gllvm_matrices <- function(fit) {
  ans <- list()
  levels <- c(B = "unit", W = "unit_obs")
  for (short in names(levels)) for (part in c("shared", "unique", "total")) {
    ans[[paste0(short, "__", part)]] <- extract_Sigma(
      fit, level = levels[[short]], part = part, link_residual = "none"
    )$Sigma
  }
  ans
}

repeatability_rows <- function(mats, dataset, engine) {
  R <- diag(mats$B__total) / (diag(mats$B__total) + diag(mats$W__total))
  data.frame(dataset = dataset, engine = engine, trait = names(R),
             between_variance = as.numeric(diag(mats$B__total)),
             within_variance = as.numeric(diag(mats$W__total)),
             repeatability = as.numeric(R), stringsAsFactors = FALSE)
}

diagnostics_glmm <- function(fit, dataset) {
  raw_gradient <- tryCatch(max(abs(fit$obj$gr(fit$fit$par))), error = function(e) NA_real_)
  vc <- VarCorr(fit)$cond
  variances <- unlist(lapply(vc, function(x) diag(as.matrix(x))))
  data.frame(dataset = dataset, engine = "glmmTMB",
             optimizer_convergence = fit$fit$convergence,
             convergence_message = fit$fit$message %||% "",
             pd_hessian = isTRUE(fit$sdr$pdHess), raw_max_gradient = raw_gradient,
             boundary_min_variance = min(variances), stringsAsFactors = FALSE)
}

diagnostics_gllvm <- function(fit, dataset) {
  health <- tryCatch(check_gllvmTMB(fit), error = function(e) NULL)
  health_text <- if (is.null(health)) "check_gllvmTMB unavailable" else
    paste(health$component, health$status, sep = "=", collapse = " | ")
  data.frame(dataset = dataset, engine = "gllvmTMB",
             optimizer_convergence = fit$fit_health$converged,
             convergence_message = health_text,
             pd_hessian = isTRUE(fit$fit_health$pd_hessian),
             raw_max_gradient = fit$fit_health$max_gradient,
             boundary_min_variance = NA_real_, stringsAsFactors = FALSE)
}

`%||%` <- function(x, y) if (is.null(x)) y else x

fit_one_dataset <- function(dataset, wide, traits, fixed_rhs) {
  long <- as_long(wide, traits)
  formula_text <- paste0(
    "value ~ ", fixed_rhs,
    " + (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual))",
    " + (rr(0 + trait | occasion, d = 1) + diag(0 + trait | occasion))"
  )
  glmm_control <- if (dataset == "charr") {
    glmmTMB::glmmTMBControl(optimizer = optim,
      optArgs = list(method = "BFGS"),
      optCtrl = list(maxit = 3000, reltol = 1e-10))
  } else glmmTMB::glmmTMBControl(optCtrl = list(iter.max = 1500, eval.max = 2000))
  glmm_attempt <- capture_fit(dataset, "glmmTMB", "glmmTMB_ml", glmmTMB::glmmTMB(
    stats::as.formula(formula_text), data = long, family = gaussian(),
    dispformula = ~ 0,
    control = glmm_control
  ))

  gllvm_formula <- stats::as.formula(paste0(
    "value ~ ", fixed_rhs,
    " + latent(0 + trait | individual, d = 1, unique = TRUE)",
    " + latent(0 + trait | occasion, d = 1, unique = TRUE)"
  ))
  gllvm_attempt <- capture_fit(dataset, "gllvmTMB", "gllvmTMB_ml", gllvmTMB::gllvmTMB(
    gllvm_formula, data = long, trait = "trait", unit = "individual", unit_obs = "occasion",
    family = gaussian(), REML = FALSE,
    control = gllvmTMB::gllvmTMBcontrol(
      optimizer = "nlminb", n_init = 1L, init_jitter = 0,
      start_method = list(method = "indep"),
      optArgs = list(control = list(iter.max = 1500, eval.max = 2000))
    )
  ))

  glmm_fit <- glmm_attempt$fit; gllvm_fit <- gllvm_attempt$fit
  if (!is.null(glmm_fit)) mark_candidate_succeeded(glmm_attempt$candidate,
    list(data = long, formula = formula_text, fit = glmm_fit))
  if (!is.null(gllvm_fit)) mark_candidate_succeeded(gllvm_attempt$candidate,
    list(data = long, formula = gllvm_formula, fit = gllvm_fit))

  list(glmmTMB = glmm_fit, gllvmTMB = gllvm_fit)
}

knots <- readRDS(file.path(root, "analysis", "cache", "red_knots_analysis.rds"))
charr <- readRDS(file.path(root, "analysis", "cache", "charr_analysis.rds"))
fits <- list(
  red_knots = fit_one_dataset("red_knots", knots, c("mass", "gizzard", "BMR_W", "exploration"),
                              "0 + trait + trait:year + trait:diet"),
  charr = fit_one_dataset("charr", charr, c("log1p_Velocity", "Exit.time", "log_Ang.vel"),
                          "0 + trait + trait:Treatment + trait:Morph + trait:Tmean")
)

all_covariance <- list(); all_repeatability <- list(); all_diagnostics <- list()
for (dataset in names(fits)) for (engine in names(fits[[dataset]])) {
  fit <- fits[[dataset]][[engine]]
  if (is.null(fit)) next
  mats <- if (engine == "glmmTMB") glmm_matrices(fit) else gllvm_matrices(fit)
  all_covariance[[paste(dataset, engine)]] <- tidy_matrix_set(mats, dataset, engine)
  all_repeatability[[paste(dataset, engine)]] <- repeatability_rows(mats, dataset, engine)
  all_diagnostics[[paste(dataset, engine)]] <- if (engine == "glmmTMB") diagnostics_glmm(fit, dataset) else diagnostics_gllvm(fit, dataset)
}

covariance <- if (length(all_covariance)) do.call(rbind, all_covariance) else data.frame()
repeatability <- if (length(all_repeatability)) do.call(rbind, all_repeatability) else data.frame()
diagnostics <- if (length(all_diagnostics)) do.call(rbind, all_diagnostics) else data.frame()
write_csv(fit_attempts, "fit_attempts.csv")
write_csv(covariance, "covariance.csv")
write_csv(repeatability, "repeatability.csv")
write_csv(diagnostics, "model_diagnostics.csv")

for (dataset in c("red_knots", "charr")) {
  cov_one <- covariance[covariance$dataset == dataset, ]
  rep_one <- repeatability[repeatability$dataset == dataset, ]
  write_csv(cov_one, paste0(dataset, "_covariance.csv"))
  write_csv(rep_one, paste0(dataset, "_repeatability.csv"))
  if (nrow(cov_one)) {
    # Build correlations directly from extracted matrices to avoid row-order assumptions.
    rows <- list()
    for (engine in names(fits[[dataset]])) if (!is.null(fits[[dataset]][[engine]])) {
      mats <- if (engine == "glmmTMB") glmm_matrices(fits[[dataset]][[engine]]) else gllvm_matrices(fits[[dataset]][[engine]])
      for (tier in c("B", "W")) {
        cmat <- stats::cov2cor(mats[[paste0(tier, "__total")]])
        rows[[paste(engine, tier)]] <- matrix_rows(cmat, dataset, engine, tier, "correlation")
      }
    }
    corr <- do.call(rbind, rows)
    write_csv(corr, paste0(dataset, "_correlation.csv"))
    p <- ggplot(corr, aes(trait_row, trait_col, fill = estimate)) +
      geom_tile(color = "white") + geom_text(aes(label = sprintf("%.2f", estimate)), size = 3) +
      scale_fill_gradient2(limits = c(-1, 1), low = "#2166ac", mid = "white", high = "#b2182b") +
      coord_equal() + facet_grid(engine ~ tier) + labs(x = NULL, y = NULL, fill = "correlation") + theme_minimal(base_size = 11)
    ggsave(file.path(root, "analysis", "results", paste0(dataset, "_correlation_heatmap.png")), p, width = 8, height = 6, dpi = 180)
    ggsave(file.path(root, "analysis", "results", paste0(dataset, "_correlation_heatmap.pdf")), p, width = 8, height = 6)
  }
  if (nrow(rep_one)) {
    p <- ggplot(rep_one, aes(trait, repeatability, fill = engine)) + geom_col(position = "dodge") +
      coord_cartesian(ylim = c(0, 1)) + labs(x = NULL, y = "point repeatability") + theme_minimal(base_size = 11)
    ggsave(file.path(root, "analysis", "results", paste0(dataset, "_repeatability.png")), p, width = 7, height = 4, dpi = 180)
    ggsave(file.path(root, "analysis", "results", paste0(dataset, "_repeatability.pdf")), p, width = 7, height = 4)
  }
}

summary <- list(
  generated_at = format(Sys.time(), tz = "America/Edmonton", usetz = TRUE),
  specification = "analysis/SPEC.md",
  estimation = list(method = "ML", family = "Gaussian", rank_between = 1, rank_within = 1),
  data_audit = utils::read.csv(file.path(root, "analysis", "results", "data_audit.csv")),
  fit_attempts = fit_attempts,
  diagnostics = diagnostics,
  note = "Descriptive point summaries only; no calibrated empirical uncertainty claim."
)
jsonlite::write_json(summary, file.path(root, "analysis", "results", "summary.json"), pretty = TRUE, auto_unbox = TRUE, na = "null")

cat("Fitted", nrow(fit_attempts), "engine-dataset attempts.\n")
