#!/usr/bin/env Rscript

# Recompute report artifacts from retained selected fit objects.  Candidates are
# promoted only when they meet the declared numerical acceptance gate.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(gllvmTMB); library(jsonlite) })
dir.create(file.path(root, "analysis", "results"), recursive = TRUE, showWarnings = FALSE)
write_csv <- function(x, name) utils::write.csv(x, file.path(root, "analysis", "results", name), row.names = FALSE)

glmm_matrices <- function(fit, tiers = c("individual", "occasion")) {
  vc <- VarCorr(fit)$cond; ans <- list()
  for (tier in tiers) {
    candidates <- names(vc)[sub("\\.[0-9]+$", "", names(vc)) == tier]
    mats <- lapply(candidates, function(x) as.matrix(vc[[x]]))
    off <- vapply(mats, function(x) sum(abs(x[row(x) != col(x)])), numeric(1))
    short <- if (tier == "individual") "B" else "W"
    ans[[paste0(short, "__shared")]] <- mats[[which.max(off)]]
    if (length(mats) == 1L && tier == "occasion") {
      disp <- exp(fixef(fit)$disp)
      disp <- disp[match(rownames(ans[[paste0(short, "__shared")]]), names(disp))]
      unique <- diag(disp^2, nrow = length(disp))
      dimnames(unique) <- dimnames(ans[[paste0(short, "__shared")]])
      ans[[paste0(short, "__unique")]] <- unique
    } else ans[[paste0(short, "__unique")]] <- mats[[which.min(off)]]
    ans[[paste0(short, "__total")]] <- ans[[paste0(short, "__shared")]] + ans[[paste0(short, "__unique")]]
  }; ans
}
gllvm_matrices <- function(fit) {
  ans <- list(); levels <- c(B = "unit", W = "unit_obs")
  for (short in names(levels)) {
    total <- extract_Sigma(fit, level = levels[[short]], part = "total", link_residual = "none")$Sigma
    shared <- extract_Sigma(fit, level = levels[[short]], part = "shared", link_residual = "none")$Sigma
    unique <- extract_Sigma(fit, level = levels[[short]], part = "unique", link_residual = "none")$Sigma
    # Some latent fits return NULL for `part = "unique"`; the fitted total
    # minus shared covariance is the same diagonal Psi on this Gaussian route.
    if (is.null(unique)) unique <- total - shared
    ans[[paste0(short, "__total")]] <- total
    ans[[paste0(short, "__shared")]] <- shared
    ans[[paste0(short, "__unique")]] <- unique
  }
  ans
}
matrix_rows <- function(m, dataset, engine, selected_attempt, run_id, fit_md5, tier, part) {
  x <- as.data.frame(as.table(m), stringsAsFactors = FALSE); names(x) <- c("trait_row", "trait_col", "estimate")
  x$dataset <- dataset; x$engine <- engine; x$selected_attempt <- selected_attempt
  x$run_id <- run_id; x$fit_md5 <- fit_md5; x$tier <- tier; x$part <- part
  x[, c("dataset", "engine", "selected_attempt", "run_id", "fit_md5",
        "tier", "part", "trait_row", "trait_col", "estimate")]
}
health_glmm <- function(fit) {
  grad <- tryCatch(max(abs(fit$obj$gr(fit$fit$par))), error = function(e) NA_real_)
  vc <- VarCorr(fit)$cond; vars <- unlist(lapply(vc, function(z) diag(as.matrix(z))))
  list(code = fit$fit$convergence, converged = isTRUE(fit$fit$convergence == 0), pd = isTRUE(fit$sdr$pdHess), gradient = grad,
       boundary = if (min(vars) < 1e-6) "near-zero covariance variance" else "none")
}
health_gllvm <- function(fit) {
  h <- fit$fit_health
  list(code = NA_integer_, converged = isTRUE(h$converged), pd = isTRUE(h$pd_hessian), gradient = h$max_gradient,
       boundary = if (length(h$boundary_flags) && !is.na(h$boundary_flags) && h$boundary_flags != "none") h$boundary_flags else "none")
}
read_fit <- function(dataset, candidate) read_current_candidate(candidate_reference(root, dataset, candidate))

# Each original cache rds contains list(data, formula, fit); repair rds contains a fit.
unwrap <- function(x) if (is.list(x) && "fit" %in% names(x)) x$fit else x
main <- list(
  red_knots = list(glmmTMB = unwrap(read_fit("red_knots", "glmmTMB_ml")),
                   gllvmTMB = unwrap(read_fit("red_knots", "gllvmTMB_ml"))),
  dogs = list(glmmTMB = read_fit("dogs", "glmmTMB_W_dispersion_BFGS"),
              gllvmTMB = read_fit("dogs", "gllvmTMB_BFGS")),
  charr = list(glmmTMB = unwrap(read_fit("charr", "glmmTMB_ml")),
               gllvmTMB = unwrap(read_fit("charr", "gllvmTMB_ml")))
)
attempt_name <- list(red_knots = list(glmmTMB = "glmmTMB_ml", gllvmTMB = "gllvmTMB_ml"),
                     dogs = list(glmmTMB = "glmmTMB_W_dispersion_BFGS", gllvmTMB = "gllvmTMB_BFGS"),
                     charr = list(glmmTMB = "glmmTMB_ml", gllvmTMB = "gllvmTMB_ml"))

# If a repair candidate passes the gate, prefer it for that engine.
repair_paths <- list(
  glmmTMB = c("glmmTMB_W_dispersion_BFGS", "glmmTMB_W_dispersion", "glmmTMB_nlminb_from_bfgs", "glmmTMB_residual_start"),
  gllvmTMB = c("gllvmTMB_nlminb_multistart3", "gllvmTMB_BFGS")
)
for (engine in names(repair_paths)) for (candidate in repair_paths[[engine]]) {
  candidate_fit <- read_fit("charr", candidate)
  if (is.null(candidate_fit)) next
  h <- if (engine == "glmmTMB") health_glmm(candidate_fit) else health_gllvm(candidate_fit)
  if (h$converged && h$pd && is.finite(h$gradient) && h$gradient <= 0.01) {
    main$charr[[engine]] <- candidate_fit; attempt_name$charr[[engine]] <- candidate; break
  }
}

# A report is paired evidence only when every selected object was created by a
# current successful run and meets the declared numerical gate.
run_id <- current_run_id(root)
if (is.null(run_id)) stop("No current analysis run receipt; rerun analysis/run_all.R before finalizing.", call. = FALSE)
selected_receipts <- list()
for (dataset in names(main)) for (engine in names(main[[dataset]])) {
  fit <- main[[dataset]][[engine]]
  selected <- attempt_name[[dataset]][[engine]]
  receipt <- current_candidate_receipt(candidate_reference(root, dataset, selected))
  if (is.null(receipt) || !identical(receipt$run_id, run_id))
    stop("Required selected fit lacks a current-run successful receipt: ",
         dataset, "/", engine, " (", selected, ")", call. = FALSE)
  selected_receipts[[paste(dataset, engine)]] <- receipt
  if (is.null(fit)) stop("Required selected fit is missing or lacks a current successful receipt: ",
                         dataset, "/", engine, " (", selected, ")", call. = FALSE)
  h <- if (engine == "glmmTMB") health_glmm(fit) else health_gllvm(fit)
  if (!(h$converged && h$pd && is.finite(h$gradient) && h$gradient <= 0.01))
    stop("Required selected fit is numerically unhealthy: ", dataset, "/", engine,
         " (", selected, ")", call. = FALSE)
}

acc <- list(); cov_rows <- list(); rep_rows <- list(); comm_rows <- list(); diag_rows <- list()
for (dataset in names(main)) for (engine in names(main[[dataset]])) {
  fit <- main[[dataset]][[engine]]
  if (is.null(fit)) next
  h <- if (engine == "glmmTMB") health_glmm(fit) else health_gllvm(fit)
  accepted <- h$converged && h$pd && is.finite(h$gradient) && h$gradient <= 0.01
  chosen <- attempt_name[[dataset]][[engine]]
  receipt <- selected_receipts[[paste(dataset, engine)]]
  acc[[paste(dataset, engine)]] <- data.frame(
    dataset = dataset, engine = engine, accepted = accepted,
    optimizer_code = h$code, optimizer_converged = h$converged,
    pd_hessian = h$pd, raw_max_gradient = h$gradient,
    boundary_note = h$boundary, selected_attempt = chosen, run_id = receipt$run_id,
    fit_md5 = receipt$fit_md5, stringsAsFactors = FALSE)
  mats <- if (engine == "glmmTMB") glmm_matrices(fit) else gllvm_matrices(fit)
  for (nm in names(mats)) {
    bits <- strsplit(nm, "__", fixed = TRUE)[[1]]
    cov_rows[[paste(dataset, engine, nm)]] <- matrix_rows(
      mats[[nm]], dataset, engine, chosen, receipt$run_id, receipt$fit_md5, bits[[1]], bits[[2]]
    )
  }
  for (tier in c("B", "W")) {
    total <- mats[[paste0(tier, "__total")]]; shared <- mats[[paste0(tier, "__shared")]]
    eig <- min(eigen((total + t(total)) / 2, symmetric = TRUE, only.values = TRUE)$values)
    diag_rows[[paste(dataset, engine, tier)]] <- data.frame(dataset = dataset, engine = engine, selected_attempt = chosen,
      tier = tier, covariance_min_eigenvalue = eig, stringsAsFactors = FALSE)
    comm <- diag(shared) / diag(total)
    comm_rows[[paste(dataset, engine, tier)]] <- data.frame(dataset = dataset, engine = engine, selected_attempt = chosen,
      tier = tier, trait = names(comm), communality = as.numeric(comm), stringsAsFactors = FALSE)
  }
  R <- diag(mats$B__total) / (diag(mats$B__total) + diag(mats$W__total))
  rep_rows[[paste(dataset, engine)]] <- data.frame(dataset = dataset, engine = engine, selected_attempt = chosen,
    trait = names(R), between_variance = as.numeric(diag(mats$B__total)), within_variance = as.numeric(diag(mats$W__total)),
    repeatability = as.numeric(R), stringsAsFactors = FALSE)
}
acceptance <- do.call(rbind, acc); covariance <- do.call(rbind, cov_rows); repeatability <- do.call(rbind, rep_rows)
communality <- do.call(rbind, comm_rows); covariance_diagnostics <- do.call(rbind, diag_rows)
write_csv(acceptance, "acceptance.csv"); write_csv(covariance, "covariance.csv"); write_csv(repeatability, "repeatability.csv")
write_csv(communality, "communalities.csv"); write_csv(covariance_diagnostics, "covariance_diagnostics.csv")
for (dataset in unique(covariance$dataset)) {
  write_csv(covariance[covariance$dataset == dataset, ], paste0(dataset, "_covariance.csv"))
  write_csv(repeatability[repeatability$dataset == dataset, ], paste0(dataset, "_repeatability.csv"))
  write_csv(communality[communality$dataset == dataset, ], paste0(dataset, "_communalities.csv"))
}

comparison <- do.call(rbind, lapply(names(main), function(dataset) {
  g <- main[[dataset]]$glmmTMB; x <- main[[dataset]]$gllvmTMB
  gm <- glmm_matrices(g); xm <- gllvm_matrices(x)
  data.frame(
    dataset = dataset,
    glmmTMB_attempt = attempt_name[[dataset]]$glmmTMB,
    gllvmTMB_attempt = attempt_name[[dataset]]$gllvmTMB,
    glmmTMB_logLik = suppressWarnings(as.numeric(logLik(g))),
    gllvmTMB_logLik = suppressWarnings(as.numeric(logLik(x))),
    glmmTMB_objective = g$fit$objective,
    gllvmTMB_objective = x$fit_health$objective,
    max_abs_covariance_difference_B = max(abs(gm$B__total - xm$B__total)),
    max_abs_covariance_difference_W = max(abs(gm$W__total - xm$W__total)),
    stringsAsFactors = FALSE
  )
}))
write_csv(comparison, "engine_comparison.csv")

summary <- list(
  generated_at = format(Sys.time(), tz = "America/Edmonton", usetz = TRUE),
  specification = "analysis/SPEC.md", estimation = list(method = "ML", family = "Gaussian", rank_between = 1, rank_within = 1),
  acceptance = acceptance, covariance_diagnostics = covariance_diagnostics, engine_comparison = comparison,
  note = "Acceptance requires optimizer convergence, a positive-definite Hessian, and raw maximum gradient <= 0.01. Results marked accepted=false are retained descriptive attempts, not accepted paired evidence."
)
write_json(summary, file.path(root, "analysis", "results", "summary.json"), pretty = TRUE, auto_unbox = TRUE, na = "null")
cat("Finalized acceptance and covariance artifacts.\n")
