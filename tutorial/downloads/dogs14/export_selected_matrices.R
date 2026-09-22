#!/usr/bin/env Rscript

# Aggregate, trait-level model summaries for the online exploratory lesson.
# The two rank leaders are read from the exact routes in the refined ledger.
# No dog score, identifier, or latent dog/occasion coordinate is exported.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage: export_selected_matrices.R grid-directory")
root <- normalizePath(getwd(), mustWork = TRUE)
grid <- normalizePath(args[[1L]], mustWork = TRUE)
cache_root <- dirname(grid)
out <- file.path(root, "analysis", "dogs14", "results")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(glmmTMB))

extract_fit_matrices <- function(fit, traits) {
  vc <- glmmTMB::VarCorr(fit)$cond
  block <- function(group, code) {
    groups <- sub("\\.[0-9]+$", "", names(vc))
    codes <- vapply(vc, function(x) {
      z <- attr(x, "blockCode")
      if (is.null(z) || !length(z)) NA_character_ else names(z)[[1L]]
    }, character(1))
    hit <- names(vc)[groups == group & codes == code]
    if (length(hit) != 1L) stop("Expected one ", group, " ", code, " covariance block.")
    hit
  }
  normalise <- function(x) {
    x <- as.matrix(x)
    nm <- sub("^trait", "", rownames(x))
    if (!setequal(nm, traits)) stop("Trait labels changed in selected fit.")
    x <- x[match(traits, nm), match(traits, nm), drop = FALSE]
    dimnames(x) <- list(traits, traits)
    x
  }
  bb <- normalise(vc[[block("individual", "rr")]])
  bu <- normalise(vc[[block("individual", "diag")]])
  ww <- normalise(vc[[block("occasion", "rr")]])
  disp <- glmmTMB::fixef(fit)$disp
  wanted <- paste0("trait", traits)
  if (!setequal(names(disp), wanted)) stop("Dispersion labels changed.")
  wu <- diag(exp(disp[match(wanted, names(disp))])^2, nrow = length(traits))
  dimnames(wu) <- list(traits, traits)
  list(B_shared = bb, B_unique = bu, W_shared = ww, W_unique = wu,
       B = bb + bu, W = ww + wu)
}

rank_file <- file.path(out, "rank_grid_refined.csv")
refinement_file <- file.path(out, "refinement_attempts.csv")
if (!file.exists(rank_file) || !file.exists(refinement_file))
  stop("Run export_aggregate_results.R first to freeze selected fit routes.")
rank_ledger <- utils::read.csv(rank_file, stringsAsFactors = FALSE)
refinement_ledger <- utils::read.csv(refinement_file, stringsAsFactors = FALSE)
resolve_selected_fit <- function(candidate) {
  row <- rank_ledger[rank_ledger$candidate == candidate, , drop = FALSE]
  if (nrow(row) != 1L || !isTRUE(row$fit_healthy))
    stop("Expected one healthy selected rank record for ", candidate)
  if (row$selected_route == "first_pass") {
    path <- file.path(grid, paste0(candidate, ".fit.rds"))
  } else {
    attempts <- refinement_ledger[
      refinement_ledger$candidate == candidate & refinement_ledger$fit_healthy &
        vapply(seq_len(nrow(refinement_ledger)), function(i) {
          z <- refinement_ledger[i, , drop = FALSE]
          paste0(z$route, "_seed", z$seed, "_jitter",
                 format(z$jitter_sd, scientific = FALSE, trim = TRUE)) == row$selected_route
        }, logical(1)), , drop = FALSE]
    if (nrow(attempts) != 1L) stop("Selected refinement is absent or ambiguous for ", candidate)
    label <- paste0(candidate, "-", gsub("_", "-", row$selected_route))
    matches <- list.files(cache_root,
      pattern = paste0("^", label, "[.]fit[.]rds$"),
      recursive = TRUE, full.names = TRUE)
    if (length(matches) != 1L) stop("Expected one saved selected fit for ", candidate)
    path <- matches[[1L]]
    source_hash <- unname(tools::md5sum(file.path(grid, paste0(candidate, ".fit.rds"))))
    if (is.na(attempts$input_fit_md5) || attempts$input_fit_md5 != source_hash)
      stop("Selected refinement does not match the frozen grid fit for ", candidate)
  }
  if (!file.exists(path)) stop("Selected fit file is missing for ", candidate)
  list(path = path, row = row)
}

models <- list(); source_rows <- list()
for (candidate in c("B1_W1", "B3_W3")) {
  selected <- resolve_selected_fit(candidate)
  stored <- readRDS(selected$path)
  fit <- if (inherits(stored, "glmmTMB")) stored else stored$fit
  if (!inherits(fit, "glmmTMB")) stop("Selected fit has the wrong object type: ", candidate)
  traits <- levels(fit$frame$trait)
  models[[candidate]] <- extract_fit_matrices(fit, traits)
  source_rows[[candidate]] <- data.frame(
    model = candidate, d_B = selected$row$d_B, d_W = selected$row$d_W,
    selected_route = selected$row$selected_route,
    fit_file_md5 = unname(tools::md5sum(selected$path)),
    trait_count = length(traits), stringsAsFactors = FALSE)
}
s11 <- list.dirs(cache_root, recursive = FALSE, full.names = TRUE)
s11 <- s11[grepl("^sensitivity11-", basename(s11))]
if (length(s11) != 1L) stop("Expected one retained 11-score sensitivity fit.")
fit11 <- readRDS(file.path(s11, "fit.rds"))
traits11 <- levels(fit11$frame$trait)
models$B3_W3_11_scores <- extract_fit_matrices(fit11, traits11)
source_rows$B3_W3_11_scores <- data.frame(
  model = "B3_W3_11_scores", d_B = 3L, d_W = 3L,
  selected_route = "retained eleven-score sensitivity fit",
  fit_file_md5 = unname(tools::md5sum(file.path(s11, "fit.rds"))),
  trait_count = length(traits11), stringsAsFactors = FALSE)

matrix_rows <- list(); cor_rows <- list(); loading_rows <- list(); index_rows <- list()
shared_rows <- list()
for (name in names(models)) {
  m <- models[[name]]
  traits <- rownames(m$B)
  for (tier in c("B", "W")) {
    for (part in c("total", "shared", "unique")) {
      x <- m[[if (part == "total") tier else paste0(tier, "_", part)]]
      z <- as.data.frame(as.table(x), stringsAsFactors = FALSE)
      names(z) <- c("trait_row", "trait_col", "estimate")
      z$model <- name; z$tier <- tier; z$part <- part
      matrix_rows[[length(matrix_rows) + 1L]] <- z
    }
    cmat <- stats::cov2cor(m[[tier]])
    z <- as.data.frame(as.table(cmat), stringsAsFactors = FALSE)
    names(z) <- c("trait_row", "trait_col", "correlation")
    z$model <- name; z$tier <- tier
    cor_rows[[length(cor_rows) + 1L]] <- z
    eig <- eigen((m[[paste0(tier, "_shared")]] +
                  t(m[[paste0(tier, "_shared")]])) / 2, symmetric = TRUE)
    rank <- if (grepl("B1_W1", name, fixed = TRUE)) 1L else 3L
    shared <- m[[paste0(tier, "_shared")]]
    sh <- as.data.frame(as.table(shared), stringsAsFactors = FALSE)
    names(sh) <- c("trait_row", "trait_col", "estimate")
    sh$model <- name; sh$tier <- tier
    shared_rows[[length(shared_rows) + 1L]] <- sh
    for (axis in seq_len(rank)) {
      load <- eig$vectors[, axis] * sqrt(max(eig$values[[axis]], 0))
      pivot <- which.max(abs(load))
      if (load[[pivot]] < 0) load <- -load
      loading_rows[[length(loading_rows) + 1L]] <- data.frame(
        model = name, tier = tier, axis = axis, trait = traits,
        loading = load, shared_eigenvalue = eig$values[[axis]],
        orientation = "largest absolute loading positive",
        stringsAsFactors = FALSE)
    }
  }
  index_rows[[length(index_rows) + 1L]] <- data.frame(
    model = name, trait = traits,
    between_variance = diag(m$B), within_variance = diag(m$W),
    repeatability = diag(m$B)/(diag(m$B)+diag(m$W)),
    between_communality = diag(m$B_shared)/diag(m$B),
    within_communality = diag(m$W_shared)/diag(m$W),
    stringsAsFactors = FALSE)
}
utils::write.csv(do.call(rbind, matrix_rows), file.path(out, "model_covariance_matrices.csv"), row.names = FALSE)
utils::write.csv(do.call(rbind, cor_rows), file.path(out, "model_correlation_matrices.csv"), row.names = FALSE)
utils::write.csv(do.call(rbind, loading_rows), file.path(out, "model_canonical_loadings.csv"), row.names = FALSE)
utils::write.csv(do.call(rbind, index_rows), file.path(out, "model_trait_indices.csv"), row.names = FALSE)
utils::write.csv(do.call(rbind, shared_rows), file.path(out, "ordination_shared_covariance_matrices.csv"), row.names = FALSE)
utils::write.csv(do.call(rbind, source_rows), file.path(out, "ordination_source_manifest.csv"), row.names = FALSE)
cat("Exported selected-route covariance, correlation, loading and trait-index summaries; no dog-level rows.\n")
