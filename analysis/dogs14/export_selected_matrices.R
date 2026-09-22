#!/usr/bin/env Rscript

# Aggregate, trait-level model summaries for the online exploratory lesson.
# No dog score, identifier, or latent dog/occasion coordinate is exported.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage: export_selected_matrices.R grid-directory")
root <- normalizePath(getwd(), mustWork = TRUE)
grid <- normalizePath(args[[1L]], mustWork = TRUE)
cache_root <- dirname(grid)
out <- file.path(root, "analysis", "dogs14", "results")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(glmmTMB))

extract_11 <- function(fit, traits) {
  vc <- glmmTMB::VarCorr(fit)$cond
  block <- function(group, code) {
    nm <- names(vc)[sub("\\.[0-9]+$", "", names(vc)) == group]
    nm[vapply(vc[nm], function(x) names(attr(x, "blockCode"))[[1L]], character(1)) == code]
  }
  normalise <- function(x) {
    x <- as.matrix(x)
    nm <- sub("^trait", "", rownames(x))
    if (!setequal(nm, traits)) stop("Trait labels changed in 11-score fit.")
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

models <- list(
  B1_W1 = readRDS(file.path(grid, "B1_W1.fit.rds"))$matrices,
  B3_W3 = readRDS(file.path(grid, "B3_W3.fit.rds"))$matrices
)
s11 <- list.dirs(cache_root, recursive = FALSE, full.names = TRUE)
s11 <- s11[grepl("^sensitivity11-", basename(s11))]
if (length(s11) != 1L) stop("Expected one retained 11-score sensitivity fit.")
fit11 <- readRDS(file.path(s11, "fit.rds"))
traits11 <- levels(fit11$frame$trait)
models$B3_W3_11_scores <- extract_11(fit11, traits11)

matrix_rows <- list(); cor_rows <- list(); loading_rows <- list(); index_rows <- list()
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
cat("Exported model-level covariance, correlation, rotated loading and trait-index summaries; no dog-level rows.\n")
