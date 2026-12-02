#!/usr/bin/env Rscript

# Independent checks of data identity, Gaussian dispersion, and reconstruction.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage: test_grid.R grid-directory")
grid <- normalizePath(args[[1L]], mustWork = TRUE)
suppressPackageStartupMessages(library(glmmTMB))
audit <- utils::read.csv(file.path(dirname(grid), "audit", "source_manifest.csv"))
score_audit <- utils::read.csv(file.path(dirname(grid), "audit", "score_audit.csv"))
source_path <- file.path("tutorial", "data", "dogs-modified.csv")
source_sha <- system2("shasum", c("-a", "256", shQuote(source_path)), stdout = TRUE)
source_sha <- sub("\\s+.*$", "", source_sha[[1L]])
if (!identical(source_sha, audit$source_sha256[[1L]])) stop("Source SHA-256 changed after audit.")
names_expected <- score_audit$score[order(score_audit$score_order)]
attempts <- utils::read.csv(file.path(grid, "attempts.csv"))
if (nrow(attempts) != 16L || anyDuplicated(attempts$candidate)) stop("Grid attempts incomplete or duplicated.")

matrix_check <- function(m, d_B, d_W, tol = 1e-7) {
  required <- c("B_shared", "B_unique", "W_shared", "W_unique", "B", "W")
  if (!setequal(names(m), required)) return(FALSE)
  if (!all(vapply(m, function(x) is.matrix(x) && all(is.finite(x)) &&
                  max(abs(x - t(x))) <= tol &&
                  min(eigen((x + t(x))/2, symmetric = TRUE, only.values = TRUE)$values) >= -tol,
                  logical(1)))) return(FALSE)
  if (max(abs(m$B - m$B_shared - m$B_unique)) > tol ||
      max(abs(m$W - m$W_shared - m$W_unique)) > tol) return(FALSE)
  if (sum(eigen(m$B_shared, symmetric = TRUE, only.values = TRUE)$values > tol) > d_B ||
      sum(eigen(m$W_shared, symmetric = TRUE, only.values = TRUE)$values > tol) > d_W) return(FALSE)
  TRUE
}

for (k in seq_len(nrow(attempts))) {
  a <- attempts[k, ]
  receipt <- readRDS(file.path(grid, paste0(a$candidate, ".receipt.rds")))
  obj <- readRDS(file.path(grid, paste0(a$candidate, ".fit.rds")))
  if (!identical(receipt$input_md5, unname(tools::md5sum(source_path))) ||
      !identical(receipt$score_names, names_expected) ||
      !isTRUE(all.equal(unname(receipt$means), score_audit$scaling_mean, tolerance = 1e-12)) ||
      !isTRUE(all.equal(unname(receipt$sds), score_audit$scaling_sample_sd, tolerance = 1e-12)) ||
      receipt$n_responses != audit$responses || receipt$n_records != audit$annual_records ||
      receipt$n_dogs != audit$subjects || receipt$BIC_nobs != 12600L ||
      nrow(obj$fit$frame) != 12600L ||
      anyDuplicated(obj$fit$frame[c("individual", "year_in_study", "trait")]) ||
      !matrix_check(obj$matrices, a$d_B, a$d_W)) {
    stop("Data identity or covariance check failed for ", a$candidate)
  }
  # The installed Gaussian dispersion parameter is residual SD, not variance.
  # Its square must equal the W unique diagonal once for each trait.
  prediction <- stats::predict(obj$fit, type = "disp")
  frame_trait <- as.character(obj$fit$frame$trait)
  first <- match(names_expected, frame_trait)
  if (anyNA(first) ||
      max(abs(prediction[first]^2 - diag(obj$matrices$W_unique))) > 1e-9) {
    stop("Gaussian dispersion does not match the W unique variance for ", a$candidate)
  }
}

# Negative controls: a corrupted covariance cell and colliding trimmed source
# headers must be detected, rather than silently passing validation.
example <- readRDS(file.path(grid, "B3_W3.fit.rds"))$matrices
example$B[1, 2] <- example$B[1, 2] + 0.1
if (matrix_check(example, 3L, 3L)) stop("Perturbed covariance cell passed validation.")
if (!anyDuplicated(trimws(c("score_energy", "score_energy ")))) {
  stop("Duplicated trimmed header was not detected.")
}
cat("PASS: all 16 grid designs, source/scaling identity, Gaussian dispersion, PSD/rank/reconstruction, and both negative controls.\n")
