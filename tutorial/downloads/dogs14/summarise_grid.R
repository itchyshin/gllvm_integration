#!/usr/bin/env Rscript

# Summarise a frozen first-pass grid without silently dropping failed fits.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage: summarise_grid.R grid-directory")
grid <- normalizePath(args[[1L]], mustWork = TRUE)
attempts <- utils::read.csv(file.path(grid, "attempts.csv"), stringsAsFactors = FALSE)
if (anyDuplicated(attempts$candidate)) stop("Duplicate candidate rows.")
all_names <- as.vector(outer(0:3, 0:3, function(b, w) paste0("B", b, "_W", w)))
if (!setequal(attempts$candidate, all_names)) stop("The grid is incomplete; retain and inspect its failure ledger.")
out <- do.call(rbind, lapply(seq_len(nrow(attempts)), function(i) {
  a <- attempts[i, ]
  path <- file.path(grid, paste0(a$candidate, ".receipt.rds"))
  x <- if (file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL) else NULL
  data.frame(
    candidate = a$candidate, d_B = a$d_B, d_W = a$d_W,
    process_status = a$status, process_seconds = a$elapsed_seconds,
    fit_status = if (is.null(x)) "no_receipt" else x$status,
    objective = if (is.null(x)) NA_real_ else x$objective,
    logLik = if (is.null(x)) NA_real_ else x$logLik,
    npar = if (is.null(x)) NA_real_ else x$npar,
    AIC = if (is.null(x)) NA_real_ else x$AIC,
    BIC = if (is.null(x)) NA_real_ else x$BIC,
    BIC_nobs = if (is.null(x)) NA_real_ else x$BIC_nobs,
    convergence = if (is.null(x)) NA_integer_ else x$convergence,
    pd_hessian = if (is.null(x)) NA else x$pd_hessian,
    max_gradient = if (is.null(x)) NA_real_ else x$max_gradient,
    covariance_valid = if (is.null(x)) NA else x$covariance_valid,
    near_zero_unique_B = if (is.null(x)) NA else x$near_zero_unique_B,
    near_zero_unique_W = if (is.null(x)) NA else x$near_zero_unique_W,
    fit_healthy = if (is.null(x)) FALSE else isTRUE(x$fit_healthy),
    stringsAsFactors = FALSE
  )
}))
out <- out[order(out$d_B, out$d_W), ]
out$delta_AIC <- out$AIC - min(out$AIC[out$fit_healthy], na.rm = TRUE)
out$delta_BIC <- out$BIC - min(out$BIC[out$fit_healthy], na.rm = TRUE)
utils::write.csv(out, file.path(grid, "candidate_summary.csv"), row.names = FALSE)
print(out[c("candidate", "fit_healthy", "AIC", "delta_AIC", "BIC", "delta_BIC",
            "max_gradient", "pd_hessian", "near_zero_unique_B", "near_zero_unique_W")],
      row.names = FALSE, digits = 5)
healthy <- out[out$fit_healthy & is.finite(out$AIC), ]
if (nrow(healthy)) {
  near <- healthy[healthy$AIC <= min(healthy$AIC) + 2, ]
  near <- near[order(near$d_B + near$d_W, near$AIC), ]
  cat("Provisional AIC rule chooses", near$candidate[[1L]],
      "among healthy candidates within 2 AIC units.\n")
} else {
  cat("No healthy candidate; no rank selection.\n")
}
