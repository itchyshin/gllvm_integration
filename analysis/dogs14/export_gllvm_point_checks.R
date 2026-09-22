#!/usr/bin/env Rscript

# Export aggregate implementation-check receipts; no fitted objects or records.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage: export_gllvm_point_checks.R cache-directory")
cache <- normalizePath(args[[1L]], mustWork = TRUE)
dirs <- list.dirs(cache, recursive = FALSE, full.names = TRUE)
dirs <- dirs[grepl("^gllvm-point-", basename(dirs))]
if (!length(dirs)) stop("No gllvmTMB point-check attempts found.")
read_process <- function(path) {
  if (!file.exists(path)) return(list())
  x <- strsplit(readLines(path), "=", fixed = TRUE)
  stats::setNames(lapply(x, function(y) paste(y[-1L], collapse = "=")),
                  vapply(x, `[[`, character(1), 1L))
}
get <- function(x, name, default = NA) if (is.null(x[[name]])) default else x[[name]]
rows <- lapply(dirs, function(d) {
  p <- read_process(file.path(d, "process.txt"))
  receipt_path <- file.path(d, "receipt.rds")
  diff_path <- file.path(d, "covariance_differences.csv")
  receipt <- if (file.exists(receipt_path)) readRDS(receipt_path) else NULL
  diffs <- if (file.exists(diff_path)) utils::read.csv(diff_path) else NULL
  data.frame(
    attempt = basename(d),
    process_status = get(p, "status"),
    process_seconds = as.numeric(get(p, "elapsed_seconds")),
    fit_status = if (is.null(receipt)) "no_receipt" else receipt$status,
    optimizer = if (is.null(receipt)) get(p, "optimizer", "initial_script") else
      get(receipt, "optimizer", get(receipt$health, "optimizer")),
    package_version = if (is.null(receipt)) NA_character_ else receipt$gllvmTMB_version,
    n_values = if (is.null(receipt)) NA_integer_ else receipt$input_rows,
    optimizer_converged = if (is.null(receipt)) NA else receipt$health$optimizer_converged,
    fit_converged = if (is.null(receipt)) NA else receipt$health$converged,
    pd_hessian = if (is.null(receipt)) NA else receipt$health$pd_hessian,
    max_gradient = if (is.null(receipt)) NA_real_ else receipt$health$max_gradient,
    max_abs_matrix_difference = if (is.null(diffs)) NA_real_ else max(diffs$max_abs_difference),
    stringsAsFactors = FALSE
  )
})
out <- file.path(getwd(), "analysis", "dogs14", "results", "gllvm_point_checks.csv")
utils::write.csv(do.call(rbind, rows), out, row.names = FALSE)
cat("Exported ", length(rows), " aggregate gllvmTMB point-check attempts.\n", sep = "")
