# Candidate-fit provenance.  A rerun first invalidates its public slot, so a
# failed attempt cannot leave a previous same-name RDS eligible for selection.

`%||%` <- function(x, y) if (is.null(x)) y else x

git_commit_sha <- function(root, git_bin = Sys.which("git")) {
  root <- normalizePath(root, mustWork = TRUE)
  if (!is.character(git_bin) || length(git_bin) != 1L || !nzchar(git_bin)) {
    stop("Git is required to record an exact commit SHA.", call. = FALSE)
  }
  output <- suppressWarnings(system2(git_bin,
    c("-C", shQuote(root), "rev-parse", "--verify", "HEAD^{commit}"),
    stdout = TRUE, stderr = FALSE
  ))
  status <- attr(output, "status")
  if (!is.null(status) || length(output) != 1L || !grepl("^[0-9a-f]{40}$", output)) {
    stop("Could not record a verified Git commit SHA for ", root, ".", call. = FALSE)
  }
  output
}

candidate_run_id <- function() {
  paste0(format(Sys.time(), "%Y%m%dT%H%M%OS6"), "-", Sys.getpid())
}

atomic_save_rds <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(".tmp-", tmpdir = dirname(path))
  saveRDS(object, tmp)
  if (!file.rename(tmp, path)) stop("Could not atomically publish ", path, call. = FALSE)
  invisible(path)
}

candidate_receipt_path <- function(candidate) paste0(candidate$fit_path, ".receipt.rds")

candidate_reference <- function(root, dataset, label) {
  list(root = root, dataset = dataset, label = label,
       fit_path = file.path(root, "analysis", "cache", paste0(dataset, "_", label, ".rds")))
}

current_run_id <- function(root) {
  path <- file.path(root, "analysis", "cache", "current_run.rds")
  run <- if (file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL) else NULL
  if (is.list(run) && is.character(run$run_id) && length(run$run_id) == 1L) run$run_id else NULL
}

write_candidate_receipt <- function(candidate, status, detail = "", fit_md5 = NA_character_) {
  receipt <- list(
    schema_version = 1L, dataset = candidate$dataset, candidate = candidate$label,
    run_id = candidate$run_id, attempt_id = candidate$attempt_id, status = status,
    recorded_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    fit_path = candidate$fit_path, fit_md5 = fit_md5, detail = detail
  )
  atomic_save_rds(receipt, candidate_receipt_path(candidate))
  invisible(receipt)
}

begin_candidate <- function(root, dataset, label) {
  candidate <- candidate_reference(root, dataset, label)
  candidate$run_id <- Sys.getenv("GLLVM_ANALYSIS_RUN_ID", unset = current_run_id(root) %||% candidate_run_id())
  candidate$attempt_id <- candidate_run_id()
  archive <- file.path(root, "analysis", "cache", "archive", paste0(dataset, "_", label), candidate$attempt_id)
  dir.create(archive, recursive = TRUE, showWarnings = FALSE)
  for (path in c(candidate$fit_path, candidate_receipt_path(candidate))) {
    if (!file.exists(path)) next
    destination <- file.path(archive, basename(path))
    if (!file.rename(path, destination)) {
      if (!file.copy(path, destination, overwrite = FALSE)) stop("Could not archive ", path, call. = FALSE)
      unlink(path)
    }
  }
  write_candidate_receipt(candidate, "RUNNING", "Candidate slot invalidated before rerun.")
  candidate
}

mark_candidate_succeeded <- function(candidate, fit) {
  atomic_save_rds(fit, candidate$fit_path)
  write_candidate_receipt(candidate, "FITTED", fit_md5 = unname(tools::md5sum(candidate$fit_path)))
  invisible(candidate$fit_path)
}

mark_candidate_failed <- function(candidate, detail) {
  failure_dir <- file.path(candidate$root, "analysis", "cache", "attempts")
  dir.create(failure_dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(c(paste("run_id:", candidate$run_id), paste("ERROR:", detail)),
             file.path(failure_dir, paste0(candidate$dataset, "_", candidate$label, "-", candidate$run_id, "-failure.txt")))
  write_candidate_receipt(candidate, "FAILED", detail = detail)
  invisible(candidate)
}

is_current_candidate <- function(candidate) {
  receipt_path <- candidate_receipt_path(candidate)
  if (!file.exists(candidate$fit_path) || !file.exists(receipt_path)) return(FALSE)
  receipt <- tryCatch(readRDS(receipt_path), error = function(e) NULL)
  if (is.null(receipt) || !identical(receipt$schema_version, 1L) ||
      !identical(receipt$status, "FITTED") || !identical(receipt$dataset, candidate$dataset) ||
      !identical(receipt$candidate, candidate$label) || !identical(receipt$fit_path, candidate$fit_path) ||
      !is.character(receipt$fit_md5) || length(receipt$fit_md5) != 1L) return(FALSE)
  identical(unname(tools::md5sum(candidate$fit_path)), receipt$fit_md5)
}

current_candidate_receipt <- function(candidate) {
  if (!is_current_candidate(candidate)) return(NULL)
  tryCatch(readRDS(candidate_receipt_path(candidate)), error = function(e) NULL)
}

read_current_candidate <- function(candidate) {
  if (!is_current_candidate(candidate)) return(NULL)
  tryCatch(readRDS(candidate$fit_path), error = function(e) NULL)
}
