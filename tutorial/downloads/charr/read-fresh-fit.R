# Run from the root of the reproduction download.
# Only completed, screened fits from these two teaching scripts can be opened.

teaching_fit_spec <- function(example, engine) {
  example <- match.arg(example, c("charr", "dogs"))
  engine <- match.arg(engine, c("glmmTMB", "gllvmTMB"))
  directory <- "analysis/cache/tutorial-data"
  is_charr <- example == "charr"
  prefix <- paste(if (is_charr) "charr" else "dogs-main-ten", engine, sep = "-")
  fit_file <- paste0(prefix, if (example == "dogs" && engine == "glmmTMB") {
    "-fits.rds"
  } else {
    "-fit.rds"
  })
  list(
    example = example,
    engine = engine,
    model = if (is_charr) "nine-trait Gaussian intercepts" else "ten-trait Gaussian year trends",
    ranks = if (is_charr) c(between = 2L, within = 2L) else c(between = 3L, within = 3L),
    prepared_path = file.path(directory, if (is_charr) {
      "charr-nine-intercept.rds"
    } else {
      "dogs-ten-year-adjusted.rds"
    }),
    source_path = if (is_charr) {
      "tutorial/data/arctic-charr-original.xlsx"
    } else {
      "tutorial/data/dogs-modified.csv"
    },
    scripts = c(
      "tutorial/downloads/charr/read-fresh-fit.R",
      paste0("tutorial/data/prepare-", example, ".R"),
      if (is_charr) "tutorial/downloads/charr/fit-charr.R" else
        c("tutorial/downloads/dogs-main-ten/fit-dogs-main-ten.R",
          "tutorial/downloads/dogs-main-ten/fit-helpers.R")
    ),
    packages = if (is_charr) c(engine, "TMB", "Matrix") else
      c("glmmTMB", "gllvmTMB", "TMB", "Matrix"),
    fit_file = fit_file,
    current_path = file.path(directory, paste0(prefix, "-current-run.rds"))
  )
}

fit_file_sha256 <- function(path) {
  if (!file.exists(path)) stop("Missing file: ", path, call. = FALSE)
  digest::digest(file = path, algo = "sha256")
}

fit_package_build <- function(package) {
  namespace <- loadNamespace(package)
  package_dir <- getNamespaceInfo(namespace, "path")
  files <- file.path(package_dir, c("DESCRIPTION", paste0("R/", package, c(".rdb", ".rdx"))))
  dll <- getLoadedDLLs()[[package]]
  if (!is.null(dll)) files <- c(files, dll[["path"]])
  list(version = as.character(getNamespaceVersion(namespace)),
       sha256 = stats::setNames(vapply(files, fit_file_sha256, character(1)), basename(files)))
}

teaching_fit_inputs <- function(spec) {
  list(
    example = spec$example,
    engine = spec$engine,
    model = spec$model,
    ranks = spec$ranks,
    prepared_sha256 = fit_file_sha256(spec$prepared_path),
    source_sha256 = fit_file_sha256(spec$source_path),
    scripts = vapply(spec$scripts, fit_file_sha256, character(1)),
    R = as.character(getRversion()),
    platform = R.version$platform,
    builds = stats::setNames(lapply(spec$packages, fit_package_build), spec$packages)
  )
}

read_teaching_preparation <- function(spec, inputs) {
  prepared <- readRDS(spec$prepared_path)
  if (!identical(prepared$source_sha256, inputs$source_sha256) ||
      !identical(prepared$traits, levels(prepared$long$trait)) ||
      !identical(fit_file_sha256(spec$prepared_path), inputs$prepared_sha256)) {
    stop("Prepared data do not match this download. Rerun the preparation script.",
         call. = FALSE)
  }
  prepared
}

write_teaching_rds <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temp <- tempfile(".teaching-fit-", tmpdir = dirname(path))
  on.exit(unlink(temp), add = TRUE)
  saveRDS(object, temp, version = 3)
  if (!file.rename(temp, path)) stop("Could not replace ", path, call. = FALSE)
}

begin_teaching_fit <- function(spec) {
  run_id <- basename(tempfile("teaching-fit-"))
  write_teaching_rds(run_id, spec$current_path)
  run_id
}

teaching_fit_run_paths <- function(spec, run_id) {
  stopifnot(is.character(run_id), length(run_id) == 1L,
            grepl("^teaching-fit-[a-f0-9]+$", run_id))
  directory <- file.path(dirname(spec$current_path), "fresh", run_id)
  list(fit = file.path(directory, spec$fit_file),
       receipt = file.path(directory, "receipt.rds"))
}

finish_teaching_fit <- function(spec, run_id, inputs, payload, passed) {
  if (!identical(inputs, teaching_fit_inputs(spec))) {
    stop("The inputs or R package builds changed during fitting. Rerun the fitting script.",
         call. = FALSE)
  }
  paths <- teaching_fit_run_paths(spec, run_id)
  payload$run_id <- run_id
  write_teaching_rds(payload, paths$fit)
  result <- list(status = if (isTRUE(passed)) "passed" else "failed",
                 run_id = run_id, inputs = inputs, traits = payload$traits,
                 fit_sha256 = fit_file_sha256(paths$fit))
  # Publish only this run's receipt. A later start can never be overwritten
  # by an earlier run that happens to finish after it.
  write_teaching_rds(result, paths$receipt)
}

teaching_model_matches <- function(fit, prepared, spec) {
  if (!inherits(fit, spec$engine)) return(FALSE)
  fixed <- if (spec$example == "charr") value ~ 0 + trait else
    value ~ 0 + trait + trait:year_c
  fields <- c("value", "trait", "individual", "occasion",
              if (spec$example == "dogs") "year_c")
  if (spec$engine == "gllvmTMB") {
    return(identical(fit$formula[[3L]], fixed[[3L]]) &&
      identical(as.integer(c(fit$d_B, fit$d_W)), unname(spec$ranks)) &&
      identical(fit$family$family, "gaussian") && identical(fit$REML, FALSE) &&
      identical(fit$unit_col, "individual") && identical(fit$unit_obs_col, "occasion") &&
      isTRUE(fit$use$rr_B) && isTRUE(fit$use$rr_W) &&
      isTRUE(fit$use$diag_B) && isTRUE(fit$use$diag_W) &&
      identical(fit$data[fields], prepared$long[fields]))
  }
  ranks <- unname(spec$ranks)
  traits <- length(prepared$traits)
  theta <- ranks * traits - ranks * (ranks - 1L) / 2
  blocks <- fit$modelInfo$reStruc$condReStruc
  identical(names(blocks), c("0 + trait | individual", "0 + trait | individual",
                             "0 + trait | occasion")) &&
    identical(unname(vapply(blocks, function(block) names(block$blockCode), "")),
              c("rr", "diag", "rr")) &&
    identical(unname(vapply(blocks, function(block) block$blockNumTheta, 0)),
              c(theta[1L], traits, theta[2L])) &&
    identical(stats::formula(fit, fixed.only = TRUE)[[3L]], fixed[[3L]]) &&
    identical(stats::formula(fit, component = "disp")[[2L]], quote(0 + trait)) &&
    identical(stats::family(fit)$family, "gaussian") &&
    identical(fit$modelInfo$REML, FALSE) &&
    all(vapply(fields, function(field) {
      identical(unname(fit$frame[[field]]), unname(prepared$long[[field]]))
    }, logical(1)))
}

read_teaching_fit <- function(example, engine = c("gllvmTMB", "glmmTMB")) {
  spec <- teaching_fit_spec(example, match.arg(engine))
  rerun <- "Run the fitting command for this example and engine from the current download."
  if (!file.exists(spec$current_path)) stop("No fresh fit receipt. ", rerun, call. = FALSE)
  run_id <- readRDS(spec$current_path)
  paths <- teaching_fit_run_paths(spec, run_id)
  if (!file.exists(paths$receipt)) {
    stop("The latest fit is running or was interrupted. ", rerun, call. = FALSE)
  }
  receipt <- readRDS(paths$receipt)
  if (!identical(receipt$status, "passed") || !identical(receipt$run_id, run_id)) {
    stop("The last fit was interrupted or did not pass its checks. ", rerun, call. = FALSE)
  }
  inputs <- teaching_fit_inputs(spec)
  if (!identical(receipt$inputs, inputs)) {
    stop("The fit's model, prepared data, source files or package builds differ. ",
         rerun, call. = FALSE)
  }
  if (!identical(receipt$fit_sha256, fit_file_sha256(paths$fit))) {
    stop("The saved RDS differs from the checked fit. ", rerun, call. = FALSE)
  }
  result <- readRDS(paths$fit)
  prepared <- read_teaching_preparation(spec, inputs)
  if (!identical(result$run_id, receipt$run_id) ||
      !identical(result$traits, receipt$traits) ||
      !identical(result$traits, prepared$traits) ||
      !teaching_model_matches(result$fit, prepared, spec) ||
      !identical(receipt$fit_sha256, fit_file_sha256(paths$fit)) ||
      !identical(receipt, readRDS(paths$receipt)) ||
      !identical(run_id, readRDS(spec$current_path))) {
    stop("The saved fit or receipt changed. ", rerun, call. = FALSE)
  }
  result$prepared <- prepared
  result
}
