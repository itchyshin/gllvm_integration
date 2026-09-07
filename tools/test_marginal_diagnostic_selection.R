#!/usr/bin/env Rscript

script <- file.path("tutorial", "make-marginal-diagnostics.R")
expressions <- parse(script)
is_resolver <- vapply(expressions, function(x) {
  is.call(x) && identical(x[[1L]], as.name("<-")) &&
    identical(x[[2L]], as.name("resolve_diagnostic_inputs"))
}, logical(1L))
stopifnot("expected one pure diagnostic-input resolver" = sum(is_resolver) == 1L)

test_env <- new.env(parent = baseenv())
eval(expressions[[which(is_resolver)]], envir = test_env)

test_dir <- tempfile("marginal-diagnostic-selection-")
dir.create(test_dir)
on.exit(unlink(test_dir, recursive = TRUE), add = TRUE)

acceptance <- data.frame(
  dataset = c("red_knots", "dogs", "charr"),
  engine = "glmmTMB",
  accepted = TRUE,
  selected_attempt = c("glmmTMB_ml", "glmmTMB_W_dispersion_BFGS", "glmmTMB_W_dispersion"),
  run_id = "finalized-run",
  fit_md5 = NA_character_,
  stringsAsFactors = FALSE
)
covariance <- data.frame(
  dataset = acceptance$dataset,
  engine = "glmmTMB",
  selected_attempt = acceptance$selected_attempt,
  run_id = "finalized-run",
  fit_md5 = NA_character_,
  tier = "W",
  part = "total",
  trait_row = "traitx",
  trait_col = "traitx",
  estimate = 1,
  stringsAsFactors = FALSE
)
for (i in seq_len(nrow(acceptance))) {
  saveRDS(list(marker = acceptance$dataset[[i]]), file.path(
    test_dir, paste0(acceptance$dataset[[i]], "_", acceptance$selected_attempt[[i]], ".rds")
  ))
  acceptance$fit_md5[[i]] <- unname(tools::md5sum(file.path(
    test_dir, paste0(acceptance$dataset[[i]], "_", acceptance$selected_attempt[[i]], ".rds")
  )))
}
covariance$fit_md5 <- acceptance$fit_md5

resolved <- test_env$resolve_diagnostic_inputs(acceptance, covariance, test_dir)
stopifnot(
  identical(resolved$dataset, acceptance$dataset),
  identical(basename(resolved$cache_path), paste0(acceptance$dataset, "_", acceptance$selected_attempt, ".rds"))
)

mismatched <- covariance
mismatched$selected_attempt[mismatched$dataset == "charr"] <- "glmmTMB_W_dispersion_BFGS"
error <- tryCatch(
  test_env$resolve_diagnostic_inputs(acceptance, mismatched, test_dir),
  error = conditionMessage
)
stopifnot(
  "mismatched covariance receipt must be rejected" = is.character(error),
  "error identifies selected-attempt mismatch" = grepl("selected_attempt mismatch.*charr", error)
)

charr_path <- resolved$cache_path[resolved$dataset == "charr"]
saveRDS(list(marker = "replacement from a later failed run"), charr_path)
error <- tryCatch(
  test_env$resolve_diagnostic_inputs(acceptance, covariance, test_dir),
  error = conditionMessage
)
stopifnot(
  "same-name replaced fit must be rejected against old finalized tables" = is.character(error),
  "error identifies finalized fit hash mismatch" = grepl("fit hash mismatch.*charr", error)
)

# A missing or unreadable run receipt must fail before reading result tables,
# loading fit objects or writing any figure, even if old coherent artifacts exist.
full_env <- new.env(parent = globalenv())
source(script, local = full_env)
fixture_root <- file.path(test_dir, "missing-run")
dir.create(file.path(fixture_root, "analysis", "cache"), recursive = TRUE)
invisible(file.copy("analysis/fit_provenance.R", file.path(fixture_root, "analysis")))
for (state in c("missing", "corrupt")) {
  if (state == "corrupt") writeLines("not an RDS receipt",
    file.path(fixture_root, "analysis", "cache", "current_run.rds"))
  error <- tryCatch(full_env$make_marginal_diagnostics(fixture_root), error = conditionMessage)
  stopifnot(is.character(error), grepl("No valid current analysis run receipt", error))
}

cat("Diagnostic selected-attempt, fit-hash and missing/corrupt-run regressions passed.\n")
