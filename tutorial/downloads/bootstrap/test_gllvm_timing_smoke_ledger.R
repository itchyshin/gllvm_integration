#!/usr/bin/env Rscript

# Exercise the retained timing receipt without refitting a model.  A timing
# result may be used for resource planning only if it keeps its engine and
# numerical-health evidence, while honestly retaining structural checks as
# not evaluated.

root <- normalizePath(getwd(), mustWork = TRUE)
rscript <- file.path(R.home("bin"), "Rscript")
driver <- file.path(root, "analysis", "22_gllvm_refit_timing_smoke.R")
source_run <- file.path(root, "analysis", "results", "bootstrap", "gllvm_timing_smoke-20260908T064527.700833-63323")
if (!dir.exists(source_run)) stop("Retained gllvmTMB timing fixture is missing.", call. = FALSE)

copy_fixture <- function() {
  destination <- tempfile("gllvm-timing-ledger-")
  dir.create(destination)
  files <- list.files(source_run, full.names = TRUE, recursive = FALSE)
  if (!all(file.copy(files, destination))) stop("Could not copy timing fixture.", call. = FALSE)
  destination
}
run_verify <- function(directory) {
  suppressWarnings(system2(rscript, c(shQuote(driver), "--verify", paste0("--run-dir=", shQuote(directory))), stdout = TRUE, stderr = TRUE))
}

good <- copy_fixture()
good_result <- run_verify(good)
stopifnot(is.null(attr(good_result, "status")), any(grepl("GLLVM_TIMING_RECEIPT_PASS", good_result, fixed = TRUE)))

wrong_engine <- copy_fixture()
engine_attempts <- utils::read.csv(file.path(wrong_engine, "attempts.csv"), check.names = FALSE)
engine_attempts$engine[[1L]] <- "wrong_engine"
utils::write.csv(engine_attempts, file.path(wrong_engine, "attempts.csv"), row.names = FALSE)
engine_result <- run_verify(wrong_engine)
stopifnot(!is.null(attr(engine_result, "status")), any(grepl("engine", engine_result, ignore.case = TRUE)))

claimed_matrix_check <- copy_fixture()
matrix_attempts <- utils::read.csv(file.path(claimed_matrix_check, "attempts.csv"), check.names = FALSE)
matrix_attempts$matrix_checks_pass <- FALSE
utils::write.csv(matrix_attempts, file.path(claimed_matrix_check, "attempts.csv"), row.names = FALSE)
matrix_result <- run_verify(claimed_matrix_check)
stopifnot(!is.null(attr(matrix_result, "status")), any(grepl("structural", matrix_result, ignore.case = TRUE)))

wrong_source <- copy_fixture()
source_manifest <- jsonlite::read_json(file.path(wrong_source, "manifest.json"), simplifyVector = TRUE)
source_manifest$frozen$files_sha256[["22_gllvm_refit_timing_smoke.R"]] <- strrep("0", 64L)
jsonlite::write_json(source_manifest, file.path(wrong_source, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
source_result <- run_verify(wrong_source)
stopifnot(!is.null(attr(source_result, "status")), any(grepl("frozen source", source_result, ignore.case = TRUE)))

wrong_helper <- copy_fixture()
helper_manifest <- jsonlite::read_json(file.path(wrong_helper, "manifest.json"), simplifyVector = TRUE)
helper_manifest$frozen$files_sha256[["bootstrap_helpers.R"]] <- strrep("0", 64L)
jsonlite::write_json(helper_manifest, file.path(wrong_helper, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
helper_result <- run_verify(wrong_helper)
stopifnot(!is.null(attr(helper_result, "status")), any(grepl("frozen source", helper_result, ignore.case = TRUE)))

wrong_raw_data <- copy_fixture()
raw_data_manifest <- jsonlite::read_json(file.path(wrong_raw_data, "manifest.json"), simplifyVector = TRUE)
raw_data_manifest$frozen$files_sha256[["knot_data.csv"]] <- strrep("0", 64L)
jsonlite::write_json(raw_data_manifest, file.path(wrong_raw_data, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
raw_data_result <- run_verify(wrong_raw_data)
stopifnot(!is.null(attr(raw_data_result, "status")), any(grepl("frozen source", raw_data_result, ignore.case = TRUE)))

wrong_forecast <- copy_fixture()
forecast <- utils::read.csv(file.path(wrong_forecast, "forecast_100_refits.csv"), check.names = FALSE)
forecast$forecast_100_refits_seconds <- 0.001
utils::write.csv(forecast, file.path(wrong_forecast, "forecast_100_refits.csv"), row.names = FALSE)
forecast_result <- run_verify(wrong_forecast)
stopifnot(!is.null(attr(forecast_result, "status")), any(grepl("forecast", forecast_result, ignore.case = TRUE)))

wrong_counts <- copy_fixture()
count_manifest <- jsonlite::read_json(file.path(wrong_counts, "manifest.json"), simplifyVector = TRUE)
count_manifest$attempted <- as.integer(count_manifest$attempted) + 1L
jsonlite::write_json(count_manifest, file.path(wrong_counts, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
count_result <- run_verify(wrong_counts)
stopifnot(!is.null(attr(count_result, "status")), any(grepl("count", count_result, ignore.case = TRUE)))

wrong_seeds <- copy_fixture()
seed_table <- utils::read.csv(file.path(wrong_seeds, "frozen_dataset_replicate_seeds.csv"), check.names = FALSE)
seed_table$seed[[1L]] <- paste(rep(1L, 7L), collapse = ";")
utils::write.csv(seed_table, file.path(wrong_seeds, "frozen_dataset_replicate_seeds.csv"), row.names = FALSE)
seed_result <- run_verify(wrong_seeds)
stopifnot(!is.null(attr(seed_result, "status")), any(grepl("seed", seed_result, ignore.case = TRUE)))

no_fit_result <- suppressWarnings(system2(rscript,
  c(shQuote(driver), paste0("--run-dir=", shQuote(file.path(tempdir(), "must-not-fit")))), stdout = TRUE, stderr = TRUE))
stopifnot(!is.null(attr(no_fit_result, "status")), any(grepl("Use no arguments", no_fit_result, fixed = TRUE)))

cat("GLLVM_TIMING_LEDGER_TEST_PASS\n")
