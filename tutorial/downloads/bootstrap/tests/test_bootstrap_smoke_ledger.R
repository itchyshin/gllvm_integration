#!/usr/bin/env Rscript

# The bounded smoke/pilot verifier is evidence for the future campaign.  It
# must reject an attempt ledger that omits the engine identity, just as the
# full campaign aggregators do.  This test copies retained smoke receipts and
# exercises the public command-line verifier without fitting a model.

root <- normalizePath(getwd(), mustWork = TRUE)
rscript <- file.path(R.home("bin"), "Rscript")
driver <- file.path(root, "analysis", "21_bootstrap_uncertainty.R")
source_run <- file.path(root, "analysis", "results", "bootstrap", "smoke-20260908T063214.319591-42100")
if (!dir.exists(source_run)) stop("Retained smoke fixture is missing.", call. = FALSE)

copy_fixture <- function() {
  destination <- tempfile("bootstrap-smoke-ledger-")
  dir.create(destination)
  files <- list.files(source_run, full.names = TRUE, recursive = FALSE)
  if (!all(file.copy(files, destination))) stop("Could not copy smoke fixture.", call. = FALSE)
  # This fixture tests ledger validation, not historical source identity. Keep
  # its declared driver checksum aligned with the driver being exercised;
  # source drift itself has dedicated campaign-lock tests.
  manifest_path <- file.path(destination, "manifest.json")
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE)
  driver_hash <- system2("shasum", c("-a", "256", shQuote(driver)), stdout = TRUE)
  manifest$frozen$files_sha256[["21_bootstrap_uncertainty.R"]] <- sub("\\s+.*$", "", driver_hash)
  jsonlite::write_json(manifest, manifest_path, pretty = TRUE, auto_unbox = TRUE)
  destination
}

run_verify <- function(directory) {
  suppressWarnings(system2(rscript, c(shQuote(driver), "--verify", paste0("--run-dir=", shQuote(directory))),
    stdout = TRUE, stderr = TRUE))
}

good <- copy_fixture()
good_result <- run_verify(good)
stopifnot(is.null(attr(good_result, "status")), any(grepl("BOOTSTRAP_PIPELINE_PASS", good_result, fixed = TRUE)))

missing_engine <- copy_fixture()
missing_attempts <- utils::read.csv(file.path(missing_engine, "attempts.csv"), check.names = FALSE)
missing_attempts$engine[[1L]] <- "wrong_engine"
utils::write.csv(missing_attempts, file.path(missing_engine, "attempts.csv"), row.names = FALSE)
missing_result <- run_verify(missing_engine)
stopifnot(!is.null(attr(missing_result, "status")), any(grepl("engine", missing_result, ignore.case = TRUE)))

legacy_schema <- copy_fixture()
legacy_manifest <- jsonlite::read_json(file.path(legacy_schema, "manifest.json"), simplifyVector = TRUE)
legacy_manifest$schema_version <- 3L
jsonlite::write_json(legacy_manifest, file.path(legacy_schema, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
legacy_result <- run_verify(legacy_schema)
stopifnot(!is.null(attr(legacy_result, "status")), any(grepl("schema", legacy_result, ignore.case = TRUE)))

tampered_finite <- copy_fixture()
finite_attempts <- utils::read.csv(file.path(tampered_finite, "attempts.csv"), check.names = FALSE)
row <- which(finite_attempts$accepted)[[1L]]
finite_attempts$objective[[row]] <- NA_real_
utils::write.csv(finite_attempts, file.path(tampered_finite, "attempts.csv"), row.names = FALSE)
finite_result <- run_verify(tampered_finite)
stopifnot(!is.null(attr(finite_result, "status")), any(grepl("finite-status", finite_result, ignore.case = TRUE)))

tampered_helper_hash <- copy_fixture()
helper_manifest <- jsonlite::read_json(file.path(tampered_helper_hash, "manifest.json"), simplifyVector = TRUE)
helper_manifest$frozen$files_sha256[["bootstrap_helpers.R"]] <- strrep("0", 64L)
jsonlite::write_json(helper_manifest, file.path(tampered_helper_hash, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
helper_result <- run_verify(tampered_helper_hash)
stopifnot(!is.null(attr(helper_result, "status")), any(grepl("frozen source", helper_result, ignore.case = TRUE)))

tampered_raw_data_hash <- copy_fixture()
raw_data_manifest <- jsonlite::read_json(file.path(tampered_raw_data_hash, "manifest.json"), simplifyVector = TRUE)
raw_data_manifest$frozen$files_sha256[["knot_data.csv"]] <- strrep("0", 64L)
jsonlite::write_json(raw_data_manifest, file.path(tampered_raw_data_hash, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
raw_data_result <- run_verify(tampered_raw_data_hash)
stopifnot(!is.null(attr(raw_data_result, "status")), any(grepl("frozen source", raw_data_result, ignore.case = TRUE)))

tampered_manifest_count <- copy_fixture()
count_manifest <- jsonlite::read_json(file.path(tampered_manifest_count, "manifest.json"), simplifyVector = TRUE)
count_manifest$accepted_refits <- as.integer(count_manifest$accepted_refits) + 1L
jsonlite::write_json(count_manifest, file.path(tampered_manifest_count, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
count_result <- run_verify(tampered_manifest_count)
stopifnot(!is.null(attr(count_result, "status")), any(grepl("manifest counts", count_result, ignore.case = TRUE)))

tampered_forecast <- copy_fixture()
forecast <- utils::read.csv(file.path(tampered_forecast, "full_campaign_forecast.csv"), check.names = FALSE)
forecast$full_campaign_forecast_seconds[[1L]] <- forecast$full_campaign_forecast_seconds[[1L]] + 1
utils::write.csv(forecast, file.path(tampered_forecast, "full_campaign_forecast.csv"), row.names = FALSE)
forecast_result <- run_verify(tampered_forecast)
stopifnot(!is.null(attr(forecast_result, "status")), any(grepl("full-campaign forecast", forecast_result, ignore.case = TRUE)))

tampered_route <- copy_fixture()
route_attempts <- utils::read.csv(file.path(tampered_route, "attempts.csv"), check.names = FALSE)
route_attempts$route[[1L]] <- "undeclared_route"
utils::write.csv(route_attempts, file.path(tampered_route, "attempts.csv"), row.names = FALSE)
route_result <- run_verify(tampered_route)
stopifnot(!is.null(attr(route_result, "status")), any(grepl("undeclared refit route", route_result, ignore.case = TRUE)))

fixture_attempts <- utils::read.csv(file.path(source_run, "attempts.csv"), check.names = FALSE)
retry_rows <- fixture_attempts$route == "retry_BFGS_from_primary"
stopifnot(any(retry_rows), all(as.character(fixture_attempts$optimizer[retry_rows]) == "optim_BFGS"))

cat("BOOTSTRAP_SMOKE_LEDGER_PASS\n")
