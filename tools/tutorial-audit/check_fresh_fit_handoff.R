# Run in a clean R session after preparing and fitting both examples.
# Add --bootstrap-dogs or --bootstrap-charr for a one-refit compatibility test.
source("tutorial/downloads/charr/read-fresh-fit.R")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(all(args %in% c("--bootstrap-dogs", "--bootstrap-charr")))

charr <- read_teaching_fit("charr", engine = "glmmTMB")
dog <- read_teaching_fit("dogs", engine = "gllvmTMB")
dog_glmm <- read_teaching_fit("dogs", engine = "glmmTMB")
stopifnot(isTRUE(charr$diagnostics$numerical_checks_pass),
          isTRUE(dog$diagnostics$passes_teaching_screen),
          isTRUE(dog_glmm$diagnostics$passes_teaching_screen[
            dog_glmm$diagnostics$fit == "gllvmTMB-mapped start"]))

correlations <- function(matrices, pair) {
  c(between = stats::cov2cor(matrices$B_total)[pair[1L], pair[2L]],
    within = stats::cov2cor(matrices$W_total)[pair[1L], pair[2L]])
}
charr_pair <- c("Dtot", "Exit.time")
dog_pair <- c("score_dog_directed_fear", "score_touch_sensitivity")
for (example in list(
  list(fit = charr, pair = charr_pair, column = "distance_exit_correlation"),
  list(fit = dog, pair = dog_pair, column = "fear_touch_correlation"),
  list(fit = dog_glmm, pair = dog_pair, column = "fear_touch_correlation")
)) {
  points <- correlations(example$fit$matrices, example$pair)
  stopifnot(identical(unname(points), example$fit$point_results[[example$column]]))
  print(points)
}

charr_draws <- read.csv(gzfile(
  "tutorial/downloads/bootstrap/main-examples/charr-target-draws.csv.gz"
))
contrast <- subset(charr_draws, quantity == "correlation_contrast" &
  level == "between_minus_within" & trait_1 == "Distance" & trait_2 == "Exit time")
stopifnot(nrow(contrast) == 1066L,
          identical(unname(round(quantile(contrast$value, c(0.025, 0.975)), 3)),
                    c(-0.342, -0.140)))
cat("PASS: reopened current Charr and Dogs point fits and replayed the archived Charr interval.\n")

check_rejections <- function() {
  scratch <- tempfile("fit-handoff-")
  dir.create(scratch)
  root <- getwd()
  on.exit({setwd(root); unlink(scratch, recursive = TRUE)}, add = TRUE)
  stopifnot(file.symlink(file.path(root, "tutorial"), file.path(scratch, "tutorial")))
  setwd(scratch)
  spec <- teaching_fit_spec("charr", "glmmTMB")
  run_id <- readRDS(file.path(root, spec$current_path))
  paths <- teaching_fit_run_paths(spec, run_id)
  files <- c(spec$current_path, spec$prepared_path, paths$fit, paths$receipt)
  for (file in files) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    stopifnot(file.copy(file.path(root, file), file))
  }
  initial_receipt <- readRDS(paths$receipt)
  stopifnot(identical(read_teaching_fit("charr", "glmmTMB")$run_id, run_id))

  reject <- function(message) {
    error <- tryCatch(read_teaching_fit("charr", "glmmTMB"), error = identity)
    stopifnot(inherits(error, "error"),
              grepl(message, conditionMessage(error), fixed = TRUE))
    cat("PASS: rejected", message, "\n")
  }

  begin_teaching_fit(spec)
  reject("running or was interrupted")
  write_teaching_rds(run_id, spec$current_path)

  receipt <- initial_receipt
  receipt$status <- "failed"
  write_teaching_rds(receipt, paths$receipt)
  reject("did not pass its checks")

  for (field in c("model", "ranks", "engine", "source_sha256", "builds")) {
    receipt <- initial_receipt
    receipt$inputs[[field]] <- "different"
    write_teaching_rds(receipt, paths$receipt)
    reject("model, prepared data, source files or package builds differ")
  }
  write_teaching_rds(initial_receipt, paths$receipt)

  prepared <- readRDS(spec$prepared_path)
  prepared$long$value[1L] <- prepared$long$value[1L] + 0.01
  write_teaching_rds(prepared, spec$prepared_path)
  reject("model, prepared data, source files or package builds differ")
  stopifnot(file.copy(file.path(root, spec$prepared_path), spec$prepared_path, overwrite = TRUE))

  # Even a valid RDS from a different run cannot stand in for the checked one.
  replacement <- readRDS(paths$fit)
  replacement$run_id <- "a-different-run"
  write_teaching_rds(replacement, paths$fit)
  reject("saved RDS differs from the checked fit")
}
check_rejections()

check_bootstrap_transfer <- function(example, saved, pair) {
  stopifnot(packageVersion("gllvmTMB") == "0.9.1")
  fit <- saved$fit
  expected <- stats::setNames(lapply(c("unit", "unit_obs"), function(level) {
    gllvmTMB::extract_Sigma(fit, level = level, part = "total", link_residual = "none")$Sigma
  }), c("Sigma_B", "Sigma_W"))
  boot <- suppressWarnings(gllvmTMB::bootstrap_Sigma(
    fit, n_boot = 1L, level = c("unit", "unit_obs"),
    what = c("Sigma", "ICC", "communality"), conf = 0.95,
    link_residual = "none", seed = 20260908L, n_cores = 1L,
    progress = FALSE, keep_draws = TRUE
  ))
  stopifnot(boot$n_boot == 1L, boot$n_failed == 0L)
  for (key in names(expected)) {
    stopifnot(identical(boot$point_est[[key]], expected[[key]]),
              all(is.finite(boot$draws[[1L]][[key]][pair, pair])))
  }
  picked <- lapply(expected, function(x) stats::cov2cor(x)[pair[1L], pair[2L]])
  print(unlist(picked))
  cat("PASS:", example, "saved fit supplied one paired refit in a fresh R process.\n")
}
if ("--bootstrap-dogs" %in% args) check_bootstrap_transfer("Dogs", dog, dog_pair)
if ("--bootstrap-charr" %in% args) {
  check_bootstrap_transfer("Charr", read_teaching_fit("charr", "gllvmTMB"), charr_pair)
}
