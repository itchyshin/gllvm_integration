# Run from the repository root after Rscript analysis/run_all.R.
# These are descriptive marginal residual checks, not independent-normality tests.

resolve_diagnostic_inputs <- function(acceptance, covariance, cache_dir,
                                      expected_datasets = c("red_knots", "dogs", "charr"),
                                      engine = "glmmTMB", expected_run_id = NULL) {
  required_acceptance <- c("dataset", "engine", "accepted", "selected_attempt",
                           "run_id", "fit_md5")
  required_covariance <- c("dataset", "engine", "selected_attempt", "run_id", "fit_md5")
  if (!all(required_acceptance %in% names(acceptance))) {
    stop("acceptance receipt is missing required columns", call. = FALSE)
  }
  if (!all(required_covariance %in% names(covariance))) {
    stop("covariance receipt is missing required columns", call. = FALSE)
  }

  resolved <- lapply(expected_datasets, function(dataset) {
    accepted_row <- acceptance[
      acceptance$dataset == dataset & acceptance$engine == engine,
      , drop = FALSE
    ]
    if (nrow(accepted_row) == 0L) {
      stop(sprintf("missing acceptance receipt for %s/%s", dataset, engine), call. = FALSE)
    }
    if (nrow(accepted_row) != 1L) {
      stop(sprintf("duplicate acceptance receipts for %s/%s", dataset, engine), call. = FALSE)
    }
    if (!isTRUE(accepted_row$accepted[[1L]])) {
      stop(sprintf("unaccepted diagnostic fit for %s/%s", dataset, engine), call. = FALSE)
    }

    selected_attempt <- as.character(accepted_row$selected_attempt[[1L]])
    if (is.na(selected_attempt) || !nzchar(selected_attempt)) {
      stop(sprintf("missing selected_attempt for %s/%s", dataset, engine), call. = FALSE)
    }
    finalized_run_id <- as.character(accepted_row$run_id[[1L]])
    finalized_fit_md5 <- as.character(accepted_row$fit_md5[[1L]])
    if (is.na(finalized_run_id) || !nzchar(finalized_run_id) ||
        is.na(finalized_fit_md5) || !nzchar(finalized_fit_md5)) {
      stop(sprintf("missing finalized fit provenance for %s/%s", dataset, engine), call. = FALSE)
    }
    if (!is.null(expected_run_id) && !identical(finalized_run_id, expected_run_id)) {
      stop(sprintf("finalized run_id mismatch for %s/%s", dataset, engine), call. = FALSE)
    }
    covariance_rows <- covariance[
      covariance$dataset == dataset & covariance$engine == engine,
      , drop = FALSE
    ]
    covariance_attempts <- unique(as.character(covariance_rows$selected_attempt))
    covariance_run_ids <- unique(as.character(covariance_rows$run_id))
    covariance_fit_md5 <- unique(as.character(covariance_rows$fit_md5))
    if (nrow(covariance_rows) == 0L) {
      stop(sprintf("missing covariance receipt for %s/%s", dataset, engine), call. = FALSE)
    }
    if (length(covariance_attempts) != 1L || is.na(covariance_attempts[[1L]]) ||
        !identical(covariance_attempts[[1L]], selected_attempt)) {
      stop(sprintf("selected_attempt mismatch in covariance receipt for %s/%s", dataset, engine),
           call. = FALSE)
    }
    if (length(covariance_run_ids) != 1L || is.na(covariance_run_ids[[1L]]) ||
        !identical(covariance_run_ids[[1L]], finalized_run_id)) {
      stop(sprintf("run_id mismatch in covariance receipt for %s/%s", dataset, engine),
           call. = FALSE)
    }
    if (length(covariance_fit_md5) != 1L || is.na(covariance_fit_md5[[1L]]) ||
        !identical(covariance_fit_md5[[1L]], finalized_fit_md5)) {
      stop(sprintf("fit hash mismatch in covariance receipt for %s/%s", dataset, engine),
           call. = FALSE)
    }

    cache_path <- file.path(cache_dir, paste0(dataset, "_", selected_attempt, ".rds"))
    if (!file.exists(cache_path)) {
      stop(sprintf("missing selected fit cache for %s/%s: %s", dataset, engine, cache_path),
           call. = FALSE)
    }
    if (!identical(unname(tools::md5sum(cache_path)), finalized_fit_md5)) {
      stop(sprintf("fit hash mismatch for current cache for %s/%s", dataset, engine),
           call. = FALSE)
    }
    data.frame(
      dataset = dataset,
      selected_attempt = selected_attempt,
      run_id = finalized_run_id,
      fit_md5 = finalized_fit_md5,
      cache_path = cache_path,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, resolved)
}

make_marginal_diagnostics <- function(root = ".") {
  root <- normalizePath(root, mustWork = TRUE)
  source(file.path(root, "analysis", "fit_provenance.R"), local = environment())
  run_id <- current_run_id(root)
  if (is.null(run_id)) stop("No valid current analysis run receipt.", call. = FALSE)
  suppressPackageStartupMessages({
    library(glmmTMB)
    library(ggplot2)
  })
  results_dir <- file.path(root, "analysis", "results")
  acceptance <- read.csv(file.path(results_dir, "acceptance.csv"))
  covs <- read.csv(file.path(results_dir, "covariance.csv"))
  inputs <- resolve_diagnostic_inputs(
    acceptance,
    covs,
    file.path(root, "analysis", "cache"),
    expected_run_id = run_id
  )

  rows <- lapply(seq_len(nrow(inputs)), function(i) {
    dataset <- inputs$dataset[[i]]
    selected_attempt <- inputs$selected_attempt[[i]]
    candidate <- candidate_reference(root, dataset, selected_attempt)
    fit <- read_current_candidate(candidate)
    receipt <- current_candidate_receipt(candidate)
    if (is.null(fit) || is.null(receipt) ||
        !identical(receipt$run_id, inputs$run_id[[i]]) ||
        !identical(receipt$fit_md5, inputs$fit_md5[[i]])) {
      stop(sprintf("current successful fit receipt mismatch for %s/glmmTMB", dataset),
           call. = FALSE)
    }
    if (!inherits(fit, "glmmTMB")) fit <- fit$fit
    d <- fit$frame
    fitted_mean <- predict(fit, newdata = d, re.form = NA, type = "response")
    z <- covs[
      covs$dataset == dataset & covs$engine == "glmmTMB" &
        covs$selected_attempt == selected_attempt & covs$part == "total" &
        covs$trait_row == covs$trait_col,
      , drop = FALSE
    ]
    variance <- tapply(z$estimate, sub("^trait", "", z$trait_row), sum)
    data.frame(
      dataset = dataset,
      trait = sub("^score_", "", as.character(d$trait)),
      fitted_mean = fitted_mean,
      residual = (d$value - fitted_mean) / sqrt(variance[as.character(d$trait)])
    )
  })
  diagnostic <- do.call(rbind, rows)
  stopifnot(all(is.finite(diagnostic$residual)))
  write.csv(diagnostic, file.path(results_dir, "marginal_residuals.csv"), row.names = FALSE)

  p <- ggplot(diagnostic, aes(fitted_mean, residual)) + geom_point(alpha = .18, size = .7) +
    geom_hline(yintercept = 0, colour = "#b34a36") +
    facet_wrap(vars(dataset, trait), scales = "free_x", ncol = 3) +
    labs(x = "Fitted mean from fixed effects", y = "Marginal residual / fitted total SD") +
    theme_minimal(base_size = 10)
  ggsave(file.path(root, "tutorial", "figures", "marginal-residuals.png"), p,
         width = 10, height = 10, dpi = 140)

  p <- ggplot(diagnostic, aes(sample = residual)) + stat_qq(alpha = .2, size = .7) +
    stat_qq_line(colour = "#b34a36") + facet_wrap(vars(dataset, trait), ncol = 3) +
    labs(x = "Standard-normal theoretical quantile", y = "Marginal residual quantile") +
    theme_minimal(base_size = 10)
  ggsave(file.path(root, "tutorial", "figures", "marginal-qq.png"), p,
         width = 10, height = 10, dpi = 140)
  invisible(diagnostic)
}

if (sys.nframe() == 0L) make_marginal_diagnostics()
