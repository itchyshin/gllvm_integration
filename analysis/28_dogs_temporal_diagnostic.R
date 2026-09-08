#!/usr/bin/env Rscript

# Descriptive temporal screen for the selected dog point fit.  This does not
# fit a temporal model or test temporal independence.  It aggregates the
# retained B-conditional, W-unsubtracted deviations by assessment year and
# records adjacent-year correlations so readers can decide whether a dedicated
# temporal sensitivity analysis is warranted.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
suppressPackageStartupMessages({
  library(glmmTMB)
  library(ggplot2)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L || length(args) == 1L && !args %in% c("--write", "--verify")) {
  stop("Use --write (the default) or --verify.", call. = FALSE)
}
mode <- if (length(args)) args[[1L]] else "--write"

results_dir <- file.path(root, "analysis", "results")
output_paths <- list(
  by_year = file.path(results_dir, "dogs_temporal_residual_by_year.csv"),
  lag_one = file.path(results_dir, "dogs_temporal_residual_lag1.csv"),
  manifest = file.path(results_dir, "dogs_temporal_diagnostic_manifest.json"),
  png = file.path(results_dir, "dogs_temporal_residual_by_year.png"),
  pdf = file.path(results_dir, "dogs_temporal_residual_by_year.pdf")
)

traits <- c(
  "score_trainability", "score_chasing", "score_excitability",
  "score_attachment_attention_seeking"
)
trait_labels <- c(
  score_trainability = "trainability",
  score_chasing = "chasing",
  score_excitability = "excitability",
  score_attachment_attention_seeking = "attachment and attention seeking"
)

current_dog_receipt <- function() {
  acceptance_path <- file.path(results_dir, "acceptance.csv")
  if (!file.exists(acceptance_path)) {
    stop("Missing acceptance.csv; rerun analysis/run_all.R before this diagnostic.", call. = FALSE)
  }
  acceptance <- utils::read.csv(acceptance_path, check.names = FALSE)
  selected <- acceptance[
    acceptance$dataset == "dogs" & acceptance$engine == "glmmTMB", , drop = FALSE
  ]
  if (nrow(selected) != 1L || !isTRUE(selected$accepted[[1L]])) {
    stop("The selected dog glmmTMB point fit is not uniquely accepted.", call. = FALSE)
  }
  run_id <- current_run_id(root)
  if (is.null(run_id) || !identical(as.character(selected$run_id[[1L]]), run_id)) {
    stop("The selected dog fit does not belong to the current analysis run.", call. = FALSE)
  }
  selected
}

load_selected_dog_fit <- function(selected) {
  candidate <- candidate_reference(root, "dogs", as.character(selected$selected_attempt[[1L]]))
  receipt <- current_candidate_receipt(candidate)
  fit <- read_current_candidate(candidate)
  if (is.null(receipt) || is.null(fit) ||
      !identical(receipt$run_id, as.character(selected$run_id[[1L]])) ||
      !identical(receipt$fit_md5, as.character(selected$fit_md5[[1L]]))) {
    stop("Current dog fit provenance does not match acceptance.csv.", call. = FALSE)
  }
  if (is.list(fit) && !inherits(fit, "glmmTMB") && "fit" %in% names(fit)) fit <- fit$fit
  if (!inherits(fit, "glmmTMB")) stop("Selected dog object is not a glmmTMB fit.", call. = FALSE)
  list(fit = fit, receipt = receipt)
}

conditional_residuals <- function(fit) {
  frame <- fit$frame
  required <- c("value", "trait", "individual", "year_in_study")
  if (!all(required %in% names(frame))) {
    stop("Selected dog fit frame lacks the declared temporal fields.", call. = FALSE)
  }
  b_raw <- as.matrix(ranef(fit)$cond$individual)
  expected_columns <- paste0("trait", traits)
  if (!all(expected_columns %in% colnames(b_raw))) {
    stop("Selected dog random effects do not contain all declared trait effects.", call. = FALSE)
  }
  b_total <- do.call(cbind, lapply(expected_columns, function(column) {
    rowSums(b_raw[, colnames(b_raw) == column, drop = FALSE])
  }))
  rownames(b_total) <- rownames(b_raw)
  colnames(b_total) <- traits
  row_index <- match(as.character(frame$individual), rownames(b_total))
  column_index <- match(as.character(frame$trait), colnames(b_total))
  if (anyNA(row_index) || anyNA(column_index)) {
    stop("Could not match a dog observation to its declared between-dog effect.", call. = FALSE)
  }
  fixed_mean <- as.numeric(stats::model.matrix(fit, component = "cond") %*% fixef(fit)$cond)
  out <- data.frame(
    trait = as.character(frame$trait),
    year_in_study = as.numeric(frame$year_in_study),
    individual = as.character(frame$individual),
    residual = frame$value - fixed_mean - b_total[cbind(row_index, column_index)],
    stringsAsFactors = FALSE
  )
  if (!all(is.finite(out$residual))) stop("Dog temporal residuals are not all finite.", call. = FALSE)
  out
}

summarise_by_year <- function(residuals) {
  pieces <- split(residuals, interaction(residuals$trait, residuals$year_in_study, drop = TRUE))
  out <- do.call(rbind, lapply(pieces, function(x) data.frame(
    trait = x$trait[[1L]],
    trait_label = unname(trait_labels[[x$trait[[1L]]]]),
    year_in_study = x$year_in_study[[1L]],
    n_records = nrow(x),
    mean_residual = mean(x$residual),
    sd_residual = stats::sd(x$residual),
    minimum_residual = min(x$residual),
    maximum_residual = max(x$residual),
    stringsAsFactors = FALSE
  )))
  out <- out[order(match(out$trait, traits), out$year_in_study), ]
  rownames(out) <- NULL
  expected <- data.frame(
    trait = rep(traits, each = 9L),
    year_in_study = rep(as.numeric(0:8), times = length(traits)),
    stringsAsFactors = FALSE
  )
  observed <- out[c("trait", "year_in_study")]
  if (nrow(out) != nrow(expected) ||
      !identical(as.character(observed$trait), expected$trait) ||
      !identical(as.numeric(observed$year_in_study), expected$year_in_study)) {
    stop("Dog temporal summary does not contain the declared four-score annual grid.", call. = FALSE)
  }
  if (!all(out$n_records == 100L) || !all(is.finite(as.matrix(out[c("mean_residual", "sd_residual", "minimum_residual", "maximum_residual")]))) || any(out$sd_residual < 0)) {
    stop("Dog temporal summary fails count or finite-value checks.", call. = FALSE)
  }
  out
}

summarise_lag_one <- function(residuals) {
  pieces <- lapply(traits, function(trait) {
    x <- residuals[residuals$trait == trait, , drop = FALSE]
    x <- x[order(x$individual, x$year_in_study), ]
    pairs <- do.call(rbind, lapply(split(x, x$individual), function(one) {
      expected_years <- as.numeric(0:8)
      if (nrow(one) != length(expected_years) || anyDuplicated(one$year_in_study) ||
          !identical(as.numeric(one$year_in_study), expected_years)) {
        stop("Dog lag-one screen requires one consecutive annual record from year 0 through 8 for each score and dog.", call. = FALSE)
      }
      data.frame(previous = one$residual[-nrow(one)], next_value = one$residual[-1L])
    }))
    if (is.null(pairs) || nrow(pairs) < 3L) stop("Insufficient adjacent annual dog residual pairs.", call. = FALSE)
    data.frame(
      trait = trait,
      trait_label = unname(trait_labels[[trait]]),
      n_lag_pairs = nrow(pairs),
      lag1_correlation = stats::cor(pairs$previous, pairs$next_value),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, pieces)
  if (!all(out$n_lag_pairs == 800L) || !all(is.finite(out$lag1_correlation)) || any(abs(out$lag1_correlation) > 1)) {
    stop("Dog lag-one summary fails count or correlation checks.", call. = FALSE)
  }
  out
}

make_plot <- function(summary) {
  summary$trait_label <- factor(summary$trait_label, levels = unname(trait_labels[traits]))
  ggplot(summary, aes(year_in_study, mean_residual)) +
    geom_hline(yintercept = 0, colour = "#D55E00", linewidth = 0.45) +
    geom_linerange(aes(ymin = mean_residual - sd_residual,
                       ymax = mean_residual + sd_residual),
                   colour = "#0072B2", linewidth = 0.55) +
    geom_point(colour = "#0072B2", size = 1.9) +
    facet_wrap(vars(trait_label), scales = "free_y", ncol = 2) +
    scale_x_continuous(breaks = 0:8) +
    labs(
      title = "Dog scores: residual screen across annual assessments",
      subtitle = "Points = annual mean; bars = one observed residual SD (descriptive, not confidence intervals)\nY-scales differ by score",
      x = "year in study", y = "B-conditional, W-unsubtracted residual"
    ) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"))
}

write_outputs <- function() {
  selected <- current_dog_receipt()
  loaded <- load_selected_dog_fit(selected)
  residuals <- conditional_residuals(loaded$fit)
  by_year <- summarise_by_year(residuals)
  lag_one <- summarise_lag_one(residuals)
  dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(by_year, output_paths$by_year, row.names = FALSE)
  utils::write.csv(lag_one, output_paths$lag_one, row.names = FALSE)
  figure <- make_plot(by_year)
  for (directory in c(results_dir, file.path(root, "tutorial", "figures"))) {
    dir.create(directory, recursive = TRUE, showWarnings = FALSE)
    ggsave(file.path(directory, "dogs_temporal_residual_by_year.png"), figure, width = 8.2, height = 6.0, dpi = 220)
    ggsave(file.path(directory, "dogs_temporal_residual_by_year.pdf"), figure, width = 8.2, height = 6.0)
  }
  manifest <- list(
    schema_version = 1L,
    record_type = "descriptive_temporal_residual_screen",
    dataset = "dogs",
    selected_fit = list(
      engine = "glmmTMB",
      selected_attempt = as.character(selected$selected_attempt[[1L]]),
      run_id = as.character(selected$run_id[[1L]]),
      fit_md5 = as.character(selected$fit_md5[[1L]])
    ),
    response_grid = list(traits = traits, years = 0:8, records_per_trait_year = 100L),
    residual_definition = "observed score minus fitted fixed-effect mean minus the fitted between-dog effect; the within-dog component is not subtracted",
    display = "annual mean residual with plus/minus one observed residual standard deviation; bars are not confidence intervals; y-scales differ by score",
    interpretation_limit = "descriptive screen only; it does not test temporal independence, estimate an AR1 parameter, or validate the Gaussian model"
  )
  jsonlite::write_json(manifest, output_paths$manifest, pretty = TRUE, auto_unbox = TRUE)
  verify_outputs()
  cat("DOGS_TEMPORAL_DIAGNOSTIC_PASS\n")
}

verify_outputs <- function() {
  required <- unlist(output_paths[c("by_year", "lag_one", "manifest", "png", "pdf")], use.names = FALSE)
  if (!all(file.exists(required))) stop("Dog temporal diagnostic outputs are incomplete.", call. = FALSE)
  selected <- current_dog_receipt()
  manifest <- jsonlite::read_json(output_paths$manifest, simplifyVector = TRUE)
  if (!identical(manifest$record_type, "descriptive_temporal_residual_screen") ||
      !identical(as.character(manifest$selected_fit$run_id), as.character(selected$run_id[[1L]])) ||
      !identical(as.character(manifest$selected_fit$fit_md5), as.character(selected$fit_md5[[1L]]))) {
    stop("Dog temporal diagnostic manifest does not match the current accepted fit.", call. = FALSE)
  }
  by_year <- utils::read.csv(output_paths$by_year, check.names = FALSE)
  lag_one <- utils::read.csv(output_paths$lag_one, check.names = FALSE)
  if (nrow(by_year) != 36L || !all(by_year$n_records == 100L) ||
      !all(is.finite(as.matrix(by_year[c("mean_residual", "sd_residual", "minimum_residual", "maximum_residual")]))) ||
      nrow(lag_one) != 4L || !all(lag_one$n_lag_pairs == 800L) ||
      !all(is.finite(lag_one$lag1_correlation)) || any(abs(lag_one$lag1_correlation) > 1)) {
    stop("Dog temporal diagnostic output schema or values are invalid.", call. = FALSE)
  }
  invisible(TRUE)
}

if (identical(mode, "--verify")) {
  verify_outputs()
  cat("DOGS_TEMPORAL_DIAGNOSTIC_PASS\n")
} else {
  write_outputs()
}
