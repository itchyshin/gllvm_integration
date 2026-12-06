#!/usr/bin/env Rscript
# Run from the repository root. The default checks preparation with base R.
# Add --engines for the checked gllvmTMB fit or --bootstrap for ten test refits.
source("tutorial/downloads/own_data_starter.R")
starter_path <- normalizePath("tutorial/downloads/own_data_starter.R")
temp <- tempfile("check-own-data-")
dir.create(temp)

check <- function() {
  on.exit(unlink(temp, recursive = TRUE))
  toy <- data.frame(
    animal_id = c(rep("01", 7), rep("02", 6)),
    visit = c(rep("first", 4), "second", "third", "fourth", rep("first", 3), rep("second", 3)),
    trait = c("boldness", "activity", "exploration", "aggression", "boldness",
              "activity", "exploration", rep(c("boldness", "activity", "exploration"), 2)),
    value = c(1, 3, 1, 1, 2, 5, NA, 4, 1, 3, 5, 7, 4),
    temperature = c(rep(10, 4), 20, 30, 99, rep(20, 3), rep(22, 3)),
    period = c(rep("fall", 4), "spring", "spring", "empty", rep("fall", 3), rep("spring", 3))
  )
  toy_file <- file.path(temp, "toy.csv")
  write.csv(toy, toy_file, row.names = FALSE)
  run <- function(path, traits, mode, design = "period", predictors = "temperature") {
    prepare_own_data(path, "animal_id", "visit", "trait", "value", traits,
                     predictors, mode, standardise = FALSE, design_col = design)
  }
  toy_traits <- c("boldness", "activity", "exploration")
  observed <- run(toy_file, toy_traits, "observed_responses")
  stopifnot(identical(observed$data$source_row, c(1:3, 5:6, 8:13)),
            identical(unique(observed$data$source_individual), c("01", "02")),
            observed$audit$retained_occasions == 5L,
            observed$audit$retained_complete_occasions == 3L,
            observed$audit$retained_partial_occasions == 2L,
            observed$audit$omitted_occasions == 1L,
            observed$audit$omitted_observed_rows == 0L)
  toy_pair <- subset(observed$pair_audit, stage == "retained" &
                       trait_1 == "boldness" & trait_2 == "activity")
  stopifnot(toy_pair$animals_with_both == 2L, toy_pair$joint_visits == 3L,
            toy_pair$animals_with_repeated_joint_visits == 1L)
  empty_pair <- subset(observed$design_pair_audit, design_level == "empty" &
                         trait_1 == "boldness" & trait_2 == "activity")
  stopifnot(identical(empty_pair$occasions, c(1L, 0L)), all(empty_pair$joint_visits == 0L))
  temp_split <- add_within_between(observed$data, "temperature")
  animal_01 <- subset(temp_split, source_individual == "01")
  stopifnot(all(animal_01$temperature_between == 20),
            identical(animal_01$temperature_within, c(-10, -10, -10, 0, 10)),
            identical(temp_split$source_row, observed$data$source_row))
  complete <- suppressWarnings(run(toy_file, toy_traits, "complete_occasions"))
  stopifnot(identical(complete$data$source_row, c(1:3, 8:13)),
            complete$audit$omitted_occasions == 3L,
            complete$audit$omitted_observed_rows == 2L,
            complete$audit$retained_partial_occasions == 0L)
  stop_error <- tryCatch(run(toy_file, toy_traits, "stop"), error = conditionMessage)
  stopifnot(grepl("Incomplete occasions", stop_error, fixed = TRUE))
  default <- prepare_own_data(toy_file, "animal_id", "visit", "trait", "value",
                              toy_traits, standardise = FALSE, missing = "complete_occasions")
  stopifnot(identical(default$data$source_row, complete$data$source_row),
            nrow(default$design_pair_audit) == 0L)
  bad_file <- file.path(temp, "bad.csv")
  toy$temperature[1:4] <- NA
  write.csv(toy, bad_file, row.names = FALSE)
  missing_error <- tryCatch(run(bad_file, toy_traits, "observed_responses"),
                           error = conditionMessage)
  stopifnot(grepl("Predictor temperature", missing_error, fixed = TRUE),
            grepl("01 / first", missing_error, fixed = TRUE))
  toy$temperature[1:4] <- c(10, 15, 10, 10)
  write.csv(toy, bad_file, row.names = FALSE)
  inconsistent_error <- tryCatch(run(bad_file, toy_traits, "observed_responses"),
                                error = conditionMessage)
  stopifnot(grepl("differs across traits", inconsistent_error, fixed = TRUE),
            grepl("01 / first", inconsistent_error, fixed = TRUE))
  toy$temperature <- as.character(toy$temperature)
  toy$temperature[1:4] <- " "
  write.csv(toy, bad_file, row.names = FALSE)
  blank_error <- tryCatch(run(bad_file, toy_traits, "observed_responses"),
                         error = conditionMessage)
  stopifnot(grepl("Predictor temperature", blank_error, fixed = TRUE),
            grepl("01 / first", blank_error, fixed = TRUE))
  cat("PASS toy: retained 11 values from 5 visits (2 partial), retained 9 values from 3 complete visits, and animal 01 mean temperature is 20. Missing, inconsistent and blank predictors stop with a visit label.\n")

  knots <- read.csv("tutorial/data/red-knots-original.csv", fileEncoding = "UTF-8-BOM")
  traits <- c("mass", "gizzard", "BMR_W", "exploration", "activity", "feeding")
  knot_long <- do.call(rbind, lapply(traits, function(trait_name) {
    data.frame(animal_id = knots$RNR, visit = paste(knots$year, knots$replicate, sep = "/"),
               trait = trait_name, value = knots[[trait_name]], year = knots$year)
  }))
  knot_file <- file.path(temp, "knots.csv")
  write.csv(knot_long, knot_file, row.names = FALSE)
  knots_observed <- run(knot_file, traits, "observed_responses", "year", character())
  knots_complete <- suppressWarnings(run(knot_file, traits, "complete_occasions", "year", character()))
  stopifnot(knots_observed$audit$retained_individuals == 58L,
            knots_observed$audit$retained_occasions == 464L,
            knots_observed$audit$retained_rows == 2101L,
            knots_observed$audit$retained_partial_occasions == 303L,
            knots_observed$audit$omitted_occasions == 0L,
            knots_complete$audit$retained_occasions == 161L,
            knots_complete$audit$retained_rows == 966L,
            knots_complete$audit$omitted_occasions == 303L)
  check_knot_pair <- function(result, retained_occasions) {
    pair <- subset(result$design_pair_audit, trait_1 == "gizzard" & trait_2 == "feeding")
    for (which_stage in c("input", "retained")) {
      counts <- subset(pair, stage == which_stage)
      counts <- counts[match(c("0", "1"), counts$design_level), ]
      stopifnot(identical(counts$joint_visits, c(0L, 161L)),
                identical(counts$occasions,
                          if (which_stage == "input") c(232L, 232L) else retained_occasions))
    }
  }
  check_knot_pair(knots_observed, c(232L, 232L))
  check_knot_pair(knots_complete, c(0L, 161L))
  cat("PASS Red Knots: 464 visits/2101 values observed; 161 visits/966 values complete. Gizzard–feeding joint visits by year 0/1 are 0/161 before and after filtering.\n")

  cli_starter <- file.path(temp, "own_data_starter.R")
  settings_src <- readLines(starter_path)
  settings_rows <- seq_len(match(")", settings_src))
  settings_src[settings_rows] <- sub('missing = "stop"', 'missing = "observed_responses"',
                                    settings_src[settings_rows], fixed = TRUE)
  settings_src[settings_rows] <- sub('design_col = NULL', 'design_col = "period"',
                                    settings_src[settings_rows], fixed = TRUE)
  settings_src[settings_rows] <- sub('predictor_cols = character()', 'predictor_cols = "temperature"',
                                    settings_src[settings_rows], fixed = TRUE)
  writeLines(settings_src, cli_starter)
  old <- setwd(temp)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  # Use four traits with two distinct retained aggression values.
  cli_toy <- rbind(read.csv(toy_file, colClasses = c(animal_id = "character")),
                   data.frame(animal_id = "02", visit = "first", trait = "aggression",
                              value = 6, temperature = 20, period = "fall"))
  write.csv(cli_toy, "cli-toy.csv", row.names = FALSE)
  cli_log <- system2(file.path(R.home("bin"), "Rscript"),
                     c("--vanilla", "own_data_starter.R", "cli-toy.csv"),
                     stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(cli_log, "status"))) stop(paste(cli_log, collapse = "\n"))
  cli <- readRDS("own-data-prepared/prepared.rds")
  for (name in c("data", "audit", "trait_audit", "repeats", "scaling", "pair_audit", "design_pair_audit")) {
    stopifnot(file.exists(file.path("own-data-prepared", paste0(name, ".csv"))))
  }
  stopifnot(cli$audit$retained_rows == 13L, cli$audit$retained_occasions == 5L,
            cli$audit$retained_partial_occasions == 3L,
            cli$audit$omitted_occasions == 1L, nrow(cli$design_pair_audit) == 36L)
  cat("PASS CLI: saved the retained-row and pair-by-period accounting as CSVs and RDS.\n")
}

check()

# Optional runtime check of the displayed model recipe.
args <- commandArgs(trailingOnly = TRUE)
if (any(c("--engines", "--bootstrap") %in% args)) {
  set.seed(418)
  adults <- 80L
  visits <- 4L
  four_traits <- c("boldness", "activity", "exploration", "aggression")
  toy <- expand.grid(trait = four_traits, visit = seq_len(visits), animal_id = seq_len(adults),
                     stringsAsFactors = FALSE)
  trait_index <- match(toy$trait, four_traits)
  occasion_index <- toy$visit + visits * (toy$animal_id - 1L)
  temperature_mean <- rnorm(adults, mean = 20)
  toy$temperature <- temperature_mean[toy$animal_id] + rnorm(adults * visits)[occasion_index]
  toy$value <- rnorm(adults)[toy$animal_id] * c(0.8, -0.9, 1.1, 1.2)[trait_index] +
    rnorm(adults * visits)[occasion_index] * c(1.1, 0.8, 1.2, -0.9)[trait_index] +
    rnorm(nrow(toy), sd = 0.8) + 0.6 * toy$temperature
  absent <- (toy$animal_id + toy$visit + trait_index) %% 5L == 0L
  toy$value[absent] <- NA_real_
  toy_input <- tempfile(fileext = ".csv")
  write.csv(toy, toy_input, row.names = FALSE)
  prepared <- prepare_own_data(
    toy_input, "animal_id", "visit", "trait", "value", four_traits,
    predictor_cols = "temperature", missing = "observed_responses"
  )
  unlink(toy_input)
  my_long <- add_within_between(prepared$data, "temperature")
  stopifnot(identical(my_long$source_row, which(!absent)))
  rownames(my_long) <- my_long$source_row

  suppressPackageStartupMessages(library(gllvmTMB))
  own_fit_version <- packageVersion("gllvmTMB")
  stopifnot(own_fit_version == "0.9.1")
  lesson <- readLines("tutorial/use-your-data.qmd")
  lesson_code <- function(first_line) {
    first <- match(first_line, lesson)
    last <- first + match("```", lesson[-seq_len(first)]) - 1L
    lesson[first:last]
  }
  eval(parse(text = lesson_code("fit_gllvm <- gllvmTMB(")))
  eval(parse(text = lesson_code("gllvmTMB::check_gllvmTMB(fit_gllvm)")))
  stopifnot(nobs(fit_gllvm) == nrow(my_long),
            identical(sort(fit_gllvm$data$source_row), my_long$source_row),
            isTRUE(all.equal(fit_gllvm$data$value, my_long$value[match(fit_gllvm$data$source_row, my_long$source_row)])))
  cat("PASS gllvmTMB", as.character(packageVersion("gllvmTMB")), "uses all",
      nobs(fit_gllvm), "retained responses with exact original row IDs and values.\n")
  print(fit_gllvm$fit_health[c("convergence", "pd_hessian", "max_gradient")])


  if ("--bootstrap" %in% args) {
    bootstrap_code <- lesson_code('stopifnot("Refit in the checked own-data build" =')
    bootstrap_code[bootstrap_code == "n_attempted <- 999L"] <- "n_attempted <- 10L"
    output_dir <- tempfile("own-data-bootstrap-")
    dir.create(output_dir)
    old <- setwd(output_dir)
    eval(parse(text = bootstrap_code))
    stopifnot(file.exists("own-data-bootstrap.rds"))
    setwd(old)
    unlink(output_dir, recursive = TRUE)

    contrast_code <- lesson_code('trait_1 <- "boldness"')
    endpoints <- eval(parse(text = contrast_code))
    stopifnot(length(endpoints) == 2L, all(is.finite(endpoints)))
    cat("PASS displayed bootstrap block with 10 draws:", sum(usable),
        "usable paired contrasts, ", own_boot$n_failed, " failed refits. Smoke only.\n", sep = " ")

    # Challenge the display when every draw omits covariance matrices.
    failed_guard <- bootstrap_code[match("if (own_boot$n_failed == n_attempted) {", bootstrap_code):length(bootstrap_code)]
    own_boot$n_failed <- n_attempted
    all_failed <- tryCatch(eval(parse(text = failed_guard)), error = conditionMessage)
    stopifnot(grepl("Every refit failed", all_failed, fixed = TRUE))
    own_boot$draws <- replicate(n_attempted, list(), simplify = FALSE)
    no_pairs <- tryCatch(eval(parse(text = contrast_code)), error = conditionMessage)
    stopifnot(grepl("Too few paired contrasts", no_pairs, fixed = TRUE))
    cat("PASS displayed guards: all failed refits stop, and zero usable paired contrasts stop.\n")
  }
}
