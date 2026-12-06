# Prepare YOUR long-format repeated-trait CSV. Uses base R only; no models run.
# One row = one individual x recorded occasion x trait measurement.
# In R: source("own_data_starter.R"), then follow README-own-data.md.
# In a terminal: Rscript own_data_starter.R my_traits.csv
# The terminal route uses the editable settings immediately below.

settings <- list(
  individual_col = "animal_id",
  occasion_col = "visit",
  trait_col = "trait",
  value_col = "value",
  traits = c("boldness", "activity", "exploration", "aggression"),
  predictor_cols = character(), # e.g. c("sex", "temperature")
  missing = "stop",            # or "complete_occasions" or "observed_responses"
  standardise = TRUE,
  design_col = NULL            # e.g. "year" or "treatment", to audit coverage
)

prepare_own_data <- function(csv_path, individual_col, occasion_col,
                             trait_col, value_col, traits,
                             predictor_cols = character(),
                             missing = c("stop", "complete_occasions", "observed_responses"),
                             standardise = TRUE, design_col = NULL) {
  missing <- match.arg(missing)
  fail <- function(...) stop(..., call. = FALSE)
  required <- c(individual_col, occasion_col, trait_col, value_col, predictor_cols)
  if (anyDuplicated(required)) fail("Choose distinct identifier, response and predictor columns.")
  if (!is.null(design_col) &&
      (!is.character(design_col) || length(design_col) != 1L || is.na(design_col) ||
       !nzchar(trimws(design_col)) || design_col %in% c(individual_col, occasion_col, trait_col, value_col))) {
    fail("Choose one occasion-level column such as year or treatment for design_col.")
  }
  required <- unique(c(required, design_col))
  reserved <- c("individual", "occasion", "trait", "value", "source_individual",
                "source_occasion", "source_row")
  if (any(predictor_cols %in% reserved)) {
    fail("Rename predictor columns that collide with output names: ",
         paste(intersect(predictor_cols, reserved), collapse = ", "))
  }
  if (length(traits) < 2L || anyNA(traits) || anyDuplicated(traits) ||
      any(!nzchar(trimws(traits)))) fail("Provide at least two distinct, nonblank trait names in the intended order.")
  # Preserve identifier text, including leading zeros ("001" is not "1").
  id_classes <- stats::setNames(rep("character", 3L),
                               c(individual_col, occasion_col, trait_col))
  raw <- utils::read.csv(csv_path, check.names = FALSE, stringsAsFactors = FALSE,
                         colClasses = id_classes)
  if (anyDuplicated(names(raw))) fail("The CSV has duplicate column names.")
  if (!all(required %in% names(raw))) fail("Missing columns: ", paste(setdiff(required, names(raw)), collapse = ", "))
  if (!nrow(raw)) fail("The CSV has no observations.")
  for (column in c(individual_col, occasion_col, trait_col)) {
    x <- as.character(raw[[column]])
    if (anyNA(x) || any(!nzchar(trimws(x)))) fail("Missing or blank identifiers in ", column, ". Repair these before analysis.")
  }
  if (!all(traits %in% raw[[trait_col]])) fail("Selected traits absent from the CSV: ", paste(setdiff(traits, raw[[trait_col]]), collapse = ", "))
  selected <- raw[[trait_col]] %in% traits
  source_rows <- which(selected)
  x <- raw[selected, , drop = FALSE]
  if (!is.numeric(x[[value_col]])) fail("Response column must be numeric. Inspect text codes/units; do not silently coerce them to missing values.")
  if (any(!is.finite(x[[value_col]]) & !is.na(x[[value_col]]))) fail("Response contains Inf or -Inf; inspect the original values.")
  id <- as.character(x[[individual_col]])
  visit <- as.character(x[[occasion_col]])
  # Cross integer codes, not pasted raw names: embedded separators cannot collide.
  occasion <- interaction(match(id, unique(id)), match(visit, unique(visit)),
                          drop = TRUE, lex.order = TRUE)
  trait <- factor(x[[trait_col]], levels = traits)
  if (anyDuplicated(data.frame(id, visit, trait))) {
    fail("More than one row per individual-occasion-trait. Resolve technical replicates or refine the occasion definition; do not average automatically.")
  }
  visit_index <- match(occasion, levels(occasion))
  first_row <- match(levels(occasion), occasion)
  visit_id <- id[first_row]
  visit_label <- paste(visit_id, visit[first_row], sep = " / ")
  value_present <- function(z) {
    if (is.character(z)) !is.na(z) & nzchar(trimws(z)) else !is.na(z)
  }
  observed <- !is.na(x[[value_col]])
  measured <- table(occasion[observed], trait[observed])
  any_response <- rowSums(measured) > 0L
  complete <- rowSums(measured) == length(traits)
  for (column in unique(c(predictor_cols, design_col))) {
    z <- x[[column]]
    inconsistent <- vapply(split(z, occasion), function(y) length(unique(y)) > 1L, logical(1))
    if (any(inconsistent)) {
      label <- if (column %in% predictor_cols) "Predictor " else "Design column "
      fail(label, column, " differs across traits within an occasion (e.g. ",
           visit_label[which(inconsistent)[1L]], "). Use an occasion-level value.")
    }
    if (is.numeric(z) && any(is.infinite(z))) {
      fail("Column ", column, " contains an infinite value (e.g. ",
           visit_label[visit_index[which(is.infinite(z))[1L]]], ").")
    }
    if (column %in% design_col && any(!value_present(z[first_row]))) {
      fail("Design column ", column, " has a missing or blank occasion value (e.g. ",
           visit_label[which(!value_present(z[first_row]))[1L]], ").")
    }
    if (column %in% predictor_cols) {
      predictor_ok <- !is.na(z[first_row])
      if (missing == "observed_responses") {
        bad <- any_response & !value_present(z[first_row])
        if (any(bad)) {
          fail("Predictor ", column, " has a missing or blank value at an occasion with an observed response (e.g. ",
               visit_label[which(bad)[1L]], "). Supply a valid occasion value or revise the mean model explicitly.")
        }
        predictor_ok <- value_present(z[first_row])
      }
      complete <- complete & predictor_ok
    }
  }
  audit_traits <- data.frame(
    trait = traits,
    recorded_rows = as.integer(table(trait)),
    observed_values = as.integer(colSums(measured)),
    missing_values = as.integer(table(trait[!observed])),
    absent_rows = nlevels(occasion) - as.integer(table(trait))
  )
  cat("\nSource rows:", nrow(raw), " | selected-trait rows:", nrow(x),
      " | individuals:", length(unique(id)), " | occasions:", nlevels(occasion), "\n")
  print(audit_traits, row.names = FALSE)
  cat("Complete occasions:", sum(complete), "of", length(complete), "\n")

  retained_visits <- if (missing == "observed_responses") any_response else complete
  keep <- observed & retained_visits[visit_index]
  pairs <- utils::combn(traits, 2L)
  pair_counts <- function(visits, stage) {
    pair_rows <- lapply(seq_len(ncol(pairs)), function(i) {
      pair <- pairs[, i]
      first <- measured[visits, pair[1L]] > 0L
      second <- measured[visits, pair[2L]] > 0L
      ids <- visit_id[visits]
      joint <- first & second
      data.frame(stage = stage, trait_1 = pair[1L], trait_2 = pair[2L],
                 occasions = sum(visits), animals_with_both = length(intersect(ids[first], ids[second])),
                 joint_visits = sum(joint), animals_with_repeated_joint_visits = sum(table(ids[joint]) >= 2L))
    })
    do.call(rbind, pair_rows)
  }
  compare_pair_counts <- function(in_group) {
    rbind(pair_counts(in_group, "input"), pair_counts(in_group & retained_visits, "retained"))
  }
  pair_audit <- compare_pair_counts(rep(TRUE, nlevels(occasion)))
  design_pair_audit <- cbind(design_column = character(), design_level = character(), pair_audit[FALSE, ])
  if (!is.null(design_col)) {
    design <- as.character(x[[design_col]][first_row])
    design_pair_audit <- do.call(rbind, lapply(unique(design), function(group) {
      cbind(design_column = design_col, design_level = group, compare_pair_counts(design == group))
    }))
  }
  cat("Trait-pair coverage before filtering:\n")
  print(pair_audit[pair_audit$stage == "input", ], row.names = FALSE)
  if (!is.null(design_col)) {
    cat("Trait-pair coverage by design group before filtering:\n")
    print(design_pair_audit[design_pair_audit$stage == "input", ], row.names = FALSE)
  }
  if (!all(complete) && missing == "stop") {
    fail("Incomplete occasions or missing predictors found. Review the audit before explicitly choosing 'complete_occasions' or 'observed_responses'. Consider why the measurements are missing.")
  }
  cat("Trait-pair coverage after filtering:\n")
  print(pair_audit[pair_audit$stage == "retained", ], row.names = FALSE)
  if (!is.null(design_col)) {
    cat("Trait-pair coverage by design group after filtering:\n")
    print(design_pair_audit[design_pair_audit$stage == "retained", ], row.names = FALSE)
  }
  if (!any(keep)) fail("No eligible observations remain for this trait set and predictors.")
  prepared <- data.frame(
    source_row = source_rows[keep], source_individual = id[keep],
    source_occasion = visit[keep], individual = factor(id[keep]),
    occasion = droplevels(occasion[keep]), trait = factor(trait[keep], levels = traits),
    value = x[[value_col]][keep], stringsAsFactors = FALSE
  )
  for (column in predictor_cols) prepared[[column]] <- x[[column]][keep]
  scale_record <- do.call(rbind, lapply(traits, function(t) {
    values <- prepared$value[prepared$trait == t]
    data.frame(trait = t, n = length(values), mean = mean(values), sd = stats::sd(values))
  }))
  if (any(!is.finite(scale_record$sd) | scale_record$sd == 0)) {
    fail("A selected trait is constant or has fewer than two retained observations: ",
         paste(scale_record$trait[!is.finite(scale_record$sd) | scale_record$sd == 0], collapse = ", "))
  }
  if (standardise) {
    map <- match(prepared$trait, scale_record$trait)
    prepared$value <- (prepared$value - scale_record$mean[map]) / scale_record$sd[map]
  }
  occasions <- unique(prepared[c("individual", "occasion")])
  repeats <- data.frame(individual = levels(prepared$individual),
                        occasions = as.integer(table(occasions$individual)))
  if (nrow(repeats) < 2L || !any(repeats$occasions >= 2L)) {
    fail("Separating B and W needs multiple individuals and repeated occasions. The retained data lack that structure.")
  }
  if (any(repeats$occasions < 2L)) warning("Some individuals have only one retained occasion. Kept and listed in the repeat audit; they cannot alone separate B from W.", call. = FALSE)
  summary <- data.frame(source_rows = nrow(raw), selected_rows = nrow(x),
    retained_rows = nrow(prepared), retained_individuals = nrow(repeats),
    retained_occasions = nrow(occasions), omitted_occasions = nlevels(occasion) - nrow(occasions),
    standardised = standardise, missing_rule = missing,
    input_occasions = nlevels(occasion), complete_occasions = sum(complete),
    retained_complete_occasions = sum(retained_visits & complete),
    retained_partial_occasions = sum(retained_visits & !complete),
    omitted_observed_rows = sum(observed & !keep))
  print(summary, row.names = FALSE)
  cat("Retained occasions per individual:\n")
  print(table(repeats$occasions))
  cat("PREPARATION COMPLETE. These checks establish data structure, not Gaussian adequacy, sufficient sample size, or an identifiable chosen rank.\n")
  list(data = prepared, audit = summary, trait_audit = audit_traits,
       repeats = repeats, scaling = scale_record, settings = list(traits = traits,
         predictors = predictor_cols, missing = missing, standardise = standardise,
         design_col = design_col),
       pair_audit = pair_audit, design_pair_audit = design_pair_audit)
}

add_within_between <- function(data, predictor) {
  value <- data[[predictor]]
  if (!is.numeric(value) || any(!is.finite(value))) {
    stop("Use a numeric predictor with finite values on all retained occasions.", call. = FALSE)
  }
  predictor_names <- paste0(predictor, c("_between", "_within"))
  if (any(predictor_names %in% names(data))) {
    stop("Rename existing predictor columns before adding the separate effects.", call. = FALSE)
  }
  # The starter's occasion key is globally unique. Give each retained visit one vote.
  first_row <- !duplicated(data$occasion)
  visits <- data[first_row, c("individual", "occasion", predictor)]
  visit_value <- visits[[predictor]]
  between <- ave(visit_value, visits$individual, FUN = mean)
  within <- visit_value - between
  if (length(unique(between)) < 2L || all(within == 0)) {
    stop("Separate effects need variation in individual means and across visits within individuals.",
         call. = FALSE)
  }
  row_visit <- match(data$occasion, visits$occasion)
  data[[predictor_names[1L]]] <- between[row_visit]
  data[[predictor_names[2L]]] <- within[row_visit]
  data
}

# Sourcing this file defines the function without reading data or running a fit.
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1L) {
    cat("Usage: Rscript own_data_starter.R my_traits.csv\nEdit settings at the top first, or source this file and call prepare_own_data().\n")
  } else {
    result <- do.call(prepare_own_data, c(list(csv_path = args[1L]), settings))
    output <- "own-data-prepared"
    if (dir.exists(output)) stop("Output directory already exists. Move it aside or call prepare_own_data() interactively to preserve previous results.", call. = FALSE)
    dir.create(output)
    for (name in c("data", "audit", "trait_audit", "repeats", "scaling", "pair_audit", "design_pair_audit")) {
      utils::write.csv(result[[name]], file.path(output, paste0(name, ".csv")), row.names = FALSE)
    }
    saveRDS(result, file.path(output, "prepared.rds"))
    cat("Saved local preparation and audit to", output, "\n")
  }
}
