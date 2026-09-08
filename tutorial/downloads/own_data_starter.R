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
  missing = "stop",            # or explicitly choose "complete_occasions"
  standardise = TRUE
)

prepare_own_data <- function(csv_path, individual_col, occasion_col,
                             trait_col, value_col, traits,
                             predictor_cols = character(),
                             missing = c("stop", "complete_occasions"),
                             standardise = TRUE) {
  missing <- match.arg(missing)
  fail <- function(...) stop(..., call. = FALSE)
  required <- c(individual_col, occasion_col, trait_col, value_col, predictor_cols)
  if (anyDuplicated(required)) fail("Choose distinct identifier, response and predictor columns.")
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
  for (column in predictor_cols) {
    inconsistent <- vapply(split(x[[column]], occasion), function(z) length(unique(z)) > 1L, logical(1))
    if (any(inconsistent)) fail("Predictor ", column, " differs across traits within an occasion. This starter expects occasion-level predictors; review its definition.")
    if (is.numeric(x[[column]]) && any(!is.finite(x[[column]]) & !is.na(x[[column]]))) {
      fail("Predictor ", column, " contains an infinite value.")
    }
  }
  observed <- !is.na(x[[value_col]])
  measured <- table(occasion[observed], factor(trait[observed], levels = traits))
  complete <- rowSums(measured) == length(traits)
  if (length(predictor_cols)) {
    predictor_ok <- stats::complete.cases(x[predictor_cols])
    complete <- complete & vapply(split(predictor_ok, occasion), all, logical(1))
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
  if (!all(complete) && missing == "stop") {
    fail("Incomplete occasions or missing predictors found. Review the audit. To deliberately retain only complete occasions, rerun with missing = 'complete_occasions'. This changes the analysis sample and does not resolve informative missingness.")
  }
  keep <- as.character(occasion) %in% names(complete)[complete]
  if (!any(keep)) fail("No complete occasions remain for this trait set and predictors.")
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
    retained_occasions = nrow(occasions), omitted_occasions = sum(!complete),
    standardised = standardise, missing_rule = missing)
  print(summary, row.names = FALSE)
  cat("Retained occasions per individual:\n")
  print(table(repeats$occasions))
  cat("PREPARATION COMPLETE. These checks establish data structure, not Gaussian adequacy, sufficient sample size, or an identifiable chosen rank.\n")
  list(data = prepared, audit = summary, trait_audit = audit_traits,
       repeats = repeats, scaling = scale_record, settings = list(traits = traits,
         predictors = predictor_cols, missing = missing, standardise = standardise))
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
    for (name in c("data", "audit", "trait_audit", "repeats", "scaling")) {
      utils::write.csv(result[[name]], file.path(output, paste0(name, ".csv")), row.names = FALSE)
    }
    saveRDS(result, file.path(output, "prepared.rds"))
    cat("Saved local preparation and audit to", output, "\n")
  }
}
