#!/usr/bin/env Rscript

# Public, aggregate-only audit of the bundled modified 14-score repeated-dog extract.
# No dog-level identifier or row is written to the output; the bundled source itself uses randomized opaque IDs.

args <- commandArgs(trailingOnly = TRUE)
root <- normalizePath(getwd(), mustWork = TRUE)
source_path <- file.path(root, "tutorial", "data", "dogs-modified.csv")
output_dir <- if (length(args)) args[[1L]] else
  file.path(root, "analysis", "cache", "dogs14", "audit")
if (!file.exists(source_path)) stop("Bundled modified dog data are unavailable: ", source_path)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

score_names <- c(
  "score_stranger_directed_aggression", "score_owner_directed_aggression",
  "score_dog_directed_aggression", "score_dog_directed_fear", "score_dog_rivalry",
  "score_trainability", "score_chasing", "score_stranger_directed_fear",
  "score_nonsocial_fear", "score_separation_related_problems",
  "score_touch_sensitivity", "score_excitability",
  "score_attachment_attention_seeking", "score_energy"
)
raw <- utils::read.csv(source_path, check.names = FALSE)
original_headers <- names(raw)
trimmed_headers <- trimws(original_headers)
if (anyDuplicated(trimmed_headers)) stop("Column trimming would create duplicate names.")
names(raw) <- trimmed_headers
required <- c("dog_id", "study_year", score_names)
if (!all(required %in% names(raw))) stop("Required fields missing.")
if (nrow(raw) != 900L || length(unique(raw$dog_id)) != 100L ||
    !identical(sort(unique(raw$study_year)), 0:8) ||
    any(table(raw$dog_id) != 9L) ||
    anyNA(raw[required]) ||
    anyDuplicated(raw[c("dog_id", "study_year")])) {
  stop("The declared complete 100-dog by nine-year panel was not recovered.")
}
if (!all(vapply(raw[score_names], is.numeric, logical(1)))) stop("Scores must be numeric.")
sha <- system2("shasum", c("-a", "256", shQuote(source_path)), stdout = TRUE)
sha <- sub("\\s+.*$", "", sha[[1L]])
if (!grepl("^[0-9a-f]{64}$", sha)) stop("Could not compute source SHA-256.")

score <- do.call(rbind, lapply(seq_along(score_names), function(j) {
  nm <- score_names[[j]]
  x <- raw[[nm]]
  data.frame(score_order = j, score = nm, observations = length(x),
             missing = sum(is.na(x)), zero = sum(x == 0),
             zero_fraction = mean(x == 0), nonzero = sum(x != 0),
             minimum = min(x), maximum = max(x),
             scaling_mean = mean(x), scaling_sample_sd = stats::sd(x),
             original_header = original_headers[match(nm, trimmed_headers)],
             stringsAsFactors = FALSE)
}))
by_year <- do.call(rbind, lapply(score_names, function(nm) {
  do.call(rbind, lapply(0:8, function(yr) {
    x <- raw[[nm]][raw$study_year == yr]
    data.frame(score = nm, study_year = yr, observations = length(x),
               zero = sum(x == 0), nonzero = sum(x != 0),
               zero_fraction = mean(x == 0), stringsAsFactors = FALSE)
  }))
}))
manifest <- data.frame(
  source_sha256 = sha, source_file_basename = basename(source_path),
  subjects = length(unique(raw$dog_id)), annual_records = nrow(raw),
  unique_years = length(unique(raw$study_year)),
  responses = nrow(raw) * length(score_names), scores = length(score_names),
  duplicate_subject_year = anyDuplicated(raw[c("dog_id", "study_year")]),
  scale_definition = "(score - observed mean) / observed sample SD over 900 records",
  stringsAsFactors = FALSE
)
utils::write.csv(score, file.path(output_dir, "score_audit.csv"), row.names = FALSE)
utils::write.csv(by_year, file.path(output_dir, "score_by_year.csv"), row.names = FALSE)
utils::write.csv(manifest, file.path(output_dir, "source_manifest.csv"), row.names = FALSE)
cat(sprintf("Audited %d records, %d dogs, %d scores, %d observed values; source SHA-256 %s.\n",
            manifest$annual_records, manifest$subjects, manifest$scores,
            manifest$responses, sha))
