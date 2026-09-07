#!/usr/bin/env Rscript

# Freeze the supplied repeated dog-score extract for the paired teaching fit.

root <- normalizePath(getwd(), mustWork = TRUE)
source_path <- Sys.getenv("DOGS_SOURCE", file.path(root, "analysis", "data", "dogs.csv"))
if (!file.exists(source_path)) stop("Dogs source extract not found; set DOGS_SOURCE or restore analysis/data/dogs.csv.")
dogs <- utils::read.csv(source_path, check.names = FALSE)
traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
if (!all(stats::complete.cases(dogs[c("subject_id", "year_in_study", traits)]))) stop("Dogs analysis fields must be complete.")
key <- interaction(dogs$subject_id, dogs$year_in_study, drop = TRUE)
if (anyDuplicated(key)) stop("Each subject_id:year_in_study cell must occur once.")
if (length(unique(dogs$subject_id)) != 100L || !all(table(dogs$subject_id) == 9L) ||
    !identical(sort(unique(dogs$year_in_study)), 0:8)) stop("Expected 100 subjects with one record at years 0 through 8.")
zero_counts <- vapply(dogs[traits], function(x) sum(x == 0, na.rm = TRUE), integer(1))
dogs <- dogs[c("subject_id", "year_in_study", traits)]
dogs$individual <- factor(dogs$subject_id)
dogs$occasion <- interaction(dogs$individual, dogs$year_in_study, drop = TRUE, sep = "__")
for (trait in traits) dogs[[trait]] <- as.numeric(scale(dogs[[trait]]))
dogs <- dogs[c("individual", "year_in_study", "occasion", traits)]
dir.create(file.path(root, "analysis", "cache"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root, "analysis", "results"), recursive = TRUE, showWarnings = FALSE)
saveRDS(dogs, file.path(root, "analysis", "cache", "dogs_analysis.rds"))
audit <- data.frame(
  dataset = "dogs", item = c("source_rows", "retained_complete_rows", "individuals", "occasions", "years", paste0("exact_zero_", traits)),
  value = c(nrow(dogs), nrow(dogs), nlevels(dogs$individual), nlevels(dogs$occasion), length(unique(dogs$year_in_study)),
            zero_counts),
  detail = c(paste0("Santi supplied extract; sha256=6990e9aa38751a0e19836bfdc3192579685de51d56fcda1dac3c2b8fe3fbecac; path=", basename(source_path)), "four score traits", "subject_id", "subject_id:year_in_study", "0 through 8",
             traits), stringsAsFactors = FALSE
)
utils::write.csv(audit, file.path(root, "analysis", "results", "dogs_data_audit.csv"), row.names = FALSE)
cat("Frozen dogs data:", nrow(dogs), "rows;", nlevels(dogs$individual), "subjects.\n")
