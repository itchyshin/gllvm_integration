#!/usr/bin/env Rscript

# Freeze the supplied repeated dog-score extract for the paired teaching fit.

root <- normalizePath(getwd(), mustWork = TRUE)
source_path <- Sys.getenv("DOGS_SOURCE", file.path(root, "tutorial", "data", "dogs-modified.csv"))
if (!file.exists(source_path)) stop("Bundled modified dog data not found: ", source_path)
dogs <- utils::read.csv(source_path, check.names = FALSE)
traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
if (!all(stats::complete.cases(dogs[c("dog_id", "study_year", traits)]))) stop("Dogs analysis fields must be complete.")
key <- interaction(dogs$dog_id, dogs$study_year, drop = TRUE)
if (anyDuplicated(key)) stop("Each dog_id:study_year cell must occur once.")
if (length(unique(dogs$dog_id)) != 100L || !all(table(dogs$dog_id) == 9L) ||
    !identical(sort(unique(dogs$study_year)), 0:8)) stop("Expected 100 dogs with one record at study years 0 through 8.")
zero_counts <- vapply(dogs[traits], function(x) sum(x == 0, na.rm = TRUE), integer(1))
dogs <- dogs[c("dog_id", "study_year", traits)]
dogs$individual <- factor(dogs$dog_id)
dogs$year_in_study <- dogs$study_year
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
  detail = c(paste0("Morris Animal Foundation modified extract; sha256=28d226dfc29dc88ceca644ba5570b32789c3df98835fabf7698be91ebd7664c1; path=", basename(source_path)), "four score traits", "randomized dog_id", "dog_id:study_year", "0 through 8",
             traits), stringsAsFactors = FALSE
)
utils::write.csv(audit, file.path(root, "analysis", "results", "dogs_data_audit.csv"), row.names = FALSE)
cat("Frozen dogs data:", nrow(dogs), "rows;", nlevels(dogs$individual), "subjects.\n")
