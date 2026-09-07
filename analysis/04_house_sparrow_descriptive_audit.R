#!/usr/bin/env Rscript

# Descriptive-only audit for the house-sparrow teaching caution.

root <- normalizePath(getwd(), mustWork = TRUE)
library(readxl)
path <- file.path(root, "data", "Prospective Datasets", "House Sparrows 2023", "1-s2.0-S0376635723000955-mmc1.xlsx")
object <- as.data.frame(read_excel(path, sheet = "Object"))
spatial <- as.data.frame(read_excel(path, sheet = "Spatial"))

out <- rbind(
  data.frame(section = "object", measure = "rows", value = nrow(object), detail = "source worksheet"),
  data.frame(section = "object", measure = "individuals", value = length(unique(object$HOSP_ID)), detail = "HOSP_ID"),
  data.frame(section = "object", measure = "trials_per_individual_min", value = min(table(object$HOSP_ID)), detail = "Object worksheet"),
  data.frame(section = "object", measure = "trials_per_individual_max", value = max(table(object$HOSP_ID)), detail = "Object worksheet"),
  data.frame(section = "object", measure = "approach_time_exact_3600", value = sum(object$Approach_Time == 3600, na.rm = TRUE), detail = "maximum observation window / nonresponse candidate"),
  data.frame(section = "object", measure = "feed_time_exact_3600", value = sum(object$Feed_Time == 3600, na.rm = TRUE), detail = "maximum observation window / nonresponse candidate"),
  data.frame(section = "object", measure = "status_zero", value = sum(object$Status == 0, na.rm = TRUE), detail = "do not treat as ordinary continuous times"),
  data.frame(section = "spatial", measure = "rows", value = nrow(spatial), detail = "source worksheet"),
  data.frame(section = "spatial", measure = "individuals", value = length(unique(spatial$HOSP_ID)), detail = "HOSP_ID"),
  data.frame(section = "spatial", measure = "trials_per_individual_min", value = min(table(spatial$HOSP_ID)), detail = "Spatial worksheet"),
  data.frame(section = "spatial", measure = "trials_per_individual_max", value = max(table(spatial$HOSP_ID)), detail = "Spatial worksheet")
)
dir.create(file.path(root, "analysis", "results"), recursive = TRUE, showWarnings = FALSE)
utils::write.csv(out, file.path(root, "analysis", "results", "house_sparrow_descriptive_audit.csv"), row.names = FALSE)
cat("House-sparrow descriptive audit written; no model was fitted.\n")
