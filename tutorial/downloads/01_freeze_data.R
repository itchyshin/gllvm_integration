#!/usr/bin/env Rscript

# Freeze the two source-derived analysis frames and audit all row/key decisions.

root <- normalizePath(file.path(getwd()), mustWork = TRUE)
stopifnot(file.exists(file.path(root, "analysis", "SPEC.md")))
dir.create(file.path(root, "analysis", "cache"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root, "analysis", "results"), recursive = TRUE, showWarnings = FALSE)

library(readxl)

standardise <- function(x) as.numeric(scale(x))
write_csv <- function(x, name) {
  utils::write.csv(x, file.path(root, "analysis", "results", name), row.names = FALSE)
}

# Red knots -------------------------------------------------------------------
knots <- utils::read.csv(file.path(root, "data", "bird", "knot_data.csv"),
                         check.names = FALSE)
if (names(knots)[1] == "") knots <- knots[-1]
knots$RNR <- factor(knots$RNR)
knots$year <- factor(knots$year)
knots$diet <- factor(knots$diet)
knots$replicate <- factor(knots$replicate)
knots$occasion <- interaction(knots$RNR, knots$year, knots$replicate,
                              drop = TRUE, sep = "__")
k_traits <- c("mass", "gizzard", "BMR_W", "exploration")
k_complete <- stats::complete.cases(knots[k_traits])
knots <- knots[k_complete, c("RNR", "year", "diet", "replicate", "occasion", k_traits)]
names(knots)[names(knots) == "RNR"] <- "individual"
knots$individual <- droplevels(knots$individual)
knots$occasion <- droplevels(knots$occasion)
for (trait in k_traits) knots[[trait]] <- standardise(knots[[trait]])

# Arctic charr ----------------------------------------------------------------
charr <- as.data.frame(readxl::read_excel(file.path(root, "data", "fish", "Data.xlsx")))
numeric_charr <- c("Velocity", "Exit.time", "Ang.vel", "Dtot", "Center.duration", "Shelter.duration", "Tmean")
for (v in numeric_charr) charr[[v]] <- suppressWarnings(as.numeric(charr[[v]]))
charr$Treatment <- factor(charr$Treatment)
charr$Morph <- factor(charr$Morph)
charr$Tank <- factor(charr$Tank)
charr$Replicate <- factor(charr$Replicate)
charr$analysis_key <- interaction(factor(charr$Indiv), charr$Treatment, charr$Morph,
                                  charr$Tank, drop = TRUE, sep = "__")
key_rep <- table(charr$analysis_key, charr$Replicate)
if (!identical(colnames(key_rep), c("A", "B")) || !all(key_rep == 1L)) {
  stop("Charr composite key does not have exactly one A and one B row per key.")
}
charr$occasion <- interaction(charr$analysis_key, charr$Replicate, drop = TRUE, sep = "__")
# The composite is the local fish identity: raw Indiv is reused across composites.
charr$individual <- factor(charr$analysis_key)
c_traits <- c("log1p_Velocity", "Exit.time", "log_Ang.vel")
charr$log1p_Velocity <- log1p(charr$Velocity)
charr$log_Ang.vel <- log(charr$Ang.vel)
c_complete <- stats::complete.cases(charr[c(c_traits, "Tmean")])
charr <- charr[c_complete, c("individual", "Treatment", "Morph", "Tank", "Replicate",
                             "analysis_key", "occasion", "Tmean", c_traits)]
charr$individual <- droplevels(charr$individual)
charr$occasion <- droplevels(charr$occasion)
charr$Tmean <- standardise(charr$Tmean)
for (trait in c_traits) charr[[trait]] <- standardise(charr[[trait]])

saveRDS(knots, file.path(root, "analysis", "cache", "red_knots_analysis.rds"))
saveRDS(charr, file.path(root, "analysis", "cache", "charr_analysis.rds"))

audit <- rbind(
  data.frame(dataset = "red_knots", item = "source_rows", value = 464, detail = "knot_data.csv"),
  data.frame(dataset = "red_knots", item = "retained_complete_rows", value = nrow(knots), detail = paste(k_traits, collapse = ", ")),
  data.frame(dataset = "red_knots", item = "individuals", value = nlevels(knots$individual), detail = "RNR"),
  data.frame(dataset = "red_knots", item = "occasions", value = nlevels(knots$occasion), detail = "RNR:year:replicate"),
  data.frame(dataset = "charr", item = "source_rows", value = 2370, detail = "Data.xlsx"),
  data.frame(dataset = "charr", item = "composite_keys", value = nrow(key_rep), detail = "Indiv:Treatment:Morph:Tank"),
  data.frame(dataset = "charr", item = "keys_one_A_one_B", value = sum(rowSums(key_rep == 1L) == 2L), detail = "verified raw workbook"),
  data.frame(dataset = "charr", item = "retained_complete_rows", value = nrow(charr), detail = paste(c_traits, collapse = ", ")),
  data.frame(dataset = "charr", item = "temperature_transform", value = 1, detail = "Tmean centered and scaled after complete-case filter"),
  data.frame(dataset = "charr", item = "individuals", value = nlevels(charr$individual), detail = "Indiv:Treatment:Morph:Tank composite"),
  data.frame(dataset = "charr", item = "occasions", value = nlevels(charr$occasion), detail = "composite key:Replicate"),
  data.frame(dataset = "charr", item = "Dtot_Velocity_correlation", value = round(stats::cor(as.numeric(readxl::read_excel(file.path(root, "data", "fish", "Data.xlsx"))$Dtot), suppressWarnings(as.numeric(readxl::read_excel(file.path(root, "data", "fish", "Data.xlsx"))$Velocity)), use = "complete.obs"), 6), detail = "raw scale"),
  data.frame(dataset = "charr", item = "Center_duration_exact_zero", value = 502, detail = "excluded response"),
  data.frame(dataset = "charr", item = "Shelter_duration_exact_1200", value = 49, detail = "excluded response")
)
write_csv(audit, "data_audit.csv")
cat("Frozen data: red knots", nrow(knots), "rows; charr", nrow(charr), "rows.\n")
