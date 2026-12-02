#!/usr/bin/env Rscript

# Freeze the available-response red-knot analysis frame.  This deliberately
# keeps a period when BMR is unavailable: the missing BMR cell contributes no
# direct BMR likelihood, but the observed traits from that period remain data.

root <- normalizePath(getwd(), mustWork = TRUE)
stopifnot(file.exists(file.path(root, "analysis", "SPEC.md")))
dir.create(file.path(root, "analysis", "cache"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root, "analysis", "results"), recursive = TRUE, showWarnings = FALSE)

traits <- c("mass", "gizzard", "BMR_W", "exploration")
write_csv <- function(x, name) {
  utils::write.csv(x, file.path(root, "analysis", "results", name), row.names = FALSE)
}
sha256_text <- function(x) {
  path <- tempfile("red-knot-mask-", fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  writeLines(enc2utf8(x), path, useBytes = TRUE)
  out <- system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE)
  sub("\\s+.*$", "", out[[1L]])
}
standardise_observed <- function(x) {
  (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE)
}

knots <- utils::read.csv(file.path(root, "tutorial", "data", "red-knots-original.csv"),
                         check.names = FALSE)
if (identical(names(knots)[[1L]], "")) knots <- knots[-1L]
required <- c("RNR", "year", "diet", "replicate", traits)
if (!all(required %in% names(knots))) stop("The red-knot source lacks a required column.", call. = FALSE)
if (nrow(knots) != 464L) stop("Expected 464 source periods.", call. = FALSE)
if (anyNA(knots[c("RNR", "year", "diet", "replicate")])) {
  stop("The declared red-knot identifiers or design variables contain missing values.", call. = FALSE)
}

knots <- knots[c("RNR", "year", "diet", "replicate", traits)]
names(knots)[names(knots) == "RNR"] <- "individual"
knots$individual <- factor(knots$individual)
knots$year <- factor(knots$year)
knots$diet <- factor(knots$diet)
knots$replicate <- factor(knots$replicate)
knots$occasion <- interaction(knots$individual, knots$year, knots$replicate,
                              drop = TRUE, sep = "__")
for (trait in traits) knots[[trait]] <- standardise_observed(knots[[trait]])
knots <- knots[c("individual", "year", "diet", "replicate", "occasion", traits)]

# The mask is private because it carries row-level empirical identifiers.  Its
# hash and aggregate counts are public audit material and are checked again in
# every bootstrap receipt.
mask_long <- do.call(rbind, lapply(traits, function(trait) data.frame(
  individual = as.character(knots$individual), occasion = as.character(knots$occasion),
  trait = trait, observed = !is.na(knots[[trait]]), stringsAsFactors = FALSE
)))
mask_long <- mask_long[order(mask_long$individual, mask_long$occasion, mask_long$trait), ]
mask_key <- paste(mask_long$individual, mask_long$occasion, mask_long$trait,
                  as.integer(mask_long$observed), sep = "\t")
mask_hash <- sha256_text(mask_key)
source_hash <- unname(tools::md5sum(file.path(root, "tutorial", "data", "red-knots-original.csv")))
response_counts <- vapply(traits, function(trait) sum(!is.na(knots[[trait]])), integer(1))
missing_counts <- nrow(knots) - response_counts

if (!identical(unname(response_counts), c(464L, 464L, 387L, 464L))) {
  stop("The available-response counts do not match the declared red-knot analysis.", call. = FALSE)
}
if (nlevels(knots$individual) != 58L || nlevels(knots$occasion) != 464L) {
  stop("The declared individual or occasion counts do not match the frozen analysis.", call. = FALSE)
}
if (any(tapply(!is.na(knots$BMR_W), knots$individual, sum) == 0L)) {
  stop("At least one bird has no observed BMR measurements.", call. = FALSE)
}

saveRDS(knots, file.path(root, "analysis", "cache", "red_knots_analysis.rds"))
saveRDS(list(mask = mask_long, mask_sha256 = mask_hash, source_md5 = source_hash,
             source_periods = nrow(knots), observed_counts = response_counts),
        file.path(root, "analysis", "cache", "red_knots_response_mask.rds"))

audit <- rbind(
  data.frame(dataset = "red_knots", item = "source_periods", value = nrow(knots), detail = "knot_data.csv"),
  data.frame(dataset = "red_knots", item = "retained_periods", value = nrow(knots), detail = "available-response analysis; no period removed for missing BMR"),
  data.frame(dataset = "red_knots", item = "individuals", value = nlevels(knots$individual), detail = "RNR"),
  data.frame(dataset = "red_knots", item = "occasions", value = nlevels(knots$occasion), detail = "RNR:year:replicate"),
  data.frame(dataset = "red_knots", item = "observed_response_values", value = sum(response_counts), detail = "all four traits"),
  data.frame(dataset = "red_knots", item = "response_mask_sha256", value = NA_real_, detail = mask_hash),
  data.frame(dataset = "red_knots", item = "source_md5", value = NA_real_, detail = source_hash),
  do.call(rbind, lapply(traits, function(trait) rbind(
    data.frame(dataset = "red_knots", item = paste0(trait, "_observed"), value = response_counts[[trait]], detail = "available response"),
    data.frame(dataset = "red_knots", item = paste0(trait, "_missing"), value = missing_counts[[trait]], detail = "not imputed")
  )))
)
write_csv(audit, "data_audit.csv")
missingness <- rbind(
  data.frame(group = "overall", level = "all periods", observed_BMR = sum(!is.na(knots$BMR_W)), missing_BMR = sum(is.na(knots$BMR_W))),
  transform(as.data.frame(table(year = knots$year, missing_BMR = is.na(knots$BMR_W))),
            group = "year", level = as.character(year), observed_BMR = ifelse(missing_BMR == FALSE, Freq, 0L), missing_BMR = ifelse(missing_BMR == TRUE, Freq, 0L))[, c("group", "level", "observed_BMR", "missing_BMR")],
  transform(as.data.frame(table(diet = knots$diet, missing_BMR = is.na(knots$BMR_W))),
            group = "diet", level = as.character(diet), observed_BMR = ifelse(missing_BMR == FALSE, Freq, 0L), missing_BMR = ifelse(missing_BMR == TRUE, Freq, 0L))[, c("group", "level", "observed_BMR", "missing_BMR")]
)
missingness <- stats::aggregate(cbind(observed_BMR, missing_BMR) ~ group + level, data = missingness, sum)
write_csv(missingness, "red_knots_missingness_audit.csv")

cat("Frozen available-response red knots:", nrow(knots), "periods,", sum(response_counts), "observed trait values; mask", mask_hash, "\n")
