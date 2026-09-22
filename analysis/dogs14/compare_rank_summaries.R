#!/usr/bin/env Rscript

# How much do the substantive targets move between the AIC and BIC leaders?
# Both candidates use the identical 14-score, 900-record observation design.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage: compare_rank_summaries.R grid-dir output-dir")
grid <- args[[1L]]
out <- args[[2L]]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
low <- readRDS(file.path(grid, "B1_W1.fit.rds"))$matrices
high <- readRDS(file.path(grid, "B3_W3.fit.rds"))$matrices
if (!identical(rownames(low$B), rownames(high$B))) stop("Trait order mismatch.")
traits <- rownames(low$B)
indices <- function(m) data.frame(
  trait = rownames(m$B),
  repeatability = diag(m$B)/(diag(m$B)+diag(m$W)),
  c_B2 = diag(m$B_shared)/diag(m$B),
  c_W2 = diag(m$W_shared)/diag(m$W)
)
i1 <- indices(low)
i3 <- indices(high)
index <- merge(i1, i3, by = "trait", suffixes = c("_B1W1", "_B3W3"), sort = FALSE)
for (nm in c("repeatability", "c_B2", "c_W2")) {
  index[[paste0("delta_", nm)]] <-
    index[[paste0(nm, "_B3W3")]] - index[[paste0(nm, "_B1W1")]]
}
pair <- which(upper.tri(low$B), arr.ind = TRUE)
pairwise <- data.frame(trait_1 = traits[pair[, 1]], trait_2 = traits[pair[, 2]])
for (lev in c("B", "W")) {
  pairwise[[paste0("rho_", lev, "_B1W1")]] <- stats::cov2cor(low[[lev]])[pair]
  pairwise[[paste0("rho_", lev, "_B3W3")]] <- stats::cov2cor(high[[lev]])[pair]
  pairwise[[paste0("delta_rho_", lev)]] <-
    pairwise[[paste0("rho_", lev, "_B3W3")]] -
    pairwise[[paste0("rho_", lev, "_B1W1")]]
}
pairwise$contrast_B1W1 <- pairwise$rho_B_B1W1 - pairwise$rho_W_B1W1
pairwise$contrast_B3W3 <- pairwise$rho_B_B3W3 - pairwise$rho_W_B3W3
pairwise$delta_contrast <- pairwise$contrast_B3W3 - pairwise$contrast_B1W1
pairwise$contrast_sign_changed <- sign(pairwise$contrast_B1W1) != sign(pairwise$contrast_B3W3)
summarise <- function(x) c(max = max(abs(x)), median = stats::median(abs(x)))
summary <- rbind(
  data.frame(target = "B_correlation", t(summarise(pairwise$delta_rho_B))),
  data.frame(target = "W_correlation", t(summarise(pairwise$delta_rho_W))),
  data.frame(target = "B_minus_W_correlation", t(summarise(pairwise$delta_contrast))),
  data.frame(target = "repeatability", t(summarise(index$delta_repeatability))),
  data.frame(target = "between_communality", t(summarise(index$delta_c_B2))),
  data.frame(target = "within_communality", t(summarise(index$delta_c_W2)))
)
summary$contrast_sign_changes <- ifelse(summary$target == "B_minus_W_correlation",
                                        sum(pairwise$contrast_sign_changed), NA_integer_)
utils::write.csv(summary, file.path(out, "change_summary.csv"), row.names = FALSE)
utils::write.csv(index, file.path(out, "trait_indices.csv"), row.names = FALSE)
utils::write.csv(pairwise, file.path(out, "pairwise_comparison.csv"), row.names = FALSE)
print(summary, row.names = FALSE)
