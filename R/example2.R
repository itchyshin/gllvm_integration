## ============================================================
## Red knot: between- and within-individual trait correlations
## Two-level reduced-rank GLLVM in glmmTMB
## ============================================================

## Packages
library(readr)
library(tidyverse)
library(dplyr)
library(tidyr)
library(tibble)
library(glmmTMB)
library(purrr)
library(stringr)
library(here)

## ------------------------------------------------------------
## 1) Read data
## ------------------------------------------------------------
dat <- read_csv(here("data","bird","knot_data.csv"), show_col_types = FALSE)

## remove accidental index column if present
dat <- dat %>% select(-any_of("Unnamed: 0"))

## quick checks
stopifnot(all(c("RNR","year","replicate",
                "gizzard","mass","MassBMR","BMR_W","activity","feeding") %in% names(dat)))

## ------------------------------------------------------------
## 2) Define occasion ID and choose traits
## ------------------------------------------------------------
traits_use <- c("gizzard", "mass", "MassBMR", "BMR_W", "activity", "feeding")

dat <- dat %>%
  mutate(
    RNR       = factor(RNR),
    year      = factor(year),
    replicate = factor(replicate),
    sex       = factor(sex),
    obs_ID    = interaction(RNR, year, replicate, drop = TRUE, sep = "_")
  )

## ------------------------------------------------------------
## 3) Optional transform for proportions
##    activity/feeding are proportions and include some zeros.
##    A mild logit transform after squeezing often behaves better.
##    If you prefer pure z-scoring on the raw scale, comment this out.
## ------------------------------------------------------------
squeeze01 <- function(x, eps = 0.001) {
  ifelse(is.na(x), NA_real_, pmin(pmax(x, eps), 1 - eps))
}

dat <- dat %>%
  mutate(
    activity = qlogis(squeeze01(activity)),
    feeding  = qlogis(squeeze01(feeding))
  )

## ------------------------------------------------------------
## 4) Long format
##    Missing trait values are allowed: glmmTMB will use observed rows.
## ------------------------------------------------------------
df_long <- dat %>%
  select(RNR, sex, year, replicate, obs_ID, all_of(traits_use)) %>%
  pivot_longer(
    cols = all_of(traits_use),
    names_to = "trait",
    values_to = "value"
  ) %>%
  mutate(
    trait = factor(trait, levels = traits_use)
  ) %>%
  filter(!is.na(value))

## ------------------------------------------------------------
## 5) Standardize within trait
##    This matches the manuscript recommendation for numerical stability.
## ------------------------------------------------------------
df_long <- df_long %>%
  group_by(trait) %>%
  mutate(
    value_z = as.numeric(scale(value))
  ) %>%
  ungroup()

## quick overview of trait-level sample sizes
trait_n <- df_long %>%
  count(trait, name = "n_rows")
print(trait_n)

## ------------------------------------------------------------
## 6) Fit a grid of candidate reduced-rank models
## ------------------------------------------------------------
fit_one_model <- function(d_B, d_W, data) {
  message("Fitting model: d_B = ", d_B, ", d_W = ", d_W)
  
  fit <- try(
    glmmTMB(
      value_z ~ 0 + trait +
        rr(0 + trait | RNR,    d = d_B) +
        diag(0 + trait | RNR) +
        rr(0 + trait | obs_ID, d = d_W) +
        diag(0 + trait | obs_ID),
      dispformula = ~ 0,
      family = gaussian(),
      data = data,
      control = glmmTMBControl(
        optCtrl = list(iter.max = 1e5, eval.max = 1e5),
        start_method = list(method = "res", jitter.sd = 0.1)
      )
    ),
    silent = TRUE
  )
  
  if (inherits(fit, "try-error")) return(NULL)
  fit
}

rank_grid <- tidyr::expand_grid(d_B = 1:3, d_W = 1:3)

fits <- purrr::pmap(rank_grid, ~ fit_one_model(..1, ..2, df_long))

model_table <- rank_grid %>%
  mutate(
    fit = fits,
    converged = map_lgl(fit, ~ !is.null(.x) && isTRUE(.x$sdr$pdHess)),
    AIC = map_dbl(fit, ~ if (is.null(.x)) Inf else AIC(.x))
  ) %>%
  arrange(AIC)

print(model_table)

## choose best converged model
best_row <- model_table %>%
  filter(converged) %>%
  slice(1)

if (nrow(best_row) == 0) {
  stop("No converged model found in the rank grid.")
}

fit_best <- best_row$fit[[1]]
print(summary(fit_best))

## ------------------------------------------------------------
## 7) Helper: reconstruct covariance matrix for a grouping factor
##
## In glmmTMB, multiple random-effect terms for the same grouping factor
## may appear as multiple covariance blocks in VarCorr(). We sum them.
## For this model that means:
##   Sigma_B = rr(ID)   + diag(ID)
##   Sigma_W = rr(obs)  + diag(obs)
## ------------------------------------------------------------
sum_vc_mats <- function(vc_group) {
  ## vc_group is usually a list of variance-covariance matrices
  mats <- vc_group
  
  ## if already a single matrix
  if (is.matrix(mats)) {
    return(mats)
  }
  
  ## otherwise keep only matrix-like elements
  mats <- mats[vapply(mats, is.matrix, logical(1))]
  
  if (length(mats) == 0) {
    stop("No covariance matrices found for this grouping factor.")
  }
  
  ## make sure names align
  rn0 <- rownames(mats[[1]])
  cn0 <- colnames(mats[[1]])
  
  mats <- lapply(mats, function(M) {
    M[rn0, cn0, drop = FALSE]
  })
  
  Reduce(`+`, mats)
}

## ------------------------------------------------------------
## 8) Extract between- and within-individual covariance matrices
## ------------------------------------------------------------
vc <- VarCorr(fit_best)

## Depending on glmmTMB version, these are usually in vc$cond$RNR and vc$cond$obs_ID
Sigma_B <- sum_vc_mats(vc$cond$RNR)
Sigma_W <- sum_vc_mats(vc$cond$obs_ID)

R_B <- cov2cor(Sigma_B)
R_W <- cov2cor(Sigma_W)

cat("\nBest model ranks:\n")
print(best_row %>% select(d_B, d_W, AIC))

cat("\nBetween-individual covariance matrix (Sigma_B):\n")
print(round(Sigma_B, 3))

cat("\nWithin-individual covariance matrix (Sigma_W):\n")
print(round(Sigma_W, 3))

cat("\nBetween-individual correlation matrix (R_B):\n")
print(round(R_B, 3))

cat("\nWithin-individual correlation matrix (R_W):\n")
print(round(R_W, 3))

## ------------------------------------------------------------
## 9) Convert correlation matrices to tidy pairwise tables
## ------------------------------------------------------------
tidy_cor <- function(COR, level_name) {
  as.data.frame(as.table(COR)) %>%
    rename(trait1 = Var1, trait2 = Var2, correlation = Freq) %>%
    mutate(level = level_name) %>%
    filter(as.character(trait1) < as.character(trait2)) %>%
    arrange(desc(abs(correlation)))
}

cor_between_tbl <- tidy_cor(R_B, "between")
cor_within_tbl  <- tidy_cor(R_W, "within")

cat("\nTop between-individual correlations:\n")
print(cor_between_tbl)

cat("\nTop within-individual correlations:\n")
print(cor_within_tbl)

## ------------------------------------------------------------
## 10) Trait-specific repeatability on the standardized scale
##     R_t = Sigma_B(tt) / [Sigma_B(tt) + Sigma_W(tt)]
## ------------------------------------------------------------
trait_repeatability <- tibble(
  trait = rownames(Sigma_B),
  var_between = diag(Sigma_B),
  var_within  = diag(Sigma_W),
  repeatability = diag(Sigma_B) / (diag(Sigma_B) + diag(Sigma_W))
)

cat("\nTrait-specific repeatabilities:\n")
print(trait_repeatability)

## ------------------------------------------------------------
## 11) Optional: save outputs
## ------------------------------------------------------------
#write_csv(as.data.frame(Sigma_B) %>% rownames_to_column("trait"),
#           "Sigma_between.csv")
# write_csv(as.data.frame(Sigma_W) %>% rownames_to_column("trait"),
#           "Sigma_within.csv")
# write_csv(as.data.frame(R_B) %>% rownames_to_column("trait"),
#           "Cor_between.csv")
# write_csv(as.data.frame(R_W) %>% rownames_to_column("trait"),
#           "Cor_within.csv")
# write_csv(cor_between_tbl, "pairwise_correlations_between.csv")
# write_csv(cor_within_tbl,  "pairwise_correlations_within.csv")
# write_csv(trait_repeatability, "trait_repeatability.csv")