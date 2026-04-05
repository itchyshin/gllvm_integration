## ============================================================
## Red knot: six-trait model
##
## Response traits:
##   - mass
##   - gizzard
##   - BMR_W
##   - activity
##   - feeding
##
## Fixed effects:
##   - trait-specific intercepts only
##
## Model grid:
##   - d_B = 0, 1, 2
##   - d_W = 0, 1, 2
##
## where d = 0 means diagonal-only covariance at that level
## ============================================================

library(readr)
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
dat <- read_csv(here("data", "bird", "knot_data.csv"), show_col_types = FALSE) %>%
  dplyr::select(-any_of("Unnamed: 0"))

## ------------------------------------------------------------
## 2) IDs and variables
## ------------------------------------------------------------
traits_use <- c("mass", "gizzard", "BMR_W", "activity", "feeding", "exploration")

squeeze01 <- function(x, eps = 0.001) {
  ifelse(is.na(x), NA_real_, pmin(pmax(x, eps), 1 - eps))
}

dat <- dat %>%
  mutate(
    RNR       = factor(RNR),
    year      = factor(year),
    replicate = factor(replicate),
    sex       = factor(sex),
    obs_ID    = interaction(RNR, year, replicate, drop = TRUE, sep = "_"),
    activity  = qlogis(squeeze01(activity)),
    feeding   = qlogis(squeeze01(feeding)),
    exploration = qlogis(squeeze01(exploration))
  )

## ------------------------------------------------------------
## 3) Long format
## ------------------------------------------------------------
df_long <- dat %>%
  dplyr::select(RNR, sex, year, replicate, obs_ID, all_of(traits_use)) %>%
  pivot_longer(
    cols = all_of(traits_use),
    names_to = "trait",
    values_to = "value"
  ) %>%
  mutate(
    trait = factor(trait, levels = traits_use)
  ) %>%
  filter(!is.na(value)) %>%
  group_by(trait) %>%
  mutate(
    value_z = as.numeric(scale(value))
  ) %>%
  ungroup()

cat("\nTrait-level sample sizes:\n")
print(df_long %>% count(trait, name = "n_rows"))


# models


# m11 <- glmmTMB(
#   value_z ~ 0 + trait +
#     rr(0 + trait | RNR, d = 1) +
#     diag(0 + trait | RNR) +
#     rr(0 + trait | obs_ID, d = 1) +
#     diag(0 + trait | obs_ID),
#   dispformula = ~ 0,
#   REML = TRUE,
#   data = df_long,
#   control = glmmTMBControl(
#     start_method = list(method = "res", jitter.sd = 0.2),
#     optCtrl = list(iter.max = 1e5, eval.max = 1e5)
#   )
# )
# 
# summary(m11)

# m11_REML <- update(
#   m11,
#   REML = TRUE,
#   control = glmmTMBControl(
#     #start_method = list(method = "res", jitter.sd = 0.2),
#     optCtrl = list(iter.max = 1e5, eval.max = 1e5))
# )
# 
# summary(m11_REML)

# m11_REML <- update(
#   m11,
#   REML = TRUE,
#   control = glmmTMBControl(
#     start_method = list(method = "res"), #, jitter.sd = 0.2),
#     optCtrl = list(iter.max = 1e5, eval.max = 1e5))
# )
# 
# summary(m11_REML)
# 
# m11_REML <- update(
#   m11,
#   REML = TRUE,
#   control = glmmTMBControl(
#     start_method = list(method = "res", jitter.sd = 0.2),
#     optCtrl = list(iter.max = 1e5, eval.max = 1e5))
# )
# 
# summary(m11_REML)

## ------------------------------------------------------------
## 4) Helpers: formula builder and model fitting
## ------------------------------------------------------------
build_formula_txt <- function(d_B, d_W) {
  fixed_part <- "0 + trait"
  
  between_part <- if (d_B == 0) {
    "diag(0 + trait | RNR)"
  } else {
    paste0(
      "rr(0 + trait | RNR, d = ", d_B, ") + ",
      "diag(0 + trait | RNR)"
    )
  }
  
  within_part <- if (d_W == 0) {
    "diag(0 + trait | obs_ID)"
  } else {
    paste0(
      "rr(0 + trait | obs_ID, d = ", d_W, ") + ",
      "diag(0 + trait | obs_ID)"
    )
  }
  
  paste("value_z ~", fixed_part, "+", between_part, "+", within_part)
}

fit_one_model <- function(d_B, d_W, data) {
  form_txt <- build_formula_txt(d_B, d_W)
  form <- as.formula(form_txt)
  
  message("Fitting model: d_B = ", d_B, ", d_W = ", d_W)
  
  fit <- try(
    glmmTMB(
      formula = form,
      dispformula = ~ 0,
      family = gaussian(),
      data = data,
      #REML = FALSE,
      control = glmmTMBControl(
        start_method = list(method = "res", jitter.sd = 0.2),
        optCtrl = list(iter.max = 1e5, eval.max = 1e5)
        ## optionally:
        ## , start_method = list(method = "res", jitter.sd = 0.1)
      )
    ),
    silent = TRUE
  )
  
  if (inherits(fit, "try-error")) return(NULL)
  fit
}

## ------------------------------------------------------------
## 5) Helpers: extract covariance blocks
## ------------------------------------------------------------
extract_blocks <- function(mod, group_name) {
  vc <- VarCorr(mod)$cond
  hits <- grep(paste0("^", group_name, "(\\.|$)"), names(vc))
  objs <- vc[hits]
  
  mats <- list()
  for (obj in objs) {
    if (is.matrix(obj)) {
      mats[[length(mats) + 1]] <- obj
    } else if (is.list(obj)) {
      mats2 <- obj[vapply(obj, is.matrix, logical(1))]
      mats <- c(mats, mats2)
    }
  }
  mats
}

sum_mats <- function(mats) {
  rn0 <- rownames(mats[[1]])
  cn0 <- colnames(mats[[1]])
  mats <- lapply(mats, function(M) as.matrix(M)[rn0, cn0, drop = FALSE])
  Reduce(`+`, mats)
}

is_diag_mat <- function(M, tol = 1e-10) {
  max(abs(M - diag(diag(M)))) < tol
}

split_shared_unique <- function(mats) {
  diag_flags <- vapply(mats, is_diag_mat, logical(1))
  shared_mats <- mats[!diag_flags]
  unique_mats <- mats[diag_flags]
  
  template <- mats[[1]]
  
  shared <- if (length(shared_mats) > 0) {
    sum_mats(shared_mats)
  } else {
    matrix(0, nrow(template), ncol(template), dimnames = dimnames(template))
  }
  
  unique <- if (length(unique_mats) > 0) {
    sum_mats(unique_mats)
  } else {
    matrix(0, nrow(template), ncol(template), dimnames = dimnames(template))
  }
  
  list(shared = shared, unique = unique)
}

extract_rr_results <- function(mod) {
  parts_B <- split_shared_unique(extract_blocks(mod, "RNR"))
  parts_W <- split_shared_unique(extract_blocks(mod, "obs_ID"))
  
  Sigma_B_shared <- parts_B$shared
  Sigma_B_unique <- parts_B$unique
  Sigma_W_shared <- parts_W$shared
  Sigma_W_unique <- parts_W$unique
  
  Sigma_B_total <- Sigma_B_shared + Sigma_B_unique
  Sigma_W_total <- Sigma_W_shared + Sigma_W_unique
  
  trait_names <- gsub("^trait", "", rownames(Sigma_B_total))
  
  dimnames(Sigma_B_shared) <- list(trait_names, trait_names)
  dimnames(Sigma_B_unique) <- list(trait_names, trait_names)
  dimnames(Sigma_W_shared) <- list(trait_names, trait_names)
  dimnames(Sigma_W_unique) <- list(trait_names, trait_names)
  dimnames(Sigma_B_total)  <- list(trait_names, trait_names)
  dimnames(Sigma_W_total)  <- list(trait_names, trait_names)
  
  R_B <- try(cov2cor(Sigma_B_total), silent = TRUE)
  if (inherits(R_B, "try-error")) R_B <- NULL
  R_W <- try(cov2cor(Sigma_W_total), silent = TRUE)
  if (inherits(R_W, "try-error")) R_W <- NULL
  
  list(
    traits = trait_names,
    Sigma_B_shared = Sigma_B_shared,
    Sigma_B_unique = Sigma_B_unique,
    Sigma_B_total  = Sigma_B_total,
    Sigma_W_shared = Sigma_W_shared,
    Sigma_W_unique = Sigma_W_unique,
    Sigma_W_total  = Sigma_W_total,
    R_B = R_B,
    R_W = R_W
  )
}

## ------------------------------------------------------------
## 6) Helpers: diagnostics for degenerate fits
## ------------------------------------------------------------
safe_offdiag <- function(M) {
  if (is.null(M)) return(numeric(0))
  M[upper.tri(M, diag = FALSE)]
}

fit_diagnostics <- function(mod, tiny_var_tol = 1e-6, extreme_cor_tol = 0.95) {
  out <- try(extract_rr_results(mod), silent = TRUE)
  
  if (inherits(out, "try-error")) {
    return(tibble(
      prop_zero_unique_B = NA_real_,
      prop_zero_unique_W = NA_real_,
      prop_tiny_total_B  = NA_real_,
      prop_tiny_total_W  = NA_real_,
      max_abs_cor_B      = NA_real_,
      max_abs_cor_W      = NA_real_,
      prop_extreme_cor_B = NA_real_,
      prop_extreme_cor_W = NA_real_,
      degenerate         = TRUE,
      extraction_failed  = TRUE
    ))
  }
  
  ub <- diag(out$Sigma_B_unique)
  uw <- diag(out$Sigma_W_unique)
  vb <- diag(out$Sigma_B_total)
  vw <- diag(out$Sigma_W_total)
  
  offB <- safe_offdiag(out$R_B)
  offW <- safe_offdiag(out$R_W)
  
  prop_zero_unique_B <- mean(ub < tiny_var_tol)
  prop_zero_unique_W <- mean(uw < tiny_var_tol)
  prop_tiny_total_B  <- mean(vb < tiny_var_tol)
  prop_tiny_total_W  <- mean(vw < tiny_var_tol)
  
  max_abs_cor_B <- if (length(offB) > 0) max(abs(offB), na.rm = TRUE) else NA_real_
  max_abs_cor_W <- if (length(offW) > 0) max(abs(offW), na.rm = TRUE) else NA_real_
  
  prop_extreme_cor_B <- if (length(offB) > 0) mean(abs(offB) > extreme_cor_tol, na.rm = TRUE) else 0
  prop_extreme_cor_W <- if (length(offW) > 0) mean(abs(offW) > extreme_cor_tol, na.rm = TRUE) else 0
  
  degenerate <- (
    prop_zero_unique_B > 0.5 ||
      prop_zero_unique_W > 0.5 ||
      prop_tiny_total_B  > 0.2 ||
      prop_tiny_total_W  > 0.2 ||
      prop_extreme_cor_B > 0.5 ||
      prop_extreme_cor_W > 0.5
  )
  
  tibble(
    prop_zero_unique_B = prop_zero_unique_B,
    prop_zero_unique_W = prop_zero_unique_W,
    prop_tiny_total_B  = prop_tiny_total_B,
    prop_tiny_total_W  = prop_tiny_total_W,
    max_abs_cor_B      = max_abs_cor_B,
    max_abs_cor_W      = max_abs_cor_W,
    prop_extreme_cor_B = prop_extreme_cor_B,
    prop_extreme_cor_W = prop_extreme_cor_W,
    degenerate         = degenerate,
    extraction_failed  = FALSE
  )
}

## ------------------------------------------------------------
## 7) Fit all d_B x d_W combinations
## ------------------------------------------------------------
rank_grid <- tidyr::expand_grid(
  d_B = 0:2,
  d_W = 0:2
)

fits <- purrr::pmap(rank_grid, ~ fit_one_model(..1, ..2, df_long))

model_table <- rank_grid %>%
  mutate(
    fit = fits,
    converged = map_lgl(fit, ~ !is.null(.x) && isTRUE(.x$sdr$pdHess)),
    AIC = map_dbl(fit, ~ if (is.null(.x)) Inf else AIC(.x)),
    logLik = map_dbl(fit, ~ if (is.null(.x)) NA_real_ else as.numeric(logLik(.x))),
    npar = map_dbl(fit, ~ if (is.null(.x)) NA_real_ else attr(logLik(.x), "df"))
  )

diag_tbl <- purrr::map_dfr(
  model_table$fit,
  ~ if (is.null(.x)) {
    tibble(
      prop_zero_unique_B = NA_real_,
      prop_zero_unique_W = NA_real_,
      prop_tiny_total_B  = NA_real_,
      prop_tiny_total_W  = NA_real_,
      max_abs_cor_B      = NA_real_,
      max_abs_cor_W      = NA_real_,
      prop_extreme_cor_B = NA_real_,
      prop_extreme_cor_W = NA_real_,
      degenerate         = TRUE,
      extraction_failed  = TRUE
    )
  } else {
    fit_diagnostics(.x)
  }
)

model_table <- bind_cols(model_table, diag_tbl) %>%
  arrange(AIC)

cat("\n============================================================\n")
cat("MODEL COMPARISON TABLE\n")
cat("============================================================\n")
print(
  model_table %>%
    select(
      d_B, d_W, converged, AIC, logLik, npar,
      degenerate,
      prop_zero_unique_B, prop_zero_unique_W,
      prop_tiny_total_B, prop_tiny_total_W,
      max_abs_cor_B, max_abs_cor_W,
      prop_extreme_cor_B, prop_extreme_cor_W
    )
)

## ------------------------------------------------------------
## 8) Best-AIC model and best non-degenerate model
## ------------------------------------------------------------
best_AIC_row <- model_table %>%
  filter(converged) %>%
  slice(1)

best_nondeg_row <- model_table %>%
  filter(converged, !degenerate) %>%
  slice(1)

cat("\n============================================================\n")
cat("BEST CONVERGED MODEL BY AIC\n")
cat("============================================================\n")
print(best_AIC_row %>% select(d_B, d_W, AIC, degenerate))

cat("\n============================================================\n")
cat("BEST CONVERGED NON-DEGENERATE MODEL\n")
cat("============================================================\n")
print(best_nondeg_row %>% select(d_B, d_W, AIC, degenerate))

## choose preferred model
if (nrow(best_nondeg_row) > 0) {
  chosen_row <- best_nondeg_row
  cat("\nUsing best non-degenerate converged model.\n")
} else {
  chosen_row <- best_AIC_row
  cat("\nNo non-degenerate converged model found; using best AIC model.\n")
}

fit_best <- chosen_row$fit[[1]]

cat("\n============================================================\n")
cat("CHOSEN MODEL\n")
cat("============================================================\n")
print(chosen_row %>% select(d_B, d_W, AIC, degenerate))

cat("\n============================================================\n")
cat("MODEL SUMMARY\n")
cat("============================================================\n")
print(summary(fit_best))

## ------------------------------------------------------------
## 9) Extract covariance/correlation for chosen model
## ------------------------------------------------------------
res_best <- extract_rr_results(fit_best)

Sigma_B_shared <- res_best$Sigma_B_shared
Sigma_B_unique <- res_best$Sigma_B_unique
Sigma_W_shared <- res_best$Sigma_W_shared
Sigma_W_unique <- res_best$Sigma_W_unique
Sigma_B_total  <- res_best$Sigma_B_total
Sigma_W_total  <- res_best$Sigma_W_total
R_B            <- res_best$R_B
R_W            <- res_best$R_W

cat("\n============================================================\n")
cat("CHOSEN MODEL: BETWEEN-INDIVIDUAL SHARED COVARIANCE\n")
cat("============================================================\n")
print(round(Sigma_B_shared, 3))

cat("\n============================================================\n")
cat("CHOSEN MODEL: BETWEEN-INDIVIDUAL UNIQUE VARIANCES\n")
cat("============================================================\n")
print(round(diag(Sigma_B_unique), 3))

cat("\n============================================================\n")
cat("CHOSEN MODEL: BETWEEN-INDIVIDUAL TOTAL COVARIANCE\n")
cat("============================================================\n")
print(round(Sigma_B_total, 3))

cat("\n============================================================\n")
cat("CHOSEN MODEL: WITHIN-INDIVIDUAL SHARED COVARIANCE\n")
cat("============================================================\n")
print(round(Sigma_W_shared, 3))

cat("\n============================================================\n")
cat("CHOSEN MODEL: WITHIN-INDIVIDUAL UNIQUE VARIANCES\n")
cat("============================================================\n")
print(round(diag(Sigma_W_unique), 3))

cat("\n============================================================\n")
cat("CHOSEN MODEL: WITHIN-INDIVIDUAL TOTAL COVARIANCE\n")
cat("============================================================\n")
print(round(Sigma_W_total, 3))

cat("\n============================================================\n")
cat("CHOSEN MODEL: BETWEEN-INDIVIDUAL CORRELATION MATRIX\n")
cat("============================================================\n")
if (is.null(R_B)) {
  cat("Not available.\n")
} else {
  print(round(R_B, 3))
}

cat("\n============================================================\n")
cat("CHOSEN MODEL: WITHIN-INDIVIDUAL CORRELATION MATRIX\n")
cat("============================================================\n")
if (is.null(R_W)) {
  cat("Not available.\n")
} else {
  print(round(R_W, 3))
}

cat("\n============================================================\n")
cat("CHOSEN MODEL: FIXED EFFECTS\n")
cat("============================================================\n")
print(fixef(fit_best)$cond)

## ------------------------------------------------------------
## 10) Repeatabilities for chosen model
## ------------------------------------------------------------
trait_repeatability <- tibble(
  trait = rownames(Sigma_B_total),
  var_between = diag(Sigma_B_total),
  var_within  = diag(Sigma_W_total),
  repeatability = diag(Sigma_B_total) / (diag(Sigma_B_total) + diag(Sigma_W_total))
)

cat("\n============================================================\n")
cat("CHOSEN MODEL: TRAIT-SPECIFIC REPEATABILITIES\n")
cat("============================================================\n")
print(trait_repeatability)

## ------------------------------------------------------------
## 11) Tidy pairwise correlation tables for chosen model
## ------------------------------------------------------------
tidy_cor <- function(COR, level_name) {
  if (is.null(COR)) return(tibble())
  as.data.frame(as.table(COR)) %>%
    rename(trait1 = Var1, trait2 = Var2, correlation = Freq) %>%
    mutate(level = level_name) %>%
    filter(as.character(trait1) < as.character(trait2)) %>%
    arrange(desc(abs(correlation)))
}

cor_between_tbl <- tidy_cor(R_B, "between")
cor_within_tbl  <- tidy_cor(R_W, "within")

cat("\n============================================================\n")
cat("CHOSEN MODEL: TOP BETWEEN-INDIVIDUAL CORRELATIONS\n")
cat("============================================================\n")
print(cor_between_tbl)

cat("\n============================================================\n")
cat("CHOSEN MODEL: TOP WITHIN-INDIVIDUAL CORRELATIONS\n")
cat("============================================================\n")
print(cor_within_tbl)

## ------------------------------------------------------------
## 12) Optional save outputs
## ------------------------------------------------------------
# write.csv(model_table %>% select(-fit), "six_trait_model_grid.csv", row.names = FALSE)
# write.csv(as.data.frame(Sigma_B_total), "Sigma_B_total.csv")
# write.csv(as.data.frame(Sigma_W_total), "Sigma_W_total.csv")
# write.csv(as.data.frame(R_B), "R_B.csv")
# write.csv(as.data.frame(R_W), "R_W.csv")
# write.csv(trait_repeatability, "trait_repeatability.csv", row.names = FALSE)
# write.csv(cor_between_tbl, "cor_between_tbl.csv", row.names = FALSE)
# write.csv(cor_within_tbl, "cor_within_tbl.csv", row.names = FALSE)

## ============================================================
## Visualisation + bootstrap for chosen six-trait model
## All plotted point estimates = bootstrap medians
## ============================================================

library(dplyr)
library(tidyr)
library(tibble)
library(glmmTMB)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(ggforce)
library(parallel)
library(stringr)

## ------------------------------------------------------------
## 1) Extract model components robustly
## ------------------------------------------------------------
extract_blocks <- function(mod, group_name) {
  vc <- VarCorr(mod)$cond
  hits <- grep(paste0("^", group_name, "(\\.|$)"), names(vc))
  objs <- vc[hits]
  
  mats <- list()
  for (obj in objs) {
    if (is.matrix(obj)) {
      mats[[length(mats) + 1]] <- obj
    } else if (is.list(obj)) {
      mats2 <- obj[vapply(obj, is.matrix, logical(1))]
      mats <- c(mats, mats2)
    }
  }
  mats
}

sum_mats <- function(mats) {
  rn0 <- rownames(mats[[1]])
  cn0 <- colnames(mats[[1]])
  mats <- lapply(mats, function(M) as.matrix(M)[rn0, cn0, drop = FALSE])
  Reduce(`+`, mats)
}

is_diag_mat <- function(M, tol = 1e-10) {
  max(abs(M - diag(diag(M)))) < tol
}

split_shared_unique <- function(mats) {
  diag_flags <- vapply(mats, is_diag_mat, logical(1))
  shared_mats <- mats[!diag_flags]
  unique_mats <- mats[diag_flags]
  
  template <- mats[[1]]
  
  shared <- if (length(shared_mats) > 0) {
    sum_mats(shared_mats)
  } else {
    matrix(0, nrow(template), ncol(template), dimnames = dimnames(template))
  }
  
  unique <- if (length(unique_mats) > 0) {
    sum_mats(unique_mats)
  } else {
    matrix(0, nrow(template), ncol(template), dimnames = dimnames(template))
  }
  
  list(shared = shared, unique = unique)
}

extract_integration_results <- function(mod) {
  parts_B <- split_shared_unique(extract_blocks(mod, "RNR"))
  parts_W <- split_shared_unique(extract_blocks(mod, "obs_ID"))
  
  Sigma_B_shared <- parts_B$shared
  Sigma_B_unique <- parts_B$unique
  Sigma_W_shared <- parts_W$shared
  Sigma_W_unique <- parts_W$unique
  
  Sigma_B_total <- Sigma_B_shared + Sigma_B_unique
  Sigma_W_total <- Sigma_W_shared + Sigma_W_unique
  
  trait_names <- gsub("^trait", "", rownames(Sigma_B_total))
  dimnames(Sigma_B_shared) <- list(trait_names, trait_names)
  dimnames(Sigma_B_unique) <- list(trait_names, trait_names)
  dimnames(Sigma_W_shared) <- list(trait_names, trait_names)
  dimnames(Sigma_W_unique) <- list(trait_names, trait_names)
  dimnames(Sigma_B_total)  <- list(trait_names, trait_names)
  dimnames(Sigma_W_total)  <- list(trait_names, trait_names)
  
  Cor_B <- cov2cor(Sigma_B_total)
  Cor_W <- cov2cor(Sigma_W_total)
  
  eig_B <- eigen(Sigma_B_shared, symmetric = TRUE)
  eig_W <- eigen(Sigma_W_shared, symmetric = TRUE)
  
  loading_B <- eig_B$vectors[, 1]
  loading_W <- eig_W$vectors[, 1]
  
  if (sum(loading_B) < 0) loading_B <- -loading_B
  if (sum(loading_W) < 0) loading_W <- -loading_W
  
  names(loading_B) <- trait_names
  names(loading_W) <- trait_names
  
  V_B_total  <- diag(Sigma_B_total)
  V_W_total  <- diag(Sigma_W_total)
  V_B_shared <- diag(Sigma_B_shared)
  V_W_shared <- diag(Sigma_W_shared)
  
  idx_tbl <- tibble(
    trait = trait_names,
    var_B_total  = V_B_total,
    var_W_total  = V_W_total,
    var_B_shared = V_B_shared,
    var_W_shared = V_W_shared,
    Rt   = V_B_total / (V_B_total + V_W_total),
    c2_B = V_B_shared / V_B_total,
    c2_W = V_W_shared / V_W_total,
    loading_B = loading_B,
    loading_W = loading_W
  )
  
  list(
    traits = trait_names,
    Sigma_B_shared = Sigma_B_shared,
    Sigma_B_unique = Sigma_B_unique,
    Sigma_B_total  = Sigma_B_total,
    Sigma_W_shared = Sigma_W_shared,
    Sigma_W_unique = Sigma_W_unique,
    Sigma_W_total  = Sigma_W_total,
    Cor_B = Cor_B,
    Cor_W = Cor_W,
    idx   = idx_tbl
  )
}

res_best <- extract_integration_results(fit_best)

## ------------------------------------------------------------
## 2) Empirical scores for axis plots
## ------------------------------------------------------------
make_axis_scores <- function(df_long, res_obj,
                             id_var = "RNR",
                             obs_var = "obs_ID",
                             trait_var = "trait",
                             value_var = "value_z") {
  
  axis_B <- res_obj$idx$loading_B
  axis_W <- res_obj$idx$loading_W
  traits <- res_obj$traits
  
  df_B <- df_long %>%
    group_by(.data[[id_var]], .data[[trait_var]]) %>%
    summarise(val = mean(.data[[value_var]], na.rm = TRUE), .groups = "drop") %>%
    mutate(!!trait_var := factor(.data[[trait_var]], levels = traits)) %>%
    pivot_wider(names_from = .data[[trait_var]], values_from = val) %>%
    mutate(across(all_of(traits), ~ ifelse(is.na(.x), 0, .x)))
  
  X_B <- as.matrix(df_B[, traits, drop = FALSE])
  score_B <- as.numeric(X_B %*% axis_B)
  
  scores_B <- df_B %>%
    transmute(
      RNR = .data[[id_var]],
      score = score_B
    )
  
  df_dev <- df_long %>%
    group_by(.data[[id_var]], .data[[trait_var]]) %>%
    mutate(dev = .data[[value_var]] - mean(.data[[value_var]], na.rm = TRUE)) %>%
    ungroup()
  
  df_W <- df_dev %>%
    select(all_of(c(id_var, obs_var, trait_var)), dev) %>%
    mutate(!!trait_var := factor(.data[[trait_var]], levels = traits)) %>%
    pivot_wider(
      id_cols = all_of(c(id_var, obs_var)),
      names_from = .data[[trait_var]],
      values_from = dev
    ) %>%
    mutate(across(all_of(traits), ~ ifelse(is.na(.x), 0, .x)))
  
  X_W <- as.matrix(df_W[, traits, drop = FALSE])
  score_W <- as.numeric(X_W %*% axis_W)
  
  scores_W <- df_W %>%
    transmute(
      RNR = .data[[id_var]],
      obs_ID = .data[[obs_var]],
      score = score_W
    )
  
  list(scores_B = scores_B, scores_W = scores_W)
}

scores_best <- make_axis_scores(df_long, res_best)

## ------------------------------------------------------------
## 3) Parametric bootstrap
## ------------------------------------------------------------
bootstrap_integration_ci <- function(fit, data, n_boot = 200,
                                     n_cores = max(1, parallel::detectCores() - 1),
                                     seed = 42) {
  set.seed(seed)
  cat(sprintf("Starting parametric bootstrap with %d iterations on %d cores...\n",
              n_boot, n_cores))
  
  base_res <- extract_integration_results(fit)
  traits <- base_res$traits
  
  ut_idx_B <- upper.tri(base_res$Cor_B, diag = FALSE)
  pair_names_B <- paste0(
    rownames(base_res$Cor_B)[row(base_res$Cor_B)[ut_idx_B]], "_",
    colnames(base_res$Cor_B)[col(base_res$Cor_B)[ut_idx_B]]
  )
  
  ut_idx_W <- upper.tri(base_res$Cor_W, diag = FALSE)
  pair_names_W <- paste0(
    rownames(base_res$Cor_W)[row(base_res$Cor_W)[ut_idx_W]], "_",
    colnames(base_res$Cor_W)[col(base_res$Cor_W)[ut_idx_W]]
  )
  
  resp_var <- all.vars(formula(fit))[1]
  sim_responses <- simulate(fit, nsim = n_boot)
  
  base_loadB <- base_res$idx$loading_B
  base_loadW <- base_res$idx$loading_W
  
  cl <- makeCluster(n_cores)
  on.exit(stopCluster(cl), add = TRUE)
  
  clusterExport(
    cl,
    varlist = c("extract_blocks", "sum_mats", "is_diag_mat",
                "split_shared_unique", "extract_integration_results",
                "fit", "data", "resp_var", "sim_responses",
                "ut_idx_B", "ut_idx_W", "base_loadB", "base_loadW"),
    envir = environment()
  )
  clusterEvalQ(cl, { library(glmmTMB); library(tibble) })
  
  boot_list <- parLapply(cl, seq_len(n_boot), function(i) {
    boot_data <- data
    boot_data[[resp_var]] <- sim_responses[[i]]
    
    fit_b <- try(update(fit, data = boot_data), silent = TRUE)
    if (inherits(fit_b, "try-error")) return(NULL)
    
    res_b <- try(extract_integration_results(fit_b), silent = TRUE)
    if (inherits(res_b, "try-error")) return(NULL)
    
    loadB <- res_b$idx$loading_B
    loadW <- res_b$idx$loading_W
    
    if (sum(loadB * base_loadB, na.rm = TRUE) < 0) loadB <- -loadB
    if (sum(loadW * base_loadW, na.rm = TRUE) < 0) loadW <- -loadW
    
    c(
      cor_B = res_b$Cor_B[ut_idx_B],
      cor_W = res_b$Cor_W[ut_idx_W],
      Rt    = res_b$idx$Rt,
      c2_B  = res_b$idx$c2_B,
      c2_W  = res_b$idx$c2_W,
      loadB = loadB,
      loadW = loadW
    )
  })
  
  boot_list <- Filter(Negate(is.null), boot_list)
  success_rate <- length(boot_list) / n_boot
  cat(sprintf("Bootstrap finished. Successful convergence: %.1f%%\n",
              success_rate * 100))
  
  boot_mat <- do.call(rbind, boot_list)
  
  col_names <- c(
    paste0("cor_B_", pair_names_B),
    paste0("cor_W_", pair_names_W),
    paste0("Rt_", traits),
    paste0("c2B_", traits),
    paste0("c2W_", traits),
    paste0("loadB_", traits),
    paste0("loadW_", traits)
  )
  colnames(boot_mat) <- col_names
  
  point_est <- c(
    base_res$Cor_B[ut_idx_B],
    base_res$Cor_W[ut_idx_W],
    base_res$idx$Rt,
    base_res$idx$c2_B,
    base_res$idx$c2_W,
    base_res$idx$loading_B,
    base_res$idx$loading_W
  )
  
  tibble(
    Parameter = col_names,
    Estimate  = point_est,
    Median    = apply(boot_mat, 2, median, na.rm = TRUE),
    CI_lower  = apply(boot_mat, 2, quantile, probs = 0.025, na.rm = TRUE),
    CI_upper  = apply(boot_mat, 2, quantile, probs = 0.975, na.rm = TRUE)
  )
}

boot_results <- bootstrap_integration_ci(
  fit = fit_best,
  data = df_long,
  n_boot = 200,
  seed = 42
)

## ------------------------------------------------------------
## 4) Plotting helpers
## ------------------------------------------------------------

build_panel_A <- function(res_obj, score_obj, boot_results = NULL) {
  dfA <- res_obj$idx %>%
    select(trait) %>%
    mutate(trait = factor(trait, levels = trait))
  
  if (!is.null(boot_results)) {
    medA <- boot_results %>%
      filter(grepl("^loadB_", Parameter)) %>%
      mutate(trait = sub("^loadB_", "", Parameter)) %>%
      select(trait, Median, CI_lower, CI_upper)
    
    dfA <- left_join(dfA, medA, by = "trait") %>%
      mutate(trait = factor(trait, levels = trait[order(Median)]))
  } else {
    dfA <- res_obj$idx %>%
      select(trait, loading_B) %>%
      rename(Median = loading_B) %>%
      mutate(trait = factor(trait, levels = trait[order(Median)]))
  }
  
  p_load <- ggplot(dfA, aes(x = Median, y = trait)) +
    geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
    {if (!is.null(boot_results)) geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper),
                                                height = 0.12, linewidth = 0.7)} +
    geom_point(size = 3) +
    labs(
      title = "A) Between-individual dominant axis",
      subtitle = "Points = bootstrap medians; bars = 95% bootstrap CIs",
      x = "Loading", y = NULL
    ) +
    theme_bw()
  
  p_score <- ggplot(score_obj$scores_B, aes(x = score)) +
    geom_histogram(bins = 25, fill = "grey70", colour = "white") +
    labs(x = "Individual score on between axis", y = "Count") +
    theme_bw()
  
  p_load / p_score + plot_layout(heights = c(2.2, 1))
}

build_panel_B <- function(res_obj, score_obj, boot_results = NULL) {
  dfB <- res_obj$idx %>%
    select(trait) %>%
    mutate(trait = factor(trait, levels = trait))
  
  if (!is.null(boot_results)) {
    medB <- boot_results %>%
      filter(grepl("^loadW_", Parameter)) %>%
      mutate(trait = sub("^loadW_", "", Parameter)) %>%
      select(trait, Median, CI_lower, CI_upper)
    
    dfB <- left_join(dfB, medB, by = "trait") %>%
      mutate(trait = factor(trait, levels = trait[order(Median)]))
  } else {
    dfB <- res_obj$idx %>%
      select(trait, loading_W) %>%
      rename(Median = loading_W) %>%
      mutate(trait = factor(trait, levels = trait[order(Median)]))
  }
  
  p_load <- ggplot(dfB, aes(x = Median, y = trait)) +
    geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
    {if (!is.null(boot_results)) geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper),
                                                height = 0.12, linewidth = 0.7)} +
    geom_point(size = 3) +
    labs(
      title = "B) Within-individual dominant axis",
      subtitle = "Points = bootstrap medians; bars = 95% bootstrap CIs",
      x = "Loading", y = NULL
    ) +
    theme_bw()
  
  p_score <- ggplot(score_obj$scores_W, aes(x = score)) +
    geom_histogram(bins = 25, fill = "grey70", colour = "white") +
    labs(x = "Occasion score on within axis", y = "Count") +
    theme_bw()
  
  p_load / p_score + plot_layout(heights = c(2.2, 1))
}

build_panel_C_ellipse <- function(boot_results, trait_levels) {
  
  parse_trait_pair <- function(pair_string, trait_levels) {
    levs <- trait_levels[order(nchar(trait_levels), decreasing = TRUE)]
    
    for (t1 in levs) {
      prefix <- paste0(t1, "_")
      if (startsWith(pair_string, prefix)) {
        t2 <- sub(paste0("^", t1, "_"), "", pair_string)
        if (t2 %in% trait_levels) {
          return(c(t1, t2))
        }
      }
    }
    c(NA_character_, NA_character_)
  }
  
  cor_data <- boot_results %>%
    filter(grepl("^cor_", Parameter)) %>%
    mutate(
      Level = sub("^cor_([BW])_.*", "\\1", Parameter),
      PairString = sub("^cor_[BW]_", "", Parameter),
      Significant = ifelse(CI_lower > 0 | CI_upper < 0, "Yes", "No")
    )
  
  parsed_pairs <- t(vapply(
    cor_data$PairString,
    parse_trait_pair,
    FUN.VALUE = character(2),
    trait_levels = trait_levels
  ))
  
  cor_data <- cor_data %>%
    mutate(
      Trait1 = parsed_pairs[, 1],
      Trait2 = parsed_pairs[, 2]
    ) %>%
    filter(!is.na(Trait1), !is.na(Trait2))
  
  df_B <- cor_data %>%
    filter(Level == "B") %>%
    mutate(
      X_fac = factor(Trait2, levels = trait_levels),
      Y_fac = factor(Trait1, levels = rev(trait_levels))
    )
  
  df_W <- cor_data %>%
    filter(Level == "W") %>%
    mutate(
      X_fac = factor(Trait1, levels = trait_levels),
      Y_fac = factor(Trait2, levels = rev(trait_levels))
    )
  
  df_plot <- bind_rows(df_B, df_W) %>%
    mutate(
      x_num = as.numeric(X_fac),
      y_num = as.numeric(Y_fac),
      angle = ifelse(Median > 0, pi/4, -pi/4),
      a = 0.5 / 1.1,
      b = pmax((1 - abs(Median)) / 2.2, 0.001)
    )
  
  ggplot(df_plot) +
    geom_ellipse(aes(
      x0 = x_num, y0 = y_num, a = a, b = b, angle = angle,
      fill = Median, colour = Significant, linewidth = Significant
    )) +
    geom_text(
      aes(
        x = x_num, y = y_num,
        label = ifelse(Significant == "Yes", "*", "")
      ),
      size = 5, fontface = "bold", colour = "black", vjust = 0.75
    ) +
    scale_fill_gradient2(
      low = "#E46755", mid = "white", high = "#6D9EC1",
      limits = c(-1, 1), name = "Corr"
    ) +
    scale_color_manual(values = c("Yes" = "black", "No" = "grey75"), guide = "none") +
    scale_linewidth_manual(values = c("Yes" = 0.7, "No" = 0.25), guide = "none") +
    scale_x_continuous(
      breaks = seq_along(trait_levels),
      labels = trait_levels,
      expand = c(0, 0.5)
    ) +
    scale_y_continuous(
      breaks = seq_along(trait_levels),
      labels = rev(trait_levels),
      expand = c(0, 0.5)
    ) +
    labs(
      title = "C) Trait correlations",
      subtitle = "Ellipses = bootstrap medians; \\black border and * = 95% CI excludes 0",
      x = NULL, y = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid.major = element_line(colour = "grey95", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      aspect.ratio = 1
    )
}

build_panel_D_ci <- function(boot_results, trait_levels) {
  df_D <- boot_results %>%
    filter(grepl("^(Rt|c2B|c2W)_", Parameter)) %>%
    mutate(
      Metric = case_when(
        grepl("^Rt_", Parameter)  ~ "Repeatability (Rt)",
        grepl("^c2B_", Parameter) ~ "Between communality (c²_B)",
        grepl("^c2W_", Parameter) ~ "Within communality (c²_W)"
      ),
      Trait = sub("^[A-Za-z0-9]+_", "", Parameter)
    ) %>%
    mutate(
      Metric = factor(
        Metric,
        levels = c("Repeatability (Rt)",
                   "Between communality (c²_B)",
                   "Within communality (c²_W)")
      ),
      Trait = factor(Trait, levels = rev(trait_levels))
    )
  
  ggplot(df_D, aes(x = Median, y = Trait, colour = Metric, shape = Metric, group = Metric)) +
    geom_errorbarh(
      aes(xmin = CI_lower, xmax = CI_upper),
      height = 0,
      linewidth = 1.1,
      alpha = 0.5,
      position = position_dodge(width = 0.6)
    ) +
    geom_point(
      size = 3.2,
      position = position_dodge(width = 0.6)
    ) +
    coord_cartesian(xlim = c(0, 1)) +
    scale_x_continuous(breaks = seq(0, 1, 0.25)) +
    labs(
      title = "D) Trait-level integration indices",
      subtitle = "Points = bootstrap medians; bars = 95% bootstrap CIs",
      x = "Index value",
      y = NULL
    ) +
    theme_bw() +
    theme(
      legend.position = "bottom",
      legend.title = element_blank(),
      panel.grid.minor = element_blank()
    )
}

## ------------------------------------------------------------
## 5) Build final plots
## ------------------------------------------------------------
trait_levels <- res_best$traits

pA <- build_panel_A(res_best, scores_best, boot_results = boot_results)
pB <- build_panel_B(res_best, scores_best, boot_results = boot_results)
pC <- build_panel_C_ellipse(boot_results, trait_levels)
pD <- build_panel_D_ci(boot_results, trait_levels)

(pA | pB) / (pC | pD)