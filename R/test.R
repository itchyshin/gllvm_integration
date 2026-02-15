library(MASS)
library(Matrix)
library(dplyr)
library(tidyr)
library(glmmTMB)

library(ggplot2)
library(ggrepel)
library(patchwork)

set.seed(42)

# ============================================================
# 1) Setup Parameters
# ============================================================
n_ind    <- 100
n_obs    <- 5
n_traits <- 10
K        <- 2

# Variance components (set to taste)
v_ind <- 0.7   # between-individual marginal variance (avg)
v_e   <- 0.35  # within-individual marginal variance (avg)

# Measurement error SDs (trait-specific): heteroskedastic residuals
me_sd <- seq(0.08, 0.45, length.out = n_traits)
names(me_sd) <- paste0("B", 1:n_traits)
v_me <- mean(me_sd^2)

cat("Approx overall repeatability (using avg ME): ",
    round(v_ind / (v_ind + v_e + v_me), 3),
    "\n", sep = "")

# ============================================================
# 2) Helper: build a PD covariance from a factor model
#    Sigma = Lambda %*% Psi %*% t(Lambda) + diag(u)
#    then rescale so mean(diag(Sigma)) ~= target_var
# ============================================================
make_factor_cov <- function(Lambda, psi, u, target_var, jitter = 1e-6) {
  stopifnot(is.matrix(Lambda))
  stopifnot(length(psi) == ncol(Lambda))
  stopifnot(length(u)   == nrow(Lambda))
  
  Psi <- diag(psi, ncol(Lambda), ncol(Lambda))
  Sigma_raw <- Lambda %*% Psi %*% t(Lambda) + diag(u)
  
  # rescale to target average marginal variance
  sc <- target_var / mean(diag(Sigma_raw))
  Sigma_raw <- Sigma_raw * sc
  
  # enforce PD
  Sigma_pd <- as.matrix(nearPD(Sigma_raw + diag(jitter, nrow(Sigma_raw)))$mat)
  Sigma_pd
}

# ============================================================
# 3) BETWEEN-individual covariance (heterogeneous loadings)
#    - Ensure some traits load strongly (long arrows)
#    - Some weakly (short arrows)
#    - Some mostly unique variance (tiny arrows)
#    ALSO: keep it away from ±1 correlations.
# ============================================================
Lambda_B <- matrix(0, n_traits, K)

# Factor 1: strong +/- split (but not insane)
Lambda_B[c(1,2), 1] <- c(-1.00, -0.70)   # strong negative
Lambda_B[c(7,8), 1] <- c( 0.90,  0.60)   # strong positive
Lambda_B[c(9,10),1] <- c( 0.35,  0.25)   # moderate

# Factor 2: different cluster; include a couple weak/tiny
Lambda_B[c(3,4,5),2] <- c(0.85, 0.55, 0.25)  # strong -> weak
Lambda_B[6,2]        <- -0.15                 # weak negative
Lambda_B[8,2]        <-  0.08                 # tiny cross-loading
Lambda_B[10,2]       <- -0.05                 # tiny cross-loading

psi_B <- c(0.9, 0.5)

# Unique variances: make some traits mostly unique -> shorter arrows
u_B <- c(
  0.25, 0.30, 0.25, 0.22, 0.35,
  0.70, 0.22, 0.30, 0.40, 0.65
)

cov_ind <- make_factor_cov(Lambda_B, psi_B, u_B, target_var = v_ind)

# ============================================================
# 4) WITHIN-individual covariance (different pattern, weaker)
# ============================================================
Lambda_W <- matrix(0, n_traits, K)

# Within Factor 1: weaker version, and NOT identical
Lambda_W[c(1,2), 1] <- c(-0.45, -0.30)
Lambda_W[c(7,8), 1] <- c( 0.35,  0.20)
Lambda_W[c(9,10),1] <- c( 0.10,  0.05)

# Within Factor 2: shift emphasis + sign flip
Lambda_W[c(3,4), 2] <- c(0.40, 0.25)
Lambda_W[5, 2]      <- -0.20
Lambda_W[6, 2]      <-  0.05
Lambda_W[10,2]      <-  0.15

psi_W <- c(0.45, 0.25)

# More unique variance -> weaker/patchier within corr
u_W <- c(0.45, 0.45, 0.40, 0.42, 0.55, 0.60, 0.45, 0.55, 0.50, 0.55)

cov_e <- make_factor_cov(Lambda_W, psi_W, u_W, target_var = v_e)

# ============================================================
# 5) Simulate hierarchical data:
#    ID effect + occasion effect + measurement error
# ============================================================
ind_intercepts <- mvrnorm(n_ind, mu = rep(0, n_traits), Sigma = cov_ind)

df_list <- lapply(1:n_ind, function(i) {
  occ_resid <- mvrnorm(n_obs, mu = rep(0, n_traits), Sigma = cov_e)
  ind_data  <- sweep(occ_resid, 2, ind_intercepts[i, ], "+")
  
  # trait-specific measurement error (independent across traits)
  meas_err <- matrix(
    rnorm(n_obs * n_traits, mean = 0, sd = rep(me_sd, each = n_obs)),
    nrow = n_obs, ncol = n_traits, byrow = FALSE
  )
  
  ind_data_me <- ind_data + meas_err
  data.frame(ID = i, obs = 1:n_obs, ind_data_me)
})

df <- bind_rows(df_list)
colnames(df)[3:(n_traits + 2)] <- paste0("B", 1:n_traits)

df_long <- df %>%
  pivot_longer(cols = starts_with("B"), names_to = "trait", values_to = "value") %>%
  mutate(
    trait  = factor(trait, levels = paste0("B", 1:n_traits)),
    ID     = factor(ID),
    obs_ID = factor(paste(ID, obs, sep = "_"))
  )

# ============================================================
# 6) Fit rr() model with trait-specific residual SDs
#    - add a robust optimizer control so it converges
# ============================================================
fit2 <- glmmTMB(
  value ~ 0 + trait +
    rr(0 + trait | ID,     d = 2) +
    rr(0 + trait | obs_ID, d = 2),
  dispformula = ~ 0 + trait,
  data = df_long,
  REML = FALSE,
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1e5, eval.max = 1e5)
  )
)

print(summary(fit2))

#########################
# checking what d to take
#########################

# Function to check all combinations of d for between and within levels
check_dimensions_grid <- function(df_long, d_max = 4) {
  # Create a grid of all combinations
  d_grid <- expand.grid(d_between = 1:d_max, d_within = 1:d_max)
  results_list <- list()
  
  for(i in 1:nrow(d_grid)) {
    db <- d_grid$d_between[i]
    dw <- d_grid$d_within[i]
    
    message(sprintf("Fitting: Between-d = %d, Within-d = %d", db, dw))
    
    fit_d <- try(glmmTMB(
      value ~ 0 + trait +
        rr(0 + trait | ID,     d = db) +
        rr(0 + trait | obs_ID, d = dw),
      dispformula = ~ 0 + trait,
      data = df_long,
      REML = FALSE, # Use ML for AIC comparison of different fixed/random structures
      control = glmmTMBControl(optCtrl = list(iter.max = 1e4, eval.max = 1e4))
    ), silent = TRUE)
    
    if(!inherits(fit_d, "try-error")) {
      results_list[[i]] <- data.frame(
        d_between = db, 
        d_within = dw, 
        AIC = AIC(fit_d),
        BIC = BIC(fit_d),
        converged = TRUE
      )
    } else {
      results_list[[i]] <- data.frame(
        d_between = db, d_within = dw, AIC = NA, BIC = NA, converged = FALSE
      )
    }
  }
  
  return(do.call(rbind, results_list))
}

# Run the grid search
d_results <- check_dimensions_grid(df_long, d_max = 4)

# Find the best combination (lowest AIC)
best_model <- d_results[which.min(d_results$AIC), ]
print(d_results)
print(best_model)

# > print(d_results)
# d_between d_within      AIC      BIC converged
# 1          1        1 13445.96 13706.65      TRUE
# 2          2        1 13085.13 13404.47      TRUE
# 3          3        1 12861.84 13233.32      TRUE
# 4          4        1       NA       NA      TRUE
# 5          1        2 13440.95 13760.29      TRUE
# 6          2        2 13083.11 13461.11      TRUE
# 7          3        2       NA       NA      TRUE
# 8          4        2       NA       NA      TRUE
# 9          1        3       NA       NA      TRUE
# 10         2        3       NA       NA      TRUE
# 11         3        3 12852.00 13334.28      TRUE
# 12         4        3       NA       NA      TRUE
# 13         1        4       NA       NA      TRUE
# 14         2        4       NA       NA      TRUE
# 15         3        4       NA       NA      TRUE
# 16         4        4       NA       NA      TRUE
# > print(best_model)
# d_between d_within   AIC      BIC converged
# 11         3        3 12852 13334.28      TRUE


# ============================================================
# 7) Extract variance components + ICCs
# ============================================================
vc <- VarCorr(fit2)

cor_between <- attr(vc$cond$ID, "correlation")
cor_within  <- attr(vc$cond$obs_ID, "correlation")

V_between <- diag(vc$cond$ID);    names(V_between) <- rownames(vc$cond$ID)
V_within  <- diag(vc$cond$obs_ID);names(V_within)  <- rownames(vc$cond$obs_ID)

# robust mapper: match traits like "traitB1" with coef names like "B1" (or vice versa)
.map_disp_to_traits2 <- function(disp_coefs, traits) {
  nm <- names(disp_coefs)
  if (is.null(nm)) stop("dispersion coefficients have no names")
  
  # try matching directly
  out <- disp_coefs[traits]
  if (!anyNA(out)) return(out)
  
  # try removing 'trait' from traits
  traits_no_prefix <- gsub("^trait", "", traits)
  out2 <- disp_coefs[traits_no_prefix]
  if (!anyNA(out2)) {
    names(out2) <- traits
    return(out2)
  }
  
  # try adding 'trait' to coef names
  nm_trait <- paste0("trait", nm)
  disp2 <- disp_coefs
  names(disp2) <- nm_trait
  out3 <- disp2[traits]
  if (!anyNA(out3)) return(out3)
  
  stop(
    "Could not align dispersion coefficients to trait names.\n",
    "Trait levels: ", paste(traits, collapse = ", "), "\n",
    "Disp coef names: ", paste(nm, collapse = ", ")
  )
}

# usage:
disp_coefs <- fixef(fit2)$disp
disp_aligned <- .map_disp_to_traits2(disp_coefs, traits)

resid_sd_by_trait <- exp(disp_aligned)
V_resid_by_trait  <- resid_sd_by_trait^2
names(V_resid_by_trait) <- traits

icc  <- V_between / (V_between + V_within)
icc2 <- V_between / (V_between + V_within + V_resid_by_trait)

icc_df <- tibble(
  Trait = traits,
  ICC   = as.numeric(icc),
  ICC2  = as.numeric(icc2)
) %>%
  arrange(desc(ICC)) %>%
  mutate(Trait = factor(Trait, levels = rev(Trait)))

# ============================================================
# 8) Plotting
#    Key fix: arrow scaling must use VECTOR length (sqrt(PC1^2+PC2^2))
# ============================================================
get_ord_plot <- function(cor_mat, blup_mat, title_str) {
  
  pca <- prcomp(cor_mat, center = TRUE, scale. = FALSE)
  rot <- pca$rotation[, 1:2, drop = FALSE]  # traits x 2
  
  load_df <- as.data.frame(rot)
  load_df$Trait <- rownames(load_df)
  names(load_df)[1:2] <- c("L1", "L2")
  
  scores <- as.matrix(blup_mat) %*% rot
  scores_df <- as.data.frame(scores)
  colnames(scores_df) <- c("S1", "S2")
  
  # scale arrows to fit the score cloud, preserving RELATIVE lengths
  max_score_r <- max(sqrt(scores_df$S1^2 + scores_df$S2^2), na.rm = TRUE)
  max_load_r  <- max(sqrt(load_df$L1^2 + load_df$L2^2), na.rm = TRUE)
  arrow_mult  <- 0.90 * max_score_r / max_load_r
  
  ggplot() +
    geom_point(data = scores_df, aes(x = S1, y = S2),
               alpha = 0.18, color = "grey60", size = 1.2) +
    geom_segment(
      data = load_df,
      aes(x = 0, y = 0, xend = L1 * arrow_mult, yend = L2 * arrow_mult),
      arrow = arrow(length = unit(0.20, "cm")),
      linewidth = 0.7, color = "black"
    ) +
    ggrepel::geom_text_repel(
      data = load_df,
      aes(x = L1 * arrow_mult, y = L2 * arrow_mult, label = Trait),
      fontface = "bold", size = 3.5, box.padding = 0.4
    ) +
    labs(title = title_str, x = "Factor 1 (Std)", y = "Factor 2 (Std)") +
    theme_bw() +
    theme(panel.grid.minor = element_blank()) +
    coord_equal()
}

re <- ranef(fit2)$cond
pA <- get_ord_plot(cor_between, re$ID,     "A) Standardized Individual Ordination")
pB <- get_ord_plot(cor_within,  re$obs_ID, "B) Standardized Observation Ordination")

# Panel C: combined correlation heatmap (upper=between, lower=within)
combined_cor <- cor_between
combined_cor[lower.tri(combined_cor)] <- cor_within[lower.tri(cor_within)]
diag(combined_cor) <- 1

cor_long <- as.data.frame(as.table(combined_cor))
names(cor_long) <- c("Trait1", "Trait2", "Corr")

pC <- ggplot(cor_long, aes(x = Trait1, y = Trait2, fill = Corr)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#E46755", mid = "white", high = "#6D9EC1",
                       limits = c(-1, 1), name = "Corr") +
  geom_text(aes(label = sprintf("%.2f", Corr)), size = 2.6) +
  labs(
    title = "C) Trait Correlations (Between vs Within)",
    subtitle = "Upper Right: Between-individual | Lower Left: Within-individual",
    x = NULL, y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    panel.grid = element_blank()
  )

pD <- ggplot(icc_df, aes(y = Trait)) +
  geom_segment(aes(x = 0, xend = ICC), color = "grey85", linewidth = 1.0) +
  geom_point(aes(x = ICC2), color = "red",   size = 3, shape = 17, alpha = 0.9,
             position = position_nudge(y = 0.12)) +
  geom_point(aes(x = ICC),  color = "black", size = 3, shape = 16) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
  labs(
    title = "D) Behavioral Repeatability (ICC)",
    subtitle = "Black: ICC | Red: ICC2 (incl. residual)",
    x = "Proportion of Variance", y = NULL
  ) +
  theme_bw()

(pA | pB) / (pC | pD)


######
library(glmmTMB)

# robust mapper: match traits like "traitB1" with coef names like "B1" (or vice versa)
.map_disp_to_traits2 <- function(disp_coefs, traits) {
  nm <- names(disp_coefs)
  if (is.null(nm)) stop("dispersion coefficients have no names")
  
  # try matching directly
  out <- disp_coefs[traits]
  if (!anyNA(out)) return(out)
  
  # try removing 'trait' from traits
  traits_no_prefix <- gsub("^trait", "", traits)
  out2 <- disp_coefs[traits_no_prefix]
  if (!anyNA(out2)) {
    names(out2) <- traits
    return(out2)
  }
  
  # try adding 'trait' to coef names
  nm_trait <- paste0("trait", nm)
  disp2 <- disp_coefs
  names(disp2) <- nm_trait
  out3 <- disp2[traits]
  if (!anyNA(out3)) return(out3)
  
  stop(
    "Could not align dispersion coefficients to trait names.\n",
    "Trait levels: ", paste(traits, collapse = ", "), "\n",
    "Disp coef names: ", paste(nm, collapse = ", ")
  )
}

# ---- extractor: compute correlations + ICC from a fitted model ----
extract_corr_icc <- function(mod) {
  
  vc <- VarCorr(mod)
  
  cor_between <- attr(vc$cond$ID, "correlation")
  cor_within  <- attr(vc$cond$obs_ID, "correlation")
  
  V_between <- diag(vc$cond$ID);     names(V_between) <- rownames(vc$cond$ID)
  V_within  <- diag(vc$cond$obs_ID); names(V_within)  <- rownames(vc$cond$obs_ID)
  
  traits <- names(V_between)
  
  # residual SDs per trait (dispersion)
  disp_coefs <- fixef(mod)$disp
  disp_aligned <- .map_disp_to_traits2(disp_coefs, traits)
  resid_sd <- exp(disp_aligned)
  V_resid  <- resid_sd^2
  names(V_resid) <- traits
  
  icc  <- V_between / (V_between + V_within)
  icc2 <- V_between / (V_between + V_within + V_resid)
  
  list(
    traits = traits,
    cor_between = cor_between,
    cor_within  = cor_within,
    icc  = icc,
    icc2 = icc2
  )
}

# ---- bootstrap ----
boot_corr_icc <- function(fit2, B = 200, seed = 1, verbose = TRUE) {
  
  set.seed(seed)
  
  base <- extract_corr_icc(fit2)
  traits <- base$traits
  Tn <- length(traits)
  
  # upper-triangle indexing for correlation matrices
  ut <- upper.tri(matrix(0, Tn, Tn), diag = FALSE)
  n_ut <- sum(ut)
  
  corB_mat <- matrix(NA_real_, B, n_ut)
  corW_mat <- matrix(NA_real_, B, n_ut)
  
  colnames(corB_mat) <- colnames(corW_mat) <- {
    idx <- which(ut, arr.ind = TRUE)
    paste0(traits[idx[,1]], "__", traits[idx[,2]])
  }
  
  icc_mat  <- matrix(NA_real_, B, Tn, dimnames = list(NULL, traits))
  icc2_mat <- matrix(NA_real_, B, Tn, dimnames = list(NULL, traits))
  
  # get the model frame once, and identify the response column name robustly
  dat0 <- model.frame(fit2)
  resp_name <- names(dat0)[1]   # response is first column in model.frame()
  n0 <- nrow(dat0)
  
  for (b in 1:B) {
    if (verbose && b %% 20 == 0) message("bootstrap ", b, "/", B)
    
    # simulate new response
    ysim <- simulate(fit2, nsim = 1)[[1]]
    if (is.data.frame(ysim)) ysim <- ysim[[1]]
    ysim <- as.numeric(ysim)
    
    if (length(ysim) != n0) {
      warning("Simulated response length mismatch at b=", b, "; skipping")
      next
    }
    
    dat_b <- dat0
    dat_b[[resp_name]] <- ysim
    
    # refit
    fb <- try(update(fit2, data = dat_b), silent = TRUE)
    if (inherits(fb, "try-error")) next
    
    # extract
    eb <- try(extract_corr_icc(fb), silent = TRUE)
    if (inherits(eb, "try-error")) next
    
    corB_mat[b, ] <- eb$cor_between[ut]
    corW_mat[b, ] <- eb$cor_within[ut]
    icc_mat[b, ]  <- eb$icc[traits]
    icc2_mat[b, ] <- eb$icc2[traits]
  }
  
  list(
    base = base,
    corB = corB_mat,
    corW = corW_mat,
    icc  = icc_mat,
    icc2 = icc2_mat
  )
}

# ---- summarize to 95% CI ----
summ_ci <- function(x, probs = c(0.025, 0.5, 0.975)) {
  out <- apply(x, 2, function(v) {
    v <- v[is.finite(v)]
    if (length(v) < 10) return(c(lwr=NA_real_, med=NA_real_, upr=NA_real_))
    qs <- quantile(v, probs = probs, na.rm = TRUE, names = FALSE)
    c(lwr = qs[1], med = qs[2], upr = qs[3])
  })
  as.data.frame(t(out))
}

# ---- run ----
boot <- boot_corr_icc(fit2, B = 200, seed = 123)

icc_ci  <- summ_ci(boot$icc)
icc2_ci <- summ_ci(boot$icc2)

corB_ci <- summ_ci(boot$corB)
corW_ci <- summ_ci(boot$corW)

icc_ci
icc2_ci
corB_ci
corW_ci

# 
# ### alterantive 
# 
# library(gllvm)
# library(ggplot2)
# library(patchwork)
# library(corrplot)
# library(reshape2)
# 
# # 1. Fit the Model
# # num.lv = 2 models the within-individual correlation (plasticity)
# # row.eff = "random" models the between-individual correlation (syndrome)
# fit_gllvm <- gllvm(y = y_matrix, 
#                    dr = row_ids, 
#                    family = "gaussian", 
#                    num.lv = 2, 
#                    row.eff = "random")
# 
# # 2. Extract Correlation Matrices
# # Within-individual correlation (Residual correlation from LVs)
# # getResidualCor returns the matrix directly, no $ operator needed
# cor_within_gllvm <- getResidualCor(fit_gllvm) 
# 
# # Between-individual correlation
# # In gllvm, if row.eff="random" is used with a single ID, 
# # it assumes a structured intercept. To get the between-trait 
# # correlation at the individual level, we look at the row parameters.
# # If using multiple LVs at the row level, use getPredCov(fit_gllvm).
# cor_ind_gllvm <- diag(10) # Default placeholder if row effects are univariate intercepts
# 
# # --- PANEL A & B: ORDINATION ---
# # gllvm uses 'theta' for trait loadings on latent variables
# loadings_within <- as.data.frame(fit_gllvm$params$theta[, 1:2])
# colnames(loadings_within) <- c("PC1", "PC2")
# loadings_within$Trait <- colnames(y_matrix)
# 
# # Latent Variable scores (within-individual deviations)
# scores_within <- as.data.frame(fit_gllvm$lvs[, 1:2])
# colnames(scores_within) <- c("PC1", "PC2")
# 
# p_b_gllvm <- ggplot() +
#   geom_point(data = scores_within, aes(x = PC1, y = PC2), alpha = 0.2, color = "grey60") +
#   geom_segment(data = loadings_within, aes(x = 0, y = 0, xend = PC1, yend = PC2), 
#                arrow = arrow(length = unit(0.2, "cm")), color = "black") +
#   geom_text_repel(data = loadings_within, aes(x = PC1, y = PC2, label = Trait), fontface = "bold") +
#   labs(title = "B) Within-Ind Ordination (GLLVM)") + theme_bw()
# 
# # --- PANEL D: ICC (Repeatability) ---
# # Between-individual variance (sigma from row effects)
# var_ind <- fit_gllvm$params$sigma[1]^2 
# # Within-individual variance (phi^2 is the trait-specific residual variance)
# var_resid <- fit_gllvm$params$phi^2 
# 
# icc_vals <- var_ind / (var_ind + var_resid)
# icc_vals2 <- var_ind / (var_ind + var_resid + rowSums(fit_gllvm$params$theta^2))
# 
# icc_df <- data.frame(Trait = colnames(y_matrix), ICC = as.numeric(icc_vals), ICC2 = as.numeric(icc_vals2)) %>% 
#   arrange(desc(ICC))
# icc_df$Trait <- factor(icc_df$Trait, levels = rev(icc_df$Trait))
# 
# p_d_gllvm <- ggplot(icc_df, aes(x = Trait)) +
#   geom_segment(aes(x = Trait, xend = Trait, y = 0, yend = ICC), color = "grey80") +
#   geom_point(aes(y = ICC), size = 3, color = "black") + 
#   geom_point(aes(y = ICC2), size = 3, color = "red") +   
#   coord_flip() + ylim(0, 1) +
#   labs(title = "D) GLLVM Repeatability", subtitle = "Black: ICC | Red: ICC2", y = "Proportion of Variance") +
#   theme_bw()
# 
# # Combine plots using patchwork
# # (Note: p_a and p_c would be generated similarly using the extracted matrices)
# (p_b_gllvm | p_d_gllvm)