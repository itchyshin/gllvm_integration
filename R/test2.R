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
n_obs    <- 10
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
    diag(0 + trait|ID) + 
   rr(0 + trait | obs_ID, d = 2) + 
    diag(0 + trait|obs_ID),
  dispformula = ~ 0,
  data = df_long,
  #REML = FALSE,
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1e5, eval.max = 1e5)
  )
)

print(summary(fit2))

# fit3 <- glmmTMB(
#   value ~ 0 + trait +
#     rr(0 + trait | ID,     d = 3) + 
#     rr(0 + trait | obs_ID, d = 3),
#   dispformula = ~ 0 + trait,
#   data = df_long,
#   #REML = FALSE,
#   control = glmmTMBControl(
#     optCtrl = list(iter.max = 1e5, eval.max = 1e5)
#   )
# )
# 
# print(summary(fit3))


# fit2b <- glmmTMB(
#   value ~ 0 + trait +
#     rr(0 + trait | ID,     d = 2) + diag(0 + trait|ID), #+ 
#     #rr(0 + trait | obs_ID, d = 3),
#   dispformula = ~ 0 + trait,
#   data = df_long,
#   #REML = FALSE,
#   control = glmmTMBControl(
#     optCtrl = list(iter.max = 1e5, eval.max = 1e5)
#   )
# )
# 
# print(summary(fit2b))

####

# =========================================
# TRUE correlations + comparison to fit2
# =========================================
library(glmmTMB)

# safe cov2cor
cov2cor_safe <- function(S) {
  S <- as.matrix(S)
  Dinv <- diag(1 / sqrt(diag(S)))
  Dinv %*% S %*% Dinv
}

offdiag_rmse <- function(A, B) {
  A <- as.matrix(A); B <- as.matrix(B)
  stopifnot(all(dim(A) == dim(B)))
  idx <- upper.tri(A, diag = FALSE)
  sqrt(mean((A[idx] - B[idx])^2))
}

# ---- 1) TRUE correlation matrices from the DGP ----
cor_B_true <- cov2cor_safe(cov_ind)
cor_W_true <- cov2cor_safe(cov_e)

# optional: set dimnames for readability
tr_names <- paste0("B", 1:ncol(cor_B_true))
dimnames(cor_B_true) <- list(tr_names, tr_names)
dimnames(cor_W_true) <- list(tr_names, tr_names)

# ---- 2) Extract estimated correlations from fit2 ----
vc <- VarCorr(fit2)

# These are the *total* correlations implied by each RE block
cor_B_hat <- attr(vc$cond$ID,     "correlation")
cor_W_hat <- attr(vc$cond$obs_ID, "correlation")

# Ensure they are in the same order as TRUE
# (glmmTMB uses 'traitB1' etc in your output; map to B1..B10)
# If needed, reorder here:
# ord <- match(paste0("traitB", 1:10), colnames(cor_B_hat))
# cor_B_hat <- cor_B_hat[ord, ord]
# cor_W_hat <- cor_W_hat[ord, ord]

# ---- 3) Accuracy (estimated vs TRUE) ----
cat("\nRMSE off-diagonals (Between): ", round(offdiag_rmse(cor_B_hat, cor_B_true), 3), "\n", sep="")
cat("RMSE off-diagonals (Within):  ", round(offdiag_rmse(cor_W_hat, cor_W_true), 3), "\n", sep="")

# ---- 4) Print side-by-side (optional quick sanity) ----
cat("\nTRUE Between corr:\n"); print(round(cor_B_true, 2))
cat("\nEST  Between corr (fit2):\n"); print(round(cor_B_hat, 2))

cat("\nTRUE Within corr:\n");  print(round(cor_W_true, 2))
cat("\nEST  Within corr (fit2):\n");  print(round(cor_W_hat, 2))

rmse_to_truth <- function(est_cor, true_cor) {
  est_cor  <- as.matrix(est_cor)
  true_cor <- as.matrix(true_cor)
  idx <- upper.tri(est_cor, diag = FALSE)
  sqrt(mean((est_cor[idx] - true_cor[idx])^2))
}

rmse_B <- rmse_to_truth(out$cor_between_tot, cor_B_true)
rmse_W <- rmse_to_truth(out$cor_within_tot,  cor_W_true)

cat("RMSE to truth (Between):", rmse_B, "\n")
cat("RMSE to truth (Within): ", rmse_W, "\n")

# fit2b <- glmmTMB(
#   value ~ 0 + trait +
#     rr(0 + trait | ID,     d = 2) + diag(0 + trait | ID) +
#     rr(0 + trait | obs_ID, d = 2) + diag(0 + trait | obs_ID),
#   dispformula = ~ 0 + trait,
#   data = df_long,
#   #REML = FALSE,
#   control = glmmTMBControl(
#     optCtrl = list(iter.max = 1e5, eval.max = 1e5)
#   )
# )
# 
# print(summary(fit2b))

# #########################
# # checking what d to take
# #########################
# 
# # Function to check all combinations of d for between and within levels
# check_dimensions_grid <- function(df_long, d_max = 4) {
#   # Create a grid of all combinations
#   d_grid <- expand.grid(d_between = 1:d_max, d_within = 1:d_max)
#   results_list <- list()
#   
#   for(i in 1:nrow(d_grid)) {
#     db <- d_grid$d_between[i]
#     dw <- d_grid$d_within[i]
#     
#     message(sprintf("Fitting: Between-d = %d, Within-d = %d", db, dw))
#     
#     fit_d <- try(glmmTMB(
#       value ~ 0 + trait +
#         rr(0 + trait | ID,     d = db) +
#         rr(0 + trait | obs_ID, d = dw),
#       dispformula = ~ 0 + trait,
#       data = df_long,
#       REML = FALSE, # Use ML for AIC comparison of different fixed/random structures
#       control = glmmTMBControl(optCtrl = list(iter.max = 1e4, eval.max = 1e4))
#     ), silent = TRUE)
#     
#     if(!inherits(fit_d, "try-error")) {
#       results_list[[i]] <- data.frame(
#         d_between = db, 
#         d_within = dw, 
#         AIC = AIC(fit_d),
#         BIC = BIC(fit_d),
#         converged = TRUE
#       )
#     } else {
#       results_list[[i]] <- data.frame(
#         d_between = db, d_within = dw, AIC = NA, BIC = NA, converged = FALSE
#       )
#     }
#   }
#   
#   return(do.call(rbind, results_list))
# }
# 
# # Run the grid search
# d_results <- check_dimensions_grid(df_long, d_max = 4)
# 
# # Find the best combination (lowest AIC)
# best_model <- d_results[which.min(d_results$AIC), ]
# print(d_results)
# print(best_model)

#####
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
# 1) ROBUST Extraction Function (Fixed mapping logic)
# ============================================================
.map_disp_to_traits2 <- function(disp_coefs, traits) {
  nm <- names(disp_coefs)
  
  # CASE 1: Perfect match
  out <- disp_coefs[traits]
  if (!anyNA(out)) return(out)
  
  # CASE 2: Remove 'trait' prefix from the input 'traits' vector
  # (e.g. traits are "traitB1", coefs are "B1")
  traits_no_prefix <- gsub("^trait", "", traits)
  out2 <- disp_coefs[traits_no_prefix]
  if (!anyNA(out2)) {
    names(out2) <- traits # rename back to original
    return(out2)
  }
  
  # CASE 3: Add 'trait' prefix to the Coef names
  # (e.g. traits are "B1", coefs are "traitB1")
  # This is the most likely fix for your error
  disp_coefs_stripped <- disp_coefs
  names(disp_coefs_stripped) <- gsub("^trait", "", nm)
  
  # Try matching stripped coef names against stripped traits
  out3 <- disp_coefs_stripped[traits_no_prefix]
  if (!anyNA(out3)) {
    names(out3) <- traits
    return(out3)
  }
  
  # Debugging info if it still fails
  print("Traits we want:")
  print(traits)
  print("Coef names we have:")
  print(nm)
  
  stop("Could not align dispersion coefficients. Check names above.")
}

extract_corr_icc <- function(mod) {
  vc <- VarCorr(mod)
  
  # VarCorr in glmmTMB automatically reconstructs the FULL 
  # correlation matrix from the reduced rank factors.
  # So if d=3, this matrix represents the full rank-3 covariance.
  cor_between <- attr(vc$cond$ID, "correlation")
  cor_within  <- attr(vc$cond$obs_ID, "correlation")
  
  V_between <- diag(vc$cond$ID);       names(V_between) <- rownames(vc$cond$ID)
  V_within  <- diag(vc$cond$obs_ID);   names(V_within)  <- rownames(vc$cond$obs_ID)
  traits    <- names(V_between)
  
  # Residual variance (Measurement Error / Dispersion)
  disp_coefs <- fixef(mod)$disp
  disp_aligned <- .map_disp_to_traits2(disp_coefs, traits)
  # glmmTMB dispersion is log(sigma), so we exp() to get sigma, then square for variance
  V_resid <- exp(disp_aligned)^2
  
  # Calculate ICCs using the full variance components
  icc  <- V_between / (V_between + V_within)
  icc2 <- V_between / (V_between + V_within + V_resid)
  
  list(
    traits = traits,
    cor_between = cor_between,
    cor_within = cor_within,
    icc = icc,
    icc2 = icc2
  )
}

# ============================================================
# 2) Generic Visualization Function (Unchanged & Correct)
# ============================================================
get_ord_plot <- function(cor_mat, blup_mat, title_str) {
  
  # 1. Perform PCA on the correlation matrix
  pca <- prcomp(cor_mat, center = TRUE, scale. = FALSE)
  
  # 2. Extract ONLY the first 2 dimensions for plotting
  rot <- pca$rotation[, 1:2, drop = FALSE] 
  
  # 3. Create Loading Data (Arrows)
  load_df <- as.data.frame(rot)
  load_df$Trait <- rownames(load_df)
  names(load_df)[1:2] <- c("L1", "L2")
  
  # 4. Project BLUPs
  scores <- as.matrix(blup_mat) %*% rot
  scores_df <- as.data.frame(scores)
  colnames(scores_df) <- c("S1", "S2")
  
  # 5. Dynamic Scaling
  max_score_r <- max(sqrt(scores_df$S1^2 + scores_df$S2^2), na.rm = TRUE)
  max_load_r  <- max(sqrt(load_df$L1^2 + load_df$L2^2), na.rm = TRUE)
  arrow_mult  <- 0.90 * max_score_r / max_load_r
  
  # 6. Plot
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

# ============================================================
# 3) EXECUTION
# ============================================================

# Assuming 'fit3' is your fitted glmmTMB model object
# stats <- extract_corr_icc(fit3)

# If you need to re-run the extraction:
stats <- extract_corr_icc(fit3)

# Now you can proceed with the plotting as before
re <- ranef(fit3)$cond
pA <- get_ord_plot(stats$cor_between, re$ID,     "A) Standardized Individual Ordination")
pB <- get_ord_plot(stats$cor_within,  re$obs_ID, "B) Standardized Observation Ordination")


# Correlation Heatmap (Panel C) - Visualizes FULL Matrix
# Combining Between (Upper) and Within (Lower)
combined_cor <- stats$cor_between
combined_cor[lower.tri(combined_cor)] <- stats$cor_within[lower.tri(stats$cor_within)]
diag(combined_cor) <- 1

cor_long <- as.data.frame(as.table(combined_cor))
names(cor_long) <- c("Trait1", "Trait2", "Corr")

pC <- ggplot(cor_long, aes(x = Trait1, y = Trait2, fill = Corr)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#E46755", mid = "white", high = "#6D9EC1",
                       limits = c(-1, 1), name = "Corr") +
  geom_text(aes(label = sprintf("%.2f", Corr)), size = 2.0) +
  labs(
    title = "C) Trait Correlations",
    subtitle = "Upper: Between-Ind | Lower: Within-Ind",
    x = NULL, y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    panel.grid = element_blank()
  )

# ICC Lollipop Plot (Panel D)
icc_df <- tibble(
  Trait = stats$traits,
  ICC   = as.numeric(stats$icc),
  ICC2  = as.numeric(stats$icc2)
) %>%
  arrange(desc(ICC)) %>%
  mutate(Trait = factor(Trait, levels = rev(Trait)))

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

# Assemble the 4 Panels
(pA | pB) / (pC | pD)

###########
library(glmmTMB)
library(dplyr)
library(plotly)

# ==============================================================================
# FUNCTION: viz_3d_interactive
# Purpose: Generates a rotatable 3D Biplot (PC1, PC2, PC3) for d=3 models
# ==============================================================================
viz_3d_interactive <- function(model, level = c("between", "within"), 
                               title_str = "3D Ordination") {
  
  level <- match.arg(level)
  vc <- VarCorr(model)
  
  # 1. Extract Correlation Matrix & BLUPs
  #    (glmmTMB reconstructs the full matrix even if d=3)
  if(level == "between") {
    cor_mat <- attr(vc$cond$ID, "correlation")
    blups   <- ranef(model)$cond$ID
    grp_lab <- "Individual ID"
    color_scale <- "Viridis" 
  } else {
    cor_mat <- attr(vc$cond$obs_ID, "correlation")
    blups   <- ranef(model)$cond$obs_ID
    grp_lab <- "Observation ID"
    color_scale <- "Plasma"
  }
  
  # 2. PCA for Orthogonal Axes
  #    We project the simulated syndrome onto the 3 dominant axes
  pca <- prcomp(cor_mat, center = TRUE, scale. = FALSE)
  
  # 3. Prepare Loadings (Arrows)
  loadings <- as.data.frame(pca$rotation[, 1:3])
  colnames(loadings) <- c("L1", "L2", "L3")
  loadings$Trait <- rownames(loadings)
  
  # 4. Prepare Scores (Dots)
  #    Project the BLUPs onto the PCA axes
  scores <- as.data.frame(as.matrix(blups) %*% pca$rotation[, 1:3])
  colnames(scores) <- c("S1", "S2", "S3")
  scores$ID <- rownames(scores)
  
  # 5. Dynamic Scaling
  #    Scale the arrows so they are visible relative to the cloud of points
  max_s <- max(abs(as.matrix(scores[, 1:3])))
  max_l <- max(abs(as.matrix(loadings[, 1:3])))
  mult  <- (max_s / max_l) * 0.9
  
  loadings_sc <- loadings
  loadings_sc[, 1:3] <- loadings[, 1:3] * mult
  
  # ============================================================================
  # BUILD INTERACTIVE PLOT
  # ============================================================================
  
  # A. Base Plot with Dots (The Cloud)
  fig <- plot_ly() %>%
    add_markers(
      data = scores, 
      x = ~S1, y = ~S2, z = ~S3,
      text = ~ID,
      hoverinfo = "text",
      marker = list(size = 3, color = ~S1, colorscale = color_scale, opacity = 0.6),
      name = grp_lab
    )
  
  # B. Add Trait Vectors (The "Arrows")
  #    We draw lines from (0,0,0) to the scaled loading coordinate
  for(i in 1:nrow(loadings_sc)) {
    fig <- fig %>% add_trace(
      x = c(0, loadings_sc$L1[i]),
      y = c(0, loadings_sc$L2[i]),
      z = c(0, loadings_sc$L3[i]),
      type = "scatter3d", 
      mode = "lines",
      line = list(color = "red", width = 5), # Thick red lines for traits
      showlegend = FALSE,
      hoverinfo = "none"
    ) 
  }
  
  # C. Add Labels at the tips of the arrows
  fig <- fig %>% add_text(
    data = loadings_sc,
    x = ~L1, y = ~L2, z = ~L3,
    text = ~Trait,
    textfont = list(color = "black", size = 12, family = "Arial", weight = "bold"),
    showlegend = FALSE
  )
  
  # D. Layout Polish
  fig <- fig %>% layout(
    title = title_str,
    scene = list(
      xaxis = list(title = 'Factor 1 (Dominant)'),
      yaxis = list(title = 'Factor 2'),
      zaxis = list(title = 'Factor 3'),
      camera = list(eye = list(x = 1.5, y = 1.5, z = 1.5)) # Set default zoom/angle
    )
  )
  
  return(fig)
}

# ==============================================================================
# EXECUTION
# ==============================================================================

# 1. Interactive 3D Plot: Between-Individual Syndrome
#    (Rotate this with your mouse to see the shape of the personality syndrome)
fig_between <- viz_3d_interactive(fit3, level = "between", 
                                  title_str = "Between-Ind Syndrome (3D)")
fig_between

# 2. Interactive 3D Plot: Within-Individual Plasticity
#    (Rotate to see how behaviors correlate within individuals)
fig_within <- viz_3d_interactive(fit3, level = "within", 
                                 title_str = "Within-Ind Plasticity (3D)")
fig_within

