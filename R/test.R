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
# 1) Setup & Simulation
# ============================================================
n_ind    <- 100
n_obs    <- 10
n_traits <- 10
K        <- 2

v_ind <- 0.7
v_e   <- 0.35
me_sd <- seq(0.08, 0.45, length.out = n_traits)
names(me_sd) <- paste0("B", 1:n_traits)

make_factor_cov <- function(Lambda, psi, u, target_var, jitter = 1e-6) {
  Psi <- diag(psi, ncol(Lambda), ncol(Lambda))
  Sigma_raw <- Lambda %*% Psi %*% t(Lambda) + diag(u)
  sc <- target_var / mean(diag(Sigma_raw))
  Sigma_raw <- Sigma_raw * sc
  as.matrix(nearPD(Sigma_raw + diag(jitter, nrow(Sigma_raw)))$mat)
}

# Between-individual covariance
Lambda_B <- matrix(0, n_traits, K)
Lambda_B[c(1,2), 1] <- c(-1.00, -0.70)
Lambda_B[c(7,8), 1] <- c( 0.90,  0.60)
Lambda_B[c(9,10),1] <- c( 0.35,  0.25)
Lambda_B[c(3,4,5),2] <- c(0.85, 0.55, 0.25)
Lambda_B[6,2]        <- -0.15
Lambda_B[8,2]        <-  0.08
Lambda_B[10,2]       <- -0.05
psi_B <- c(0.9, 0.5)
u_B <- c(0.25, 0.30, 0.25, 0.22, 0.35, 0.70, 0.22, 0.30, 0.40, 0.65)
cov_ind <- make_factor_cov(Lambda_B, psi_B, u_B, target_var = v_ind)

# Within-individual covariance
Lambda_W <- matrix(0, n_traits, K)
Lambda_W[c(1,2), 1] <- c(-0.45, -0.30)
Lambda_W[c(7,8), 1] <- c( 0.35,  0.20)
Lambda_W[c(9,10),1] <- c( 0.10,  0.05)
Lambda_W[c(3,4), 2] <- c(0.40, 0.25)
Lambda_W[5, 2]      <- -0.20
Lambda_W[6, 2]      <-  0.05
Lambda_W[10,2]      <-  0.15
psi_W <- c(0.45, 0.25)
u_W <- c(0.45, 0.45, 0.40, 0.42, 0.55, 0.60, 0.45, 0.55, 0.50, 0.55)
cov_e <- make_factor_cov(Lambda_W, psi_W, u_W, target_var = v_e)

# Assemble data
ind_intercepts <- mvrnorm(n_ind, mu = rep(0, n_traits), Sigma = cov_ind)
df_list <- lapply(1:n_ind, function(i) {
  occ_resid <- mvrnorm(n_obs, mu = rep(0, n_traits), Sigma = cov_e)
  ind_data  <- sweep(occ_resid, 2, ind_intercepts[i, ], "+")
  meas_err  <- matrix(
    rnorm(n_obs * n_traits, mean = 0, sd = rep(me_sd, each = n_obs)),
    nrow = n_obs, ncol = n_traits
  )
  data.frame(ID = i, obs = 1:n_obs, ind_data + meas_err)
})

df <- bind_rows(df_list)
colnames(df)[3:(n_traits + 2)] <- paste0("B", 1:n_traits)

df_long <- df %>%
  pivot_longer(cols = starts_with("B"), names_to = "trait", values_to = "value") %>%
  mutate(
    trait  = factor(trait, levels = paste0("B", 1:n_traits)),
    ID     = factor(ID),
    obs_ID = factor(paste(ID, obs, sep = "_")),
    value  = as.numeric(scale(value))   # <- IMPORTANT: keep as numeric vector
  )

# ============================================================
# 2) Fit two-level GLLVM
# ============================================================
fit2 <- glmmTMB(
  value ~ 0 + trait +
    rr(0 + trait | ID,     d = 2) + diag(0 + trait | ID) +
    rr(0 + trait | obs_ID, d = 2) + diag(0 + trait | obs_ID),
  dispformula = ~ 0,
  data = df_long,
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1e5, eval.max = 1e5)
  )
)

# ============================================================
# 3) Extraction: correlations, ICCs, communality
# ============================================================
extract_phenotypic_integration <- function(mod) {
  vc <- VarCorr(mod)$cond
  
  id_terms  <- vc[grep("^ID", names(vc))]
  obs_terms <- vc[grep("^obs_ID", names(vc))]
  
  Sigma_B_shared <- as.matrix(id_terms[[1]])
  Sigma_B_unique <- as.matrix(id_terms[[2]])
  
  Sigma_W_shared <- as.matrix(obs_terms[[1]])
  Sigma_W_unique <- as.matrix(obs_terms[[2]])
  
  Sigma_B_total <- Sigma_B_shared + Sigma_B_unique
  Sigma_W_total <- Sigma_W_shared + Sigma_W_unique
  
  Cor_B_total <- cov2cor(Sigma_B_total)
  Cor_W_total <- cov2cor(Sigma_W_total)
  
  V_B_total  <- diag(Sigma_B_total)
  V_W_total  <- diag(Sigma_W_total)
  V_B_shared <- diag(Sigma_B_shared)
  V_W_shared <- diag(Sigma_W_shared)
  
  list(
    traits = rownames(Sigma_B_total),
    cor_B  = Cor_B_total,
    cor_W  = Cor_W_total,
    R_t    = V_B_total / (V_B_total + V_W_total),
    c2_B   = V_B_shared / V_B_total,
    c2_W   = V_W_shared / V_W_total
  )
}

res <- extract_phenotypic_integration(fit2)

# ============================================================
# 4) Ordination plot helpers (FIXED BLUP extraction)
# ============================================================

# Extract total BLUPs (rr + diag) for a grouping factor and return N x T matrix
get_group_blup_matrix <- function(fit, group, trait_levels) {
  re <- ranef(fit, condVar = FALSE)$cond[[group]]
  
  # re is a list: [[1]] rr term, [[2]] diag term
  # each is a matrix/data.frame with columns like "traitB1", ..., "traitB10"
  A <- as.matrix(re[[1]])
  B <- as.matrix(re[[2]])
  blup <- A + B
  
  # Make sure columns are in the same order as trait_levels (B1..BT)
  # ranef columns are "traitB1" etc because your fixed effect is 0 + trait
  want_cols <- paste0("trait", trait_levels)
  keep <- intersect(want_cols, colnames(blup))
  blup <- blup[, keep, drop = FALSE]
  blup <- blup[, want_cols, drop = FALSE]  # enforce order
  
  # drop "trait" prefix for nicer downstream labeling if you want
  colnames(blup) <- trait_levels
  blup
}

get_ord_plot <- function(cor_mat, blup_mat, title_str) {
  # Eigen-decompose correlation for an ordination-like biplot
  pca <- prcomp(cor_mat, center = TRUE, scale. = FALSE)
  rot <- pca$rotation[, 1:2, drop = FALSE]  # T x 2
  
  load_df <- as.data.frame(rot)
  load_df$Trait <- rownames(load_df)
  names(load_df)[1:2] <- c("L1", "L2")
  
  # Scores: (N x T) %*% (T x 2) => N x 2
  scores <- as.matrix(blup_mat) %*% rot
  scores_df <- as.data.frame(scores)
  colnames(scores_df) <- c("S1", "S2")
  
  max_score_r <- max(sqrt(scores_df$S1^2 + scores_df$S2^2), na.rm = TRUE)
  max_load_r  <- max(sqrt(load_df$L1^2 + load_df$L2^2), na.rm = TRUE)
  arrow_mult  <- 0.90 * max_score_r / max_load_r
  
  ggplot() +
    geom_point(data = scores_df, aes(x = S1, y = S2), alpha = 0.18, color = "grey60", size = 1.2) +
    geom_segment(
      data = load_df,
      aes(x = 0, y = 0, xend = L1 * arrow_mult, yend = L2 * arrow_mult),
      arrow = arrow(length = unit(0.20, "cm")), linewidth = 0.7, color = "black"
    ) +
    ggrepel::geom_text_repel(
      data = load_df,
      aes(x = L1 * arrow_mult, y = L2 * arrow_mult, label = Trait),
      fontface = "bold", size = 3.5, box.padding = 0.4
    ) +
    labs(title = title_str, x = "Factor 1", y = "Factor 2") +
    theme_bw() + theme(panel.grid.minor = element_blank()) +
    coord_equal()
}

# Build BLUP matrices with correct dimensions
trait_levels <- paste0("B", 1:n_traits)

blup_ID     <- get_group_blup_matrix(fit2, "ID",     trait_levels)     # 100 x 10
blup_obs_ID <- get_group_blup_matrix(fit2, "obs_ID", trait_levels)     # 1000 x 10

# Plots (these should now work)
pA <- get_ord_plot(res$cor_B, blup_ID,     "A) Between-Ind Syndrome")
pB <- get_ord_plot(res$cor_W, blup_obs_ID, "B) Within-Ind Syndrome")

pA + pB