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
n_obs    <- 10   # Increased to 10 for stable convergence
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

# Simulate Between-Individual Covariance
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

# Simulate Within-Individual Covariance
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

# Assemble Data
ind_intercepts <- mvrnorm(n_ind, mu = rep(0, n_traits), Sigma = cov_ind)
df_list <- lapply(1:n_ind, function(i) {
  occ_resid <- mvrnorm(n_obs, mu = rep(0, n_traits), Sigma = cov_e)
  ind_data  <- sweep(occ_resid, 2, ind_intercepts[i, ], "+")
  meas_err <- matrix(rnorm(n_obs * n_traits, mean = 0, sd = rep(me_sd, each = n_obs)), nrow = n_obs, ncol = n_traits)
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
    value  = scale(value) # Crucial for numerical stability & convergence
  )

# ============================================================
# 2) Fitting the Two-Level GLLVM
# ============================================================
fit2 <- glmmTMB(
  value ~ 0 + trait +
    rr(0 + trait | ID,     d = 2) + diag(0 + trait | ID) +  
    rr(0 + trait | obs_ID, d = 2) + diag(0 + trait | obs_ID),
  dispformula = ~ 0, 
  data = df_long,
  control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
)

# ============================================================
# 3) Extraction: Correlations, ICCs, and Communality
# ============================================================
extract_phenotypic_integration <- function(mod) {
  vc <- VarCorr(mod)$cond
  
  # glmmTMB stores multiple random effects for the same grouping factor 
  # sequentially. rr() is first, diag() is second.
  id_terms  <- vc[grep("^ID", names(vc))]
  obs_terms <- vc[grep("^obs_ID", names(vc))]
  
  # Extract Shared (rr) and Unique (diag) covariance matrices
  Sigma_B_shared <- as.matrix(id_terms[[1]])
  Sigma_B_unique <- as.matrix(id_terms[[2]])
  
  Sigma_W_shared <- as.matrix(obs_terms[[1]])
  Sigma_W_unique <- as.matrix(obs_terms[[2]])
  
  # Calculate Total Covariance
  Sigma_B_total <- Sigma_B_shared + Sigma_B_unique
  Sigma_W_total <- Sigma_W_shared + Sigma_W_unique
  
  # Calculate Total Correlation
  Cor_B_total <- cov2cor(Sigma_B_total)
  Cor_W_total <- cov2cor(Sigma_W_total)
  
  traits <- rownames(Sigma_B_total)
  
  # Variances
  V_B_total <- diag(Sigma_B_total)
  V_W_total <- diag(Sigma_W_total)
  V_B_shared <- diag(Sigma_B_shared)
  V_W_shared <- diag(Sigma_W_shared)
  
  # Integration Indices
  R_t  <- V_B_total / (V_B_total + V_W_total) # Repeatability
  c2_B <- V_B_shared / V_B_total              # Between-Individual Communality
  c2_W <- V_W_shared / V_W_total              # Within-Individual Communality
  
  list(
    traits = traits,
    cor_B  = Cor_B_total,
    cor_W  = Cor_W_total,
    R_t    = R_t,
    c2_B   = c2_B,
    c2_W   = c2_W
  )
}

res <- extract_phenotypic_integration(fit2)

# ============================================================
# 4) The "Integration" Visualization
# ============================================================

# Helper to plot ordination
get_ord_plot <- function(cor_mat, blup_mat, title_str) {
  pca <- prcomp(cor_mat, center = TRUE, scale. = FALSE)
  rot <- pca$rotation[, 1:2, drop = FALSE] 
  
  load_df <- as.data.frame(rot)
  load_df$Trait <- rownames(load_df)
  names(load_df)[1:2] <- c("L1", "L2")
  
  scores <- as.matrix(blup_mat) %*% rot
  scores_df <- as.data.frame(scores)
  colnames(scores_df) <- c("S1", "S2")
  
  max_score_r <- max(sqrt(scores_df$S1^2 + scores_df$S2^2), na.rm = TRUE)
  max_load_r  <- max(sqrt(load_df$L1^2 + load_df$L2^2), na.rm = TRUE)
  arrow_mult  <- 0.90 * max_score_r / max_load_r
  
  ggplot() +
    geom_point(data = scores_df, aes(x = S1, y = S2), alpha = 0.18, color = "grey60", size = 1.2) +
    geom_segment(data = load_df, aes(x = 0, y = 0, xend = L1 * arrow_mult, yend = L2 * arrow_mult),
                 arrow = arrow(length = unit(0.20, "cm")), linewidth = 0.7, color = "black") +
    ggrepel::geom_text_repel(data = load_df, aes(x = L1 * arrow_mult, y = L2 * arrow_mult, label = Trait),
                             fontface = "bold", size = 3.5, box.padding = 0.4) +
    labs(title = title_str, x = "Factor 1", y = "Factor 2") +
    theme_bw() + theme(panel.grid.minor = element_blank()) + coord_equal()
}

# Generate P_A and P_B
re <- ranef(fit2)$cond
# Note: ranef returns the rr and diag BLUPs separately. We use the rr BLUPs for the ordination
pA <- get_ord_plot(res$cor_B, re$ID,      "A) Between-Ind Syndrome")
pB <- get_ord_plot(res$cor_W, re$obs_ID,  "B) Within-Ind Plasticity")

# Generate P_C (Heatmap)
combined_cor <- res$cor_B
combined_cor[lower.tri(combined_cor)] <- res$cor_W[lower.tri(res$cor_W)]
diag(combined_cor) <- 1

cor_long <- as.data.frame(as.table(combined_cor))
names(cor_long) <- c("Trait1", "Trait2", "Corr")

pC <- ggplot(cor_long, aes(x = Trait1, y = Trait2, fill = Corr)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#E46755", mid = "white", high = "#6D9EC1", limits = c(-1, 1), name = "Corr") +
  geom_text(aes(label = sprintf("%.2f", Corr)), size = 2.6) +
  labs(title = "C) Trait Correlations", subtitle = "Upper: Between-Ind | Lower: Within-Ind", x = NULL, y = NULL) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), panel.grid = element_blank())

# Generate P_D (Integration Indices: Repeatability and Communality)
icc_df <- tibble(
  Trait = res$traits,
  R_t   = as.numeric(res$R_t),
  c2_B  = as.numeric(res$c2_B),
  c2_W  = as.numeric(res$c2_W)
) %>%
  arrange(desc(R_t)) %>%
  mutate(Trait = factor(Trait, levels = rev(Trait)))

pD <- ggplot(icc_df, aes(y = Trait)) +
  geom_segment(aes(x = 0, xend = R_t, y = Trait, yend = Trait), color = "grey80", linewidth = 1) +
  geom_point(aes(x = R_t, color = "Repeatability (Rt)"), size = 3) +
  geom_point(aes(x = c2_B, color = "Between Communality (c2_B)"), size = 3, shape = 17) +
  geom_point(aes(x = c2_W, color = "Within Communality (c2_W)"), size = 3, shape = 15) +
  scale_color_manual(values = c("Repeatability (Rt)" = "black", 
                                "Between Communality (c2_B)" = "#E46755", 
                                "Within Communality (c2_W)" = "#6D9EC1")) +
  scale_x_continuous(limits = c(0, 1), name = "Index Value") +
  labs(title = "D) Integration Indices", color = "Metric") +
  theme_bw() + theme(legend.position = "bottom", legend.title = element_blank())

# Assemble the 4 Panels
(pA | pB) / (pC | pD)