library(MASS)
library(Matrix)
library(dplyr)
library(tidyr)
library(glmmTMB)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(plotly)

set.seed(42)

# ============================================================
# 1) Setup Parameters & Simulation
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

Lambda_B <- matrix(0, n_traits, K)
Lambda_B[c(1,2), 1] <- c(-1.00, -0.70)
Lambda_B[c(7,8), 1] <- c( 0.90,  0.60)
Lambda_B[c(9,10),1] <- c( 0.35,  0.25)
Lambda_B[c(3,4,5),2] <- c(0.85, 0.55, 0.25)
psi_B <- c(0.9, 0.5)
u_B <- c(0.25, 0.30, 0.25, 0.22, 0.35, 0.70, 0.22, 0.30, 0.40, 0.65)
cov_ind <- make_factor_cov(Lambda_B, psi_B, u_B, target_var = v_ind)

Lambda_W <- matrix(0, n_traits, K)
Lambda_W[c(1,2), 1] <- c(-0.45, -0.30)
Lambda_W[c(7,8), 1] <- c( 0.35,  0.20)
Lambda_W[c(3,4), 2] <- c(0.40, 0.25)
psi_W <- c(0.45, 0.25)
u_W <- c(0.45, 0.45, 0.40, 0.42, 0.55, 0.60, 0.45, 0.55, 0.50, 0.55)
cov_e <- make_factor_cov(Lambda_W, psi_W, u_W, target_var = v_e)

ind_intercepts <- mvrnorm(n_ind, mu = rep(0, n_traits), Sigma = cov_ind)
df_list <- lapply(1:n_ind, function(i) {
  occ_resid <- mvrnorm(n_obs, mu = rep(0, n_traits), Sigma = cov_e)
  ind_data  <- sweep(occ_resid, 2, ind_intercepts[i, ], "+")
  meas_err <- matrix(rnorm(n_obs * n_traits, mean = 0, sd = rep(me_sd, each = n_obs)),
                     nrow = n_obs, ncol = n_traits)
  data.frame(ID = i, obs = 1:n_obs, ind_data + meas_err)
})

df <- bind_rows(df_list)
colnames(df)[3:(n_traits + 2)] <- paste0("B", 1:n_traits)
df_long <- df %>%
  pivot_longer(cols = starts_with("B"), names_to = "trait", values_to = "value") %>%
  mutate(trait = factor(trait), ID = factor(ID), obs_ID = factor(paste(ID, obs, sep = "_")))

# ============================================================
# 2) Model Fitting (fit3)
# ============================================================
fit3 <- glmmTMB(
  value ~ 0 + trait + 
    rr(0 + trait | ID,     d = 3) + diag(0 + trait|ID) + 
    rr(0 + trait | obs_ID, d = 3) + diag(0 + trait|obs_ID),
  dispformula = ~ 0,
  data = df_long,
  control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
)

# ============================================================
# 3) Extraction & 3D Visualization
# ============================================================

viz_3d_interactive <- function(model, level = c("between", "within"), title_str = "3D Ordination") {
  level <- match.arg(level)
  vc <- VarCorr(model)$cond
  
  if(level == "between") {
    cor_mat <- attr(vc$ID, "correlation")
    blups   <- ranef(model)$cond$ID
    color_scale <- "Viridis" 
  } else {
    cor_mat <- attr(vc$obs_ID, "correlation")
    blups   <- ranef(model)$cond$obs_ID
    color_scale <- "Plasma"
  }
  
  pca <- prcomp(cor_mat, center = TRUE, scale. = FALSE)
  loadings <- as.data.frame(pca$rotation[, 1:3])
  loadings$Trait <- rownames(loadings)
  
  scores <- as.data.frame(as.matrix(blups) %*% pca$rotation[, 1:3])
  colnames(scores) <- c("S1", "S2", "S3")
  
  mult <- (max(abs(as.matrix(scores))) / max(abs(as.matrix(loadings[,1:3])))) * 0.8
  
  fig <- plot_ly() %>%
    add_markers(data = scores, x = ~S1, y = ~S2, z = ~S3,
                marker = list(size = 3, color = ~S1, colorscale = color_scale, opacity = 0.5),
                name = "Individuals/Obs")
  
  for(i in 1:nrow(loadings)) {
    fig <- fig %>% add_trace(
      x = c(0, loadings$PC1[i] * mult),
      y = c(0, loadings$PC2[i] * mult),
      z = c(0, loadings$PC3[i] * mult),
      type = "scatter3d", mode = "lines",
      line = list(color = "black", width = 4), showlegend = FALSE
    ) 
  }
  
  fig <- fig %>% add_text(x = loadings$PC1 * mult * 1.1, 
                          y = loadings$PC2 * mult * 1.1, 
                          z = loadings$PC3 * mult * 1.1,
                          text = loadings$Trait, name = "Traits")
  
  fig %>% layout(title = title_str, scene = list(xaxis=list(title="PC1"), yaxis=list(title="PC2"), zaxis=list(title="PC3")))
}

# Run the 3D plots
fig_between <- viz_3d_interactive(fit3, level = "between", title_str = "Between-Individual 3D Syndrome")
fig_between