# creating 4 plots: A) PCA of between-individual covariance, B) PCA of within-individual covariance, C) Ellipse plot of trait correlations with significance highlighting, D) Trait-level integration indices with 95% bootstrap CIs

library(MASS)
library(Matrix)
library(dplyr)
library(tidyr)
library(tibble)
library(glmmTMB)


set.seed(100)

# ============================================================
# 1) Setup & Simulation
# ============================================================
n_ind    <- 150
n_obs    <- 15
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

# Within-individual covariance (Stronger structure)
Lambda_W <- matrix(0, n_traits, K)
Lambda_W[c(1,2), 1] <- c(-0.85, -0.65)
Lambda_W[c(7,8), 1] <- c( 0.75,  0.55)
Lambda_W[c(9,10),1] <- c( 0.45,  0.35)
Lambda_W[c(3,4,5), 2] <- c(0.75, 0.55, 0.35)
Lambda_W[6, 2]        <- -0.40
Lambda_W[10,2]        <-  0.30
psi_W <- c(1.0, 0.8)
u_W <- c(0.18, 0.18, 0.22, 0.22, 0.25, 0.28, 0.18, 0.20, 0.20, 0.22)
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
    value  = as.numeric(scale(value))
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
  #REML  = TRUE,
  control = glmmTMBControl(
    start_method = list(method = "res", jitter.sd = 0.2),
    optCtrl = list(iter.max = 1e5, eval.max = 1e5)
  )
)

fit2b <- glmmTMB(
  value ~ 0 + trait +
    rr(0 + trait | ID,     d = 2) + diag(0 + trait | ID) +
    rr(0 + trait | obs_ID, d = 2) + diag(0 + trait | obs_ID),
  dispformula = ~ 0,
  data = df_long,
  #REML  = TRUE,
  control = glmmTMBControl(
    #  start_method = list(method = "res", jitter.sd = 0.2),
    optCtrl = list(iter.max = 1e5, eval.max = 1e5)
  )
)

summary(fit2)
summary(fit2b)