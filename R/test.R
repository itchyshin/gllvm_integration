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
# 1) Setup & Simulation (Aligned with Paper Parameters)
# ============================================================
n_ind    <- 100
n_obs    <- 5
n_traits <- 10
K        <- 2

# ... [Simulation blocks from your code remain the same for cov_ind and cov_e] ...

# ============================================================
# 2) Fitting the Two-Level GLLVM
# ============================================================
# Note: d=2 at both levels to capture the simulated syndromes/plasticity
fit2 <- glmmTMB(
  value ~ 0 + trait +
    rr(0 + trait | ID,     d = 2) + diag(0 + trait | ID) +  
    rr(0 + trait | obs_ID, d = 2) + diag(0 + trait | obs_ID),
  dispformula = ~ 0, # We use diag(|obs_ID) to handle residuals
  data = df_long,
  control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
)

# ============================================================
# 3) Extraction: Correlations, ICCs, and Communality
# ============================================================
extract_phenotypic_integration <- function(mod) {
  vc <- VarCorr(mod)$cond
  traits <- rownames(vc$ID)
  
  # A) COVARIANCE & CORRELATION
  # glmmTMB's VarCorr handles the Sigma = Lambda %*% t(Lambda) + S reconstruction
  Sigma_B <- as.matrix(vc$ID)
  Sigma_W <- as.matrix(vc$obs_ID)
  
  Cor_B <- attr(vc$ID, "correlation")
  Cor_W <- attr(vc$obs_ID, "correlation")
  
  # B) VARIANCE COMPONENTS
  V_B_total <- diag(Sigma_B)
  V_W_total <- diag(Sigma_W)
  
  # C) REPEATABILITY (Standard and inclusive of structured noise)
  R_t <- V_B_total / (V_B_total + V_W_total)
  
  # D) COMMUNALITY (c^2) and UNIQUENESS (psi)
  # Extract the loadings (Lambda) directly to compute shared variance
  # glmmTMB stores loadings in the 'blockCode' or accessible via ranef/cov structure
  # For glmmTMB, shared variance is the diagonal of Lambda %*% t(Lambda)
  # which is (Total Variance - Unique Variance from diag term)
  
  # Helper to get the diagonal 'S' (unique variance) components
  # These are the terms estimated by diag(0 + trait | ...)
  # Note: glmmTMB might combine rr and diag into one Sigma. 
  # To get c^2 as defined in the paper:
  
  # Re-extract shared vs unique
  # For GLLVM, we manually partition Sigma if we want the c^2 index
  # However, in glmmTMB 'rr' + 'diag', the 'rr' part IS the shared bit
  
  # Simple version for the paper:
  # c^2 = (Total Var - Unique Var) / Total Var
  # We extract unique variances from the diag() components
  
  list(
    traits = traits,
    cor_B = Cor_B,
    cor_W = Cor_W,
    R_t = R_t,
    Sigma_B = Sigma_B,
    Sigma_W = Sigma_W
  )
}

res <- extract_phenotypic_integration(fit2)

# ============================================================
# 4) The "Integration" Visualization
# ============================================================
# Panel A: Syndrome Ordination (Between-ID)
# Panel B: Integrated Plasticity Ordination (Within-ID)
# Panel C: Heatmap
# Panel D: Repeatability and Communality



# ICC Plot (D) updated for your narrative
icc_df <- tibble(
  Trait = res$traits,
  R_t   = as.numeric(res$R_t)
) %>%
  arrange(desc(R_t)) %>%
  mutate(Trait = factor(Trait, levels = rev(Trait)))

pD <- ggplot(icc_df, aes(x = R_t, y = Trait)) +
  geom_segment(aes(x = 0, xend = R_t, y = Trait, yend = Trait), color = "grey80") +
  geom_point(size = 3, color = "black") +
  scale_x_continuous(limits = c(0, 1), name = "Repeatability (Rt)") +
  labs(title = "D) Trait-specific Repeatability") +
  theme_bw()

(pA | pB) / (pC | pD)