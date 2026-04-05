# creating 4 plots: A) PCA of between-individual covariance, B) PCA of within-individual covariance, C) Ellipse plot of trait correlations with significance highlighting, D) Trait-level integration indices with 95% bootstrap CIs

library(MASS)
library(Matrix)
library(dplyr)
library(tidyr)
library(tibble)
library(glmmTMB)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(parallel)
library(stringr)
library(ggforce) 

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
  REML  = TRUE,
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
  REML  = TRUE,
  control = glmmTMBControl(
  #  start_method = list(method = "res", jitter.sd = 0.2),
    optCtrl = list(iter.max = 1e5, eval.max = 1e5)
  )
)

summary(fit2)
summary(fit2b)

# ============================================================
# 3) Extraction & Bootstrap Functions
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
  
  traits_clean <- gsub("trait", "", rownames(Sigma_B_total))
  dimnames(Cor_B_total) <- list(traits_clean, traits_clean)
  dimnames(Cor_W_total) <- list(traits_clean, traits_clean)
  
  list(
    traits = traits_clean,
    cor_B  = Cor_B_total,
    cor_W  = Cor_W_total,
    R_t    = V_B_total / (V_B_total + V_W_total),
    c2_B   = V_B_shared / V_B_total,
    c2_W   = V_W_shared / V_W_total
  )
}

res <- extract_phenotypic_integration(fit2)

bootstrap_integration_ci <- function(fit, data, n_boot = 100, n_cores = parallel::detectCores() - 1, seed = 42) {
  set.seed(seed)
  cat(sprintf("Starting parametric bootstrap with %d iterations on %d cores...\n", n_boot, n_cores))
  
  base_res <- extract_phenotypic_integration(fit)
  traits <- base_res$traits
  n_traits <- length(traits)
  
  ut_idx <- upper.tri(base_res$cor_B, diag = FALSE)
  pair_names <- paste0(rownames(base_res$cor_B)[row(base_res$cor_B)[ut_idx]], "_", 
                       colnames(base_res$cor_B)[col(base_res$cor_B)[ut_idx]])
  
  resp_var <- as.character(formula(fit)[[2]])
  sim_responses <- simulate(fit, nsim = n_boot)
  
  cl <- makeCluster(n_cores)
  on.exit(stopCluster(cl))
  clusterExport(cl, varlist = c("extract_phenotypic_integration", "fit", "data", "resp_var", "sim_responses", "ut_idx"), 
                envir = environment())
  clusterEvalQ(cl, { library(glmmTMB); library(Matrix) })
  
  boot_list <- parLapply(cl, seq_len(n_boot), function(i) {
    boot_data <- data
    boot_data[[resp_var]] <- sim_responses[[i]]
    fit_b <- try(update(fit, data = boot_data), silent = TRUE)
    if (inherits(fit_b, "try-error")) return(NULL)
    res_b <- try(extract_phenotypic_integration(fit_b), silent = TRUE)
    if (inherits(res_b, "try-error")) return(NULL)
    
    c(cor_B = res_b$cor_B[ut_idx],
      cor_W = res_b$cor_W[ut_idx],
      R_t   = res_b$R_t,
      c2_B  = res_b$c2_B,
      c2_W  = res_b$c2_W)
  })
  
  boot_list <- Filter(Negate(is.null), boot_list)
  success_rate <- length(boot_list) / n_boot
  cat(sprintf("Bootstrap finished. Successful convergence: %.1f%%\n", success_rate * 100))
  
  boot_mat <- do.call(rbind, boot_list)
  
  col_names <- c(
    paste0("cor_B_", pair_names),
    paste0("cor_W_", pair_names),
    paste0("Rt_", traits),
    paste0("c2B_", traits),
    paste0("c2W_", traits)
  )
  colnames(boot_mat) <- col_names
  
  ci_lower <- apply(boot_mat, 2, quantile, probs = 0.025, na.rm = TRUE)
  ci_upper <- apply(boot_mat, 2, quantile, probs = 0.975, na.rm = TRUE)
  
  point_est <- c(base_res$cor_B[ut_idx], base_res$cor_W[ut_idx],
                 base_res$R_t, base_res$c2_B, base_res$c2_W)
  
  out_df <- data.frame(
    Parameter = col_names,
    Estimate = point_est,
    CI_lower = ci_lower,
    CI_upper = ci_upper,
    row.names = NULL
  )
  return(out_df)
}

# Run bootstrap (using a small n_boot for demonstration)
# WARNING: This will take some time.
boot_results <- bootstrap_integration_ci(fit = fit2, data = df_long, n_boot = 200, seed = 42)

# ============================================================
# 4) Plotting Functions
# ============================================================

# ============================================================
# C) Ellipse Correlation Plot with Significance Highlighting
# ============================================================
build_panel_C_ellipse <- function(boot_results, trait_levels) {
  
  # Prepare data from bootstrap results
  cor_data <- boot_results %>%
    filter(grepl("^cor_", Parameter)) %>%
    mutate(
      Level = sub("^cor_([BW])_.*", "\\1", Parameter),
      Traits = sub("^cor_[BW]_(.*)", "\\1", Parameter),
      # Use explicit character "Yes"/"No" to avoid ggplot logical mapping bugs
      Significant = ifelse(CI_lower > 0 | CI_upper < 0, "Yes", "No")
    ) %>%
    separate(Traits, into = c("Trait1", "Trait2"), sep = "_")
  
  # Build the matrix coordinates
  df_B <- cor_data %>% filter(Level == "B") %>%
    mutate(X_fac = factor(Trait2, levels = trait_levels),
           Y_fac = factor(Trait1, levels = rev(trait_levels)))
  
  df_W <- cor_data %>% filter(Level == "W") %>%
    mutate(X_fac = factor(Trait1, levels = trait_levels),
           Y_fac = factor(Trait2, levels = rev(trait_levels)))
  
  df_plot <- bind_rows(df_B, df_W) %>%
    mutate(
      x_num = as.numeric(X_fac),
      y_num = as.numeric(Y_fac),
      # Angle: positive slope for positive r, negative slope for negative r
      angle = ifelse(Estimate > 0, pi/4, -pi/4),
      # Major axis (a) is constant. Minor axis (b) shrinks as |r| approaches 1.
      a = 0.5 / 1.1, 
      b = (1 - abs(Estimate)) / 2.2  
    )
  
  # 
  pC <- ggplot(df_plot) +
    geom_ellipse(aes(x0 = x_num, y0 = y_num, a = a, b = b, angle = angle, fill = Estimate, color = Significant, linewidth = Significant)) +
    geom_text(aes(x = x_num, y = y_num, label = ifelse(Significant == "Yes", "*", "")), size = 6, fontface = "bold", color = "black", vjust = 0.75) +
    scale_fill_gradient2(low = "#E46755", mid = "white", high = "#6D9EC1", limits = c(-1, 1), name = "Corr") +
    scale_color_manual(values = c("Yes" = "black", "No" = "grey75"), guide = "none") +
    scale_linewidth_manual(values = c("Yes" = 0.7, "No" = 0.25), guide = "none") +
    scale_x_continuous(breaks = seq_along(trait_levels), labels = trait_levels, expand = c(0,0.5)) +
    scale_y_continuous(breaks = seq_along(trait_levels), labels = rev(trait_levels), expand = c(0,0.5)) +
    labs(title = "C) Trait Correlations (Ellipses)", subtitle = "Upper Right: Between | Lower Left: Within\nBlack border & * = Significant (95% CI excludes 0)", x = NULL, y = NULL) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid.major = element_line(color = "grey95", linewidth = 0.4), panel.grid.minor = element_blank(), aspect.ratio = 1)
  
  return(pC)
}

# ============================================================
# D) Integration Indices with 95% Bootstrap CIs 
# ============================================================
build_panel_D_ci <- function(boot_results) {
  
  # Prepare data from bootstrap results
  df_D <- boot_results %>%
    filter(grepl("^(Rt|c2B|c2W)_", Parameter)) %>%
    mutate(
      Metric = case_when(
        grepl("^Rt_", Parameter) ~ "Repeatability (Rt)",
        grepl("^c2B_", Parameter) ~ "Between Communality (c²_B)",
        grepl("^c2W_", Parameter) ~ "Within Communality (c²_W)"
      ),
      Trait = sub("^[A-Za-z0-9]+_", "", Parameter)
    ) %>%
    mutate(Metric = factor(Metric, levels = c("Repeatability (Rt)", "Between Communality (c²_B)", "Within Communality (c²_W)")))
  
  # Order traits alphanumerically (B1, B2... B10)
  unique_traits <- unique(df_D$Trait)
  # Extract the numbers so B10 sorts after B9
  trait_nums <- as.numeric(gsub("[^0-9]", "", unique_traits))
  ordered_traits <- unique_traits[order(trait_nums)]
  
  # ggplot plots the first factor level at the bottom. 
  # To put B1 at the TOP, we reverse the ordered factor levels.
  df_D$Trait <- factor(df_D$Trait, levels = rev(ordered_traits))
  
  # 
  pD <- ggplot(df_D, aes(y = Trait, color = Metric, group = Metric)) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0, linewidth = 1.2, alpha = 0.5, position = position_dodge(width = 0.6)) +
    geom_point(aes(x = Estimate, shape = Metric), size = 3.5, alpha = 1, position = position_dodge(width = 0.6)) +
    scale_color_manual(values = c("Repeatability (Rt)" = "black", "Between Communality (c²_B)" = "#E46755", "Within Communality (c²_W)" = "#6D9EC1")) +
    scale_shape_manual(values = c("Repeatability (Rt)" = 16, "Between Communality (c²_B)" = 17, "Within Communality (c²_W)" = 15)) +
    coord_cartesian(xlim = c(0, 1)) +
    scale_x_continuous(breaks = seq(0, 1, 0.25)) +
    labs(title = "D) Trait-level Integration Indices (95% CI)", x = "Proportion / Index Value", y = NULL) +
    theme_bw() +
    theme(legend.position = "bottom", legend.title = element_blank(), panel.grid.minor = element_blank())
  
  return(pD)
}

# ============================================================
# Execution (Run this to generate the final plots)
# ============================================================
trait_levels <- paste0("B", 1:n_traits)

pC_ellipse <- build_panel_C_ellipse(boot_results, trait_levels)
pD_ci      <- build_panel_D_ci(boot_results)

(pA | pB) / (pC_ellipse | pD_ci)

