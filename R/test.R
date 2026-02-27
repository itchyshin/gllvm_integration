# intial tries - including the bootstrap function and the rank selection function

library(MASS)
library(Matrix)
library(dplyr)
library(tidyr)
library(tibble)
library(glmmTMB)
library(ggplot2)
library(ggrepel)
library(patchwork)

set.seed(223)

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

# ----------------------------
# Between-individual covariance (unchanged)
# ----------------------------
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

# ----------------------------
# Within-individual covariance (UPDATED: stronger/shared structure)
# ----------------------------
Lambda_W <- matrix(0, n_traits, K)

# Factor 1: stronger shared axis across two "blocks"
Lambda_W[c(1,2), 1] <- c(-0.85, -0.65)
Lambda_W[c(7,8), 1] <- c( 0.75,  0.55)
Lambda_W[c(9,10),1] <- c( 0.45,  0.35)

# Factor 2: a clear second within axis
Lambda_W[c(3,4,5), 2] <- c(0.75, 0.55, 0.35)
Lambda_W[6, 2]        <- -0.40
Lambda_W[10,2]        <-  0.30

# More shared variance on the within factors, less unique noise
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

# DO NOT FORGET THIS LINE! This creates 'res' used by all the plots
res <- extract_phenotypic_integration(fit2) 

# ============================================================
# 4) Ordination Plotting
# ============================================================
get_ord_plot_empirical <- function(cor_mat, df_raw, level, title_str) {
  
  if(level == "between") {
    emp_data <- df_raw %>%
      group_by(ID, trait) %>%
      summarise(val = mean(value), .groups = "drop") %>%
      pivot_wider(names_from = trait, values_from = val) %>%
      column_to_rownames("ID")
  } else {
    emp_data <- df_raw %>%
      group_by(ID, trait) %>%
      mutate(val = value - mean(value)) %>%
      ungroup() %>%
      pivot_wider(id_cols = obs_ID, names_from = trait, values_from = val) %>%
      column_to_rownames("obs_ID")
  }
  
  emp_mat <- scale(as.matrix(emp_data[, rownames(cor_mat)]), center = TRUE, scale = FALSE)
  
  pca <- prcomp(cor_mat, center = TRUE, scale. = FALSE)
  rot <- pca$rotation[, 1:2, drop = FALSE]  
  
  load_df <- as.data.frame(rot)
  load_df$Trait <- rownames(load_df)
  names(load_df)[1:2] <- c("L1", "L2")
  
  scores <- emp_mat %*% rot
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

pA <- get_ord_plot_empirical(res$cor_B, df_long, "between", "A) Between-Ind Syndrome")
pB <- get_ord_plot_empirical(res$cor_W, df_long, "within",  "B) Within-Ind Plasticity")

# ============================================================
# C) Correlation Heatmap
# ============================================================
combined_cor <- res$cor_B
combined_cor[lower.tri(combined_cor)] <- res$cor_W[lower.tri(res$cor_W)]
diag(combined_cor) <- 1

cor_long <- as.data.frame(as.table(combined_cor))
names(cor_long) <- c("Trait1", "Trait2", "Corr")

pC <- ggplot(cor_long, aes(x = Trait1, y = Trait2, fill = Corr)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(
    low = "#E46755", mid = "white", high = "#6D9EC1", 
    limits = c(-1, 1), name = "Corr"
  ) +
  geom_text(aes(label = sprintf("%.2f", Corr)), size = 2.6) +
  labs(
    title = "C) Trait Correlations", 
    subtitle = "Upper Right: Between-Ind | Lower Left: Within-Ind", 
    x = NULL, y = NULL
  ) +
  theme_minimal() + 
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
    panel.grid = element_blank()
  )

# ============================================================
# D) Integration Indices (Repeatability & Communalities)
# ============================================================
icc_df <- tibble(
  Trait = res$traits,
  R_t   = as.numeric(res$R_t),
  c2_B  = as.numeric(res$c2_B),
  c2_W  = as.numeric(res$c2_W)
) %>%
  arrange(R_t) %>%
  mutate(Trait = factor(Trait, levels = Trait))

icc_long <- icc_df %>%
  pivot_longer(
    cols = c(R_t, c2_B, c2_W), 
    names_to = "Metric", 
    values_to = "Value"
  ) %>%
  mutate(
    Metric = factor(Metric, levels = c("R_t", "c2_B", "c2_W"),
                    labels = c("Repeatability (Rt)", 
                               "Between Communality (c²_B)", 
                               "Within Communality (c²_W)"))
  )

pD <- ggplot(icc_long, aes(y = Trait, color = Metric, group = Metric)) +
  # Use geom_linerange for perfect horizontal dodging
  geom_linerange(
    aes(xmin = 0, xmax = Value), 
    linewidth = 1.5, alpha = 0.6,
    position = position_dodge(width = 0.6)
  ) +
  # Add the points, dodged by the exact same amount
  geom_point(
    aes(x = Value, shape = Metric), 
    size = 3.5, alpha = 0.9,
    position = position_dodge(width = 0.6)
  ) +
  scale_color_manual(
    values = c("Repeatability (Rt)" = "black", 
               "Between Communality (c²_B)" = "#E46755", 
               "Within Communality (c²_W)" = "#6D9EC1")
  ) +
  scale_shape_manual(
    values = c("Repeatability (Rt)" = 16,        
               "Between Communality (c²_B)" = 17, 
               "Within Communality (c²_W)" = 15)  
  ) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
  labs(
    title = "D) Trait-level Integration Indices", 
    x = "Proportion / Index Value", y = NULL
  ) +
  theme_bw() + 
  theme(
    legend.position = "bottom", 
    legend.title = element_blank(),
    legend.text = element_text(size = 9),
    panel.grid.minor = element_blank()
  )

# ============================================================
# Combine all plots
# ============================================================
(pA | pB) / (pC | pD)







# ============================================================
# Boostrap Function for Confidence Intervals
# ============================================================
library(parallel)
library(dplyr)
library(tidyr)
library(glmmTMB)

# ============================================================
# 1) The Extraction Helper 
# (Must be loaded so the parallel workers can use it)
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

# ============================================================
# 2) Parallel Parametric Bootstrap Function
# ============================================================
bootstrap_integration_ci <- function(fit, data, n_boot = 100, n_cores = parallel::detectCores() - 1, seed = 42) {
  
  set.seed(seed)
  cat(sprintf("Starting parametric bootstrap with %d iterations on %d cores...\n", n_boot, n_cores))
  
  # 1. Extract baseline estimates to get names and dimensions
  base_res <- extract_phenotypic_integration(fit)
  traits <- base_res$traits
  n_traits <- length(traits)
  
  # Get indices for the upper triangle (off-diagonals only)
  ut_idx <- upper.tri(base_res$cor_B, diag = FALSE)
  pair_names <- paste0(rownames(base_res$cor_B)[row(base_res$cor_B)[ut_idx]], "_", 
                       colnames(base_res$cor_B)[col(base_res$cor_B)[ut_idx]])
  
  # Identify the response variable name from the formula
  resp_var <- as.character(formula(fit)[[2]])
  
  # 2. Simulate new responses from the fitted model beforehand
  # (simulate() returns a data frame where each column is one simulation)
  sim_responses <- simulate(fit, nsim = n_boot)
  
  # 3. Setup parallel cluster
  cl <- makeCluster(n_cores)
  on.exit(stopCluster(cl)) # Ensure cluster closes even if function crashes
  
  # Export needed objects and functions to the cluster
  clusterExport(cl, varlist = c("extract_phenotypic_integration", "fit", "data", "resp_var", "sim_responses", "ut_idx"), 
                envir = environment())
  
  clusterEvalQ(cl, {
    library(glmmTMB)
  })
  
  # 4. Run parallel loop
  boot_list <- parLapply(cl, seq_len(n_boot), function(i) {
    
    # Inject simulated response into a fresh copy of the data
    boot_data <- data
    boot_data[[resp_var]] <- sim_responses[[i]]
    
    # Refit the model (wrapped in try() to catch convergence failures gracefully)
    fit_b <- try(update(fit, data = boot_data), silent = TRUE)
    
    if (inherits(fit_b, "try-error")) return(NULL)
    
    # Extract metrics
    res_b <- try(extract_phenotypic_integration(fit_b), silent = TRUE)
    
    if (inherits(res_b, "try-error")) return(NULL)
    
    # Flatten the desired metrics into a single numeric vector
    c(
      cor_B = res_b$cor_B[ut_idx],
      cor_W = res_b$cor_W[ut_idx],
      R_t   = res_b$R_t,
      c2_B  = res_b$c2_B,
      c2_W  = res_b$c2_W
    )
  })
  
  # 5. Process the output
  # Remove failed iterations (NULLs)
  boot_list <- Filter(Negate(is.null), boot_list)
  success_rate <- length(boot_list) / n_boot
  cat(sprintf("Bootstrap finished. Successful convergence: %.1f%%\n", success_rate * 100))
  
  # Bind into a matrix
  boot_mat <- do.call(rbind, boot_list)
  
  # Reconstruct names for the flattened vector
  col_names <- c(
    paste0("cor_B_", pair_names),
    paste0("cor_W_", pair_names),
    paste0("Rt_", traits),
    paste0("c2B_", traits),
    paste0("c2W_", traits)
  )
  colnames(boot_mat) <- col_names
  
  # 6. Calculate 95% Confidence Intervals
  ci_lower <- apply(boot_mat, 2, quantile, probs = 0.025, na.rm = TRUE)
  ci_upper <- apply(boot_mat, 2, quantile, probs = 0.975, na.rm = TRUE)
  
  # Package neatly into a data frame
  # Using the baseline estimates as the point estimate
  point_est <- c(
    base_res$cor_B[ut_idx],
    base_res$cor_W[ut_idx],
    base_res$R_t,
    base_res$c2_B,
    base_res$c2_W
  )
  
  out_df <- data.frame(
    Parameter = col_names,
    Estimate = point_est,
    CI_lower = ci_lower,
    CI_upper = ci_upper,
    row.names = NULL
  )
  
  return(out_df)
}

# ============================================================
# 3) Execution
# ============================================================
# Note: For testing, keep n_boot low (e.g., 10 or 20). 
# For the final paper, use n_boot = 500 or 1000.
# Because fitting latent variable models is computationally heavy, 
# 100 iterations might take a few minutes depending on your CPU.

boot_results <- bootstrap_integration_ci(fit = fit2, data = df_long, n_boot = 10, seed = 42)

# View the beautifully formatted summary table
head(boot_results, 15)





# ============================================================
# Rank Selection via AIC Grid Search (Generalized)
# ============================================================
# This function loops through combinations of d_B and d_W,
# fits the GLLVM, and extracts the AIC/BIC for model selection.
# Users can specify the exact column names for traits and grouping factors.

select_gllm_ranks <- function(data, formula_base, 
                              trait_col = "trait", 
                              group_B = "ID", 
                              group_W = "obs_ID", 
                              d_b_max = 3, d_w_max = 3) {
  
  # Create a grid of all possible d_B and d_W combinations
  grid <- expand.grid(d_B = 1:d_b_max, d_W = 1:d_w_max)
  
  cat(sprintf("Testing %d rank combinations...\n", nrow(grid)))
  
  # Loop through the grid
  results <- lapply(1:nrow(grid), function(i) {
    db <- grid$d_B[i]
    dw <- grid$d_W[i]
    
    cat(sprintf("Fitting: Between d=%d, Within d=%d\n", db, dw))
    
    # Construct the random effects formula dynamically using user-specified columns
    random_formula_str <- sprintf(
      ". ~ . + rr(0 + %s | %s, d = %d) + diag(0 + %s | %s) + rr(0 + %s | %s, d = %d) + diag(0 + %s | %s)",
      trait_col, group_B, db, 
      trait_col, group_B,
      trait_col, group_W, dw, 
      trait_col, group_W
    )
    
    f_dynamic <- update(formula_base, as.formula(random_formula_str))
    
    # Fit the model, wrapped in try() to catch convergence failures
    fit_try <- try(
      glmmTMB(
        f_dynamic,
        dispformula = ~ 0,
        data = data,
        REML = FALSE, # Required for AIC comparisons
        control = glmmTMBControl(optCtrl = list(iter.max = 1e4, eval.max = 1e4))
      ), 
      silent = TRUE
    )
    
    # If the model fails or doesn't converge, return NAs
    if(inherits(fit_try, "try-error")) {
      return(data.frame(d_B = db, d_W = dw, AIC = NA, BIC = NA, converged = FALSE))
    } else {
      # Check if the optimizer actually converged (0 means successful)
      conv <- fit_try$fit$convergence == 0
      return(data.frame(d_B = db, d_W = dw, AIC = AIC(fit_try), BIC = BIC(fit_try), converged = conv))
    }
  })
  
  # Combine results and sort by lowest AIC
  res_df <- do.call(rbind, results)
  res_df <- res_df %>% arrange(AIC)
  
  cat("\nGrid search complete. Top models:\n")
  print(head(res_df))
  
  return(res_df)
}

# ============================================================
# Execution: Running the Rank Selection
# ============================================================
# Base formula: just the response and fixed effects
f_base <- value ~ 0 + trait

# Run the grid search, explicitly declaring the column names mapping to your dataset
rank_results <- select_gllm_ranks(
  data = df_long, 
  formula_base = f_base, 
  trait_col = "trait",     # Name of the column containing trait labels
  group_B = "ID",          # Name of the Between-individual grouping column
  group_W = "obs_ID",      # Name of the Within-individual grouping column
  d_b_max = 3, 
  d_w_max = 3
)

# View the full results sorted by AIC
print(rank_results)




# ============================================================
library(stringr)

# ============================================================
# C) Bootstrap-Informed Correlation Plot (Corrplot Style)
# ============================================================
build_panel_C <- function(boot_results, trait_levels) {
  
  # 1. Isolate the correlation parameters from the bootstrap results
  cor_data <- boot_results %>%
    filter(grepl("^cor_", Parameter)) %>%
    mutate(
      Level = sub("^cor_([BW])_.*", "\\1", Parameter),
      Traits = sub("^cor_[BW]_(.*)", "\\1", Parameter)
    ) %>%
    # Split the "B1_B2" string into two trait columns
    separate(Traits, into = c("Trait1", "Trait2"), sep = "_") %>%
    mutate(
      # A correlation is significant if the 95% CI does not overlap 0
      Significant = ifelse(CI_lower > 0 | CI_upper < 0, TRUE, FALSE)
    )
  
  # 2. Map coordinates for Upper Right (Between) and Lower Left (Within)
  # In ggplot, setting Y levels to rev() makes it draw top-to-bottom like a matrix
  df_B <- cor_data %>% 
    filter(Level == "B") %>%
    mutate(
      X = factor(Trait2, levels = trait_levels),
      Y = factor(Trait1, levels = rev(trait_levels))
    )
  
  df_W <- cor_data %>% 
    filter(Level == "W") %>%
    mutate(
      X = factor(Trait1, levels = trait_levels),
      Y = factor(Trait2, levels = rev(trait_levels))
    )
  
  df_plot_C <- bind_rows(df_B, df_W)
  
  # 3. Build the plot
  pC <- ggplot(df_plot_C, aes(x = X, y = Y)) +
    # Draw circles scaled by the absolute correlation estimate
    geom_point(aes(size = abs(Estimate), color = Estimate, alpha = Significant)) +
    # Draw a faint "X" over non-significant correlations
    geom_text(aes(label = ifelse(Significant, "", "×")), color = "grey50", size = 4) +
    
    scale_color_gradient2(
      low = "#E46755", mid = "white", high = "#6D9EC1", 
      limits = c(-1, 1), name = "Corr"
    ) +
    scale_size_continuous(range = c(2, 9), guide = "none") +
    scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.2), guide = "none") +
    
    labs(
      title = "C) Trait Correlations", 
      subtitle = "Upper Right: Between | Lower Left: Within\nFaded & '×' = Not Significant (95% CI overlaps 0)", 
      x = NULL, y = NULL
    ) +
    theme_minimal() + 
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
      panel.grid.major = element_line(color = "grey90"),
      panel.grid.minor = element_blank()
    )
  
  return(pC)
}

# ============================================================
# D) Integration Indices with 95% Bootstrap CIs
# ============================================================
build_panel_D <- function(boot_results, trait_levels) {
  
  # 1. Filter and clean the parameter names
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
    mutate(
      Metric = factor(Metric, levels = c("Repeatability (Rt)", 
                                         "Between Communality (c²_B)", 
                                         "Within Communality (c²_W)"))
    )
  
  # 2. Sort the traits cleanly based on their estimated Repeatability
  rt_order <- df_D %>% 
    filter(Metric == "Repeatability (Rt)") %>% 
    arrange(Estimate) %>% 
    pull(Trait)
  
  df_D <- df_D %>% 
    mutate(Trait = factor(Trait, levels = rt_order))
  
  # 3. Plot with error bars
  pD <- ggplot(df_D, aes(y = Trait, color = Metric, group = Metric)) +
    # Replaced geom_linerange with geom_errorbarh to show the 95% CIs
    geom_errorbarh(
      aes(xmin = CI_lower, xmax = CI_upper), 
      height = 0, linewidth = 1.2, alpha = 0.6,
      position = position_dodge(width = 0.6)
    ) +
    # Add the point estimate on top of the error bar
    geom_point(
      aes(x = Estimate, shape = Metric), 
      size = 3.5, alpha = 1,
      position = position_dodge(width = 0.6)
    ) +
    scale_color_manual(
      values = c("Repeatability (Rt)" = "black", 
                 "Between Communality (c²_B)" = "#E46755", 
                 "Within Communality (c²_W)" = "#6D9EC1")
    ) +
    scale_shape_manual(
      values = c("Repeatability (Rt)" = 16,        
                 "Between Communality (c²_B)" = 17, 
                 "Within Communality (c²_W)" = 15)  
    ) +
    # coord_cartesian is safer than scale_x_continuous(limits=) when dealing with CIs
    # because it won't drop error bars that stretch slightly past 1.0 due to bootstrap variance.
    coord_cartesian(xlim = c(0, 1)) +
    scale_x_continuous(breaks = seq(0, 1, 0.25)) +
    labs(
      title = "D) Trait-level Integration Indices (95% CI)", 
      x = "Proportion / Index Value", y = NULL
    ) +
    theme_bw() + 
    theme(
      legend.position = "bottom", 
      legend.title = element_blank(),
      legend.text = element_text(size = 9),
      panel.grid.minor = element_blank()
    )
  
  return(pD)
}

# Assuming you ran:
# boot_results <- bootstrap_integration_ci(fit = fit2, data = df_long, n_boot = 50, seed = 42)

trait_levels <- paste0("B", 1:n_traits)

# Generate the upgraded plots
pC_boot <- build_panel_C(boot_results, trait_levels)
pD_boot <- build_panel_D(boot_results, trait_levels)

# Combine with your previously generated ordination plots (pA and pB)
 (pC_boot | pD_boot)
