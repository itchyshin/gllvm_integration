## ============================================================
## Re-analysis (behaviour only, redundancy-reduced trait set)
##   Traits (Y): logVelocity, logExit, Ang.vel, logCenter_dur
##   Fixed effects (trait-specific): Treatment + Tmean + logW (+ Replicate)
##   Two-level reduced-rank: ID (between) + obs_ID (within)
## ============================================================

library(readxl)
library(dplyr)
library(tidyr)
library(tibble)
library(lubridate)
library(readr)
library(glmmTMB)
library(ggplot2)
library(ggrepel)
library(patchwork)

dat_raw <- read_excel(here::here("data", "fish", "Data.xlsx"))

# ---- minimal checks ----
needed <- c(
  "Treatment","Replicate","Indiv","W","Tmean",
  "Velocity","Exit.time","Ang.vel",
  "Center.duration","Shelter.duration"  # shelter not used, but kept in check in case you switch
)
miss <- setdiff(needed, names(dat_raw))
if (length(miss) > 0) stop("Missing columns in Data.xlsx: ", paste(miss, collapse = ", "))

# ---- helpers ----
safe_log  <- function(x, eps = 1e-8) log(pmax(as.numeric(x), eps))
safe_log1p <- function(x) log1p(pmax(as.numeric(x), 0))

# ---- clean types + IDs ----
dat <- dat_raw %>%
  mutate(
    Date = if ("Date" %in% names(.)) suppressWarnings(dmy(Date)) else NA,
    
    Treatment = factor(Treatment),
    Replicate = factor(Replicate),
    ID        = factor(Indiv),
    
    Round = if ("Round" %in% names(.)) suppressWarnings(as.integer(Round)) else NA_integer_,
    
    obs_ID = if ("Round" %in% names(.) && !all(is.na(Round))) {
      interaction(ID, Replicate, Round, drop = TRUE)
    } else if ("Date" %in% names(.) && !all(is.na(Date))) {
      interaction(ID, Replicate, Date, drop = TRUE)
    } else {
      interaction(ID, Replicate, drop = TRUE)
    },
    
    # robust numeric parsing
    Tmean   = parse_number(as.character(Tmean)),
    logW    = safe_log(W),
    Ang.vel = parse_number(as.character(`Ang.vel`)),
    zTmean  = as.numeric(scale(Tmean))
  )

# ---- behaviour traits (redundancy reduced) ----
dat2 <- dat %>%
  mutate(
    logVelocity   = safe_log(Velocity),
    logExit       = safe_log1p(`Exit.time`),
    logCenter_dur = safe_log1p(`Center.duration`)
    # dropped: logDtot (redundant), logShelter_dur (compositional complement)
  )

trait_vars <- c("logVelocity", "logExit", "Ang.vel", "logCenter_dur")

# ---- long format for glmmTMB rr/diag ----
df_long <- dat2 %>%
  select(ID, obs_ID, Treatment, Replicate, zTmean, logW, all_of(trait_vars)) %>%
  pivot_longer(cols = all_of(trait_vars), names_to = "trait", values_to = "value_raw") %>%
  mutate(trait = factor(trait, levels = trait_vars)) %>%
  group_by(trait) %>%
  mutate(value = as.numeric(scale(value_raw))) %>%
  ungroup() %>%
  filter(
    is.finite(value),
    !is.na(ID), !is.na(obs_ID),
    !is.na(Treatment), !is.na(Replicate),
    is.finite(zTmean), is.finite(logW)
  ) %>%
  select(ID, obs_ID, trait, value, Treatment, Replicate, zTmean, logW)

dup_check <- df_long %>% count(obs_ID, trait, name = "n") %>% filter(n > 1)
message("Duplicates in (obs_ID, trait): ", nrow(dup_check))

## ============================================================
## Fit two-level GLLVM (glmmTMB)
## ============================================================

d_B <- 2
d_W <- 2

fit_gllvm <- glmmTMB(
  value ~ 0 + trait +  (0 + trait):zTmean + 
    rr(0 + trait + (0 + trait):zTmean | ID,     d = d_B) + diag(0 + trait + (0 + trait):zTmean| ID) +
    rr(0 + trait| obs_ID, d = d_W) + diag(0 + trait| obs_ID),
  dispformula = ~ 0,
  data = df_long,
  control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
)

summary(fit_gllvm)


fit_gllvm2 <- glmmTMB(
  value ~ 0 + trait +  (0 + trait):Treatment + 
    rr(0 + trait + (0 + trait):Treatment | ID,     d = d_B) + diag(0 + trait + (0 + trait):Treatment| ID) +
    rr(0 + trait| obs_ID, d = d_W) + diag(0 + trait| obs_ID),
  dispformula = ~ 0,
  data = df_long,
  control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
)

summary(fit_gllvm2)





# ============================================================
# Continuous Dynamic Integration (Temperature)
# ============================================================
plot_continuous_integration <- function(mod, trait_vars, covariate_name = "zTmean") {
  
  nT <- length(trait_vars)
  vc <- VarCorr(mod)$cond
  
  S_shared <- as.matrix(vc[grep("^ID", names(vc))][[1]])
  S_unique <- as.matrix(vc[grep("^ID", names(vc))][[2]])
  S_total  <- S_shared + S_unique
  
  # Helper function to compute the T x T covariance matrix at a specific covariate value 'z'
  # Eq: Var(u + b*z) = Var(u) + z*Cov(u,b) + z*Cov(b,u) + z^2*Var(b)
  get_Sz <- function(S, z) {
    S_uu <- S[1:nT, 1:nT]
    S_bb <- S[(nT+1):(2*nT), (nT+1):(2*nT)]
    S_ub <- S[1:nT, (nT+1):(2*nT)]
    S_bu <- S[(nT+1):(2*nT), 1:nT]
    
    S_uu + (z * S_ub) + (z * S_bu) + ((z^2) * S_bb)
  }
  
  z_seq <- seq(-2.5, 2.5, length.out = 100)
  
  cor_data <- data.frame()
  c2_data  <- data.frame()
  
  for(z in z_seq) {
    Sz_tot <- get_Sz(S_total, z)
    Sz_sh  <- get_Sz(S_shared, z)
    
    # 1. Correlations at z
    Cz <- cov2cor(Sz_tot)
    dimnames(Cz) <- list(trait_vars, trait_vars)
    ut <- upper.tri(Cz)
    pairs <- paste0(rownames(Cz)[row(Cz)[ut]], "\nvs\n", colnames(Cz)[col(Cz)[ut]])
    
    cor_data <- rbind(cor_data, data.frame(
      Z = z, Pair = pairs, Correlation = Cz[ut]
    ))
    
    # 2. Communalities at z (Shared Var / Total Var)
    c2z <- diag(Sz_sh) / diag(Sz_tot)
    c2_data <- rbind(c2_data, data.frame(
      Z = z, Trait = trait_vars, Communality = c2z
    ))
  }
  
  # 
  p_cor <- ggplot(cor_data, aes(x = Z, y = Correlation, color = Pair)) +
    geom_line(linewidth = 1.2) +
    scale_y_continuous(limits = c(-1, 1)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    labs(title = "A) Correlation Reaction Norms", y = "Between-Ind Correlation", x = paste("Covariate (", covariate_name, ")", sep="")) +
    theme_bw(base_size = 12) + theme(legend.position = "right", legend.title = element_blank())
  
  p_c2 <- ggplot(c2_data, aes(x = Z, y = Communality, color = Trait)) +
    geom_line(linewidth = 1.2) +
    scale_color_manual(values = c("#E46755", "#6D9EC1", "#2A9D8F", "#E6A15C")) +
    scale_y_continuous(limits = c(0, 1)) +
    labs(title = "B) Communality Reaction Norms", y = "Communality (c²_B)", x = paste("Covariate (", covariate_name, ")", sep="")) +
    theme_bw(base_size = 12) + theme(legend.position = "right")
  
  return(p_cor / p_c2)
}

# Run it:
p_continuous <- plot_continuous_integration(fit_gllvm, trait_vars)
p_continuous






# ============================================================
# Categorical Dynamic Integration (Treatment vs Control)
# ============================================================
plot_categorical_integration <- function(mod, trait_vars, group_names = c("Control", "Treated")) {
  
  nT <- length(trait_vars)
  vc <- VarCorr(mod)$cond
  
  S_shared <- as.matrix(vc[grep("^ID", names(vc))][[1]])
  S_unique <- as.matrix(vc[grep("^ID", names(vc))][[2]])
  S_total  <- S_shared + S_unique
  
  get_Sz <- function(S, z) {
    S[1:nT, 1:nT] + (z * S[1:nT, (nT+1):(2*nT)]) + (z * S[(nT+1):(2*nT), 1:nT]) + ((z^2) * S[(nT+1):(2*nT), (nT+1):(2*nT)])
  }
  
  # Group 0 (Control)
  S0_tot <- get_Sz(S_total, 0)
  S0_sh  <- get_Sz(S_shared, 0)
  C0     <- cov2cor(S0_tot)
  c2_0   <- diag(S0_sh) / diag(S0_tot)
  
  # Group 1 (Treated)
  S1_tot <- get_Sz(S_total, 1)
  S1_sh  <- get_Sz(S_shared, 1)
  C1     <- cov2cor(S1_tot)
  c2_1   <- diag(S1_sh) / diag(S1_tot)
  
  dimnames(C0) <- list(trait_vars, trait_vars)
  dimnames(C1) <- list(trait_vars, trait_vars)
  
  # -------------------------------------------------------------
  # Plot A: Split Correlation Heatmap (Upper = Control, Lower = Treated)
  # -------------------------------------------------------------
  C_split <- C0
  C_split[lower.tri(C_split)] <- C1[lower.tri(C1)]
  diag(C_split) <- 1
  cor_long <- as.data.frame(as.table(C_split))
  names(cor_long) <- c("Trait1", "Trait2", "Corr")
  
  pA <- ggplot(cor_long, aes(x = Trait1, y = Trait2, fill = Corr)) +
    geom_tile(color = "white") +
    scale_fill_gradient2(low = "#E46755", mid = "white", high = "#6D9EC1", limits = c(-1, 1), name = "Corr") +
    geom_text(aes(label = sprintf("%.2f", Corr)), size = 3.5) +
    labs(title = "A) Syndrome Shift", subtitle = "Upper: Control | Lower: Treated", x = NULL, y = NULL) +
    theme_minimal(base_size = 12) + theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
  
  # -------------------------------------------------------------
  # Plot B: Communality Dumbbell Plot
  # -------------------------------------------------------------
  c2_df <- data.frame(Trait = factor(trait_vars, levels = rev(trait_vars)), Control = c2_0, Treated = c2_1)
  
  # 
  pB <- ggplot(c2_df) +
    geom_segment(aes(y = Trait, yend = Trait, x = Control, xend = Treated), color = "grey70", linewidth = 1.5) +
    geom_point(aes(y = Trait, x = Control, color = group_names[1]), size = 4) +
    geom_point(aes(y = Trait, x = Treated, color = group_names[2]), size = 4) +
    scale_color_manual(values = setNames(c("#2A9D8F", "#E46755"), group_names)) +
    scale_x_continuous(limits = c(0, 1)) +
    labs(title = "B) Integration Shift (Communality)", x = "Between-Ind Communality (c²_B)", color = "Group") +
    theme_bw(base_size = 12) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
  
  # -------------------------------------------------------------
  # Plot C: Comparative Ordination (Syndrome Rotation)
  # -------------------------------------------------------------
  # Get loadings via eigen decomposition of the shared covariance matrices
  get_loadings <- function(S_mat) {
    pca <- prcomp(cov2cor(S_mat), center = TRUE, scale. = FALSE)
    df <- as.data.frame(pca$rotation[, 1:2])
    df$Trait <- rownames(S_mat)
    names(df)[1:2] <- c("L1", "L2")
    return(df)
  }
  
  load0 <- get_loadings(S0_sh)
  load1 <- get_loadings(S1_sh)
  
  # 
  make_biplot <- function(load_df, title_str) {
    ggplot() +
      geom_segment(data = load_df, aes(x = 0, y = 0, xend = L1, yend = L2), arrow = arrow(length = unit(0.2, "cm")), linewidth = 0.8) +
      geom_text_repel(data = load_df, aes(x = L1, y = L2, label = Trait), fontface = "bold", size = 4) +
      scale_x_continuous(limits = c(-1, 1)) + scale_y_continuous(limits = c(-1, 1)) +
      labs(title = title_str, x = "Factor 1", y = "Factor 2") + theme_bw() + coord_equal()
  }
  
  pC0 <- make_biplot(load0, "C) Control Loadings")
  pC1 <- make_biplot(load1, "D) Treated Loadings")
  
  return( (pA | pB) / (pC0 | pC1) )
}

# Run it:
p_categorical <- plot_categorical_integration(fit_gllvm2, trait_vars)
p_categorical


# ============================================================
# Surprise Visualization 1: Continuous Covariate (Temperature)
# Plots Repeatability Reaction Norms across a gradient
# ============================================================

plot_R_reaction_norm <- function(mod, trait_vars, covariate_name = "zTmean") {
  
  nT <- length(trait_vars)
  vc <- VarCorr(mod)$cond
  
  # Extract total Between (ID) and Within (obs_ID) matrices
  Sigma_B <- as.matrix(vc[grep("^ID", names(vc))][[1]]) + as.matrix(vc[grep("^ID", names(vc))][[2]])
  Sigma_W <- as.matrix(vc[grep("^obs_ID", names(vc))][[1]]) + as.matrix(vc[grep("^obs_ID", names(vc))][[2]])
  
  # Define a continuous gradient from -2 SD to +2 SD (typical range of scaled temps)
  z_seq <- seq(-2.5, 2.5, length.out = 100)
  
  plot_data <- data.frame()
  
  # Loop through each trait to calculate R over the gradient (Appendix Eq. 44)
  for(t in 1:nT) {
    # Indexing: 1:nT are Intercepts. (nT+1):(2nT) are Slopes.
    var_u  <- Sigma_B[t, t]                     # Var(u)
    var_b  <- Sigma_B[t + nT, t + nT]           # Var(b)
    cov_ub <- Sigma_B[t, t + nT]                # Cov(u, b)
    var_e  <- Sigma_W[t, t]                     # Var(e)
    
    # Calculate phenotypic variance dynamically across the gradient
    # Var(u + b*z) = Var(u) + 2*z*Cov(u,b) + z^2*Var(b)
    V_B_z <- var_u + (2 * z_seq * cov_ub) + ((z_seq^2) * var_b)
    
    # Calculate Temperature-specific Repeatability
    R_z <- V_B_z / (V_B_z + var_e)
    
    plot_data <- rbind(plot_data, data.frame(
      Trait = trait_vars[t],
      Z = z_seq,
      Repeatability = R_z
    ))
  }
  
  # Clean trait names
  plot_data$Trait <- factor(plot_data$Trait, levels = trait_vars)
  
  # 
  p_temp <- ggplot(plot_data, aes(x = Z, y = Repeatability, color = Trait, group = Trait)) +
    geom_line(linewidth = 1.5, alpha = 0.85) +
    scale_color_manual(values = c("#E46755", "#6D9EC1", "#2A9D8F", "#E6A15C")) +
    scale_y_continuous(limits = c(0, max(plot_data$Repeatability)*1.1)) +
    labs(
      title = "Temperature-Specific Repeatability",
      subtitle = "Reaction norms of trait consistency across the thermal gradient",
      x = paste("Standardized Covariate (", covariate_name, ")", sep=""),
      y = expression("Repeatability " * (R[t]))
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "bottom",
      legend.title = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold")
    )
  
  return(p_temp)
}

# ============================================================
# Surprise Visualization 2: Categorical Covariate (Treatment/Sex)
# Plots Dumbbell charts showing context-specific shifts
# ============================================================

plot_R_dumbbell <- function(mod, trait_vars, group_names = c("Control (Ref)", "Treated (Shift)")) {
  
  nT <- length(trait_vars)
  vc <- VarCorr(mod)$cond
  
  Sigma_B <- as.matrix(vc[grep("^ID", names(vc))][[1]]) + as.matrix(vc[grep("^ID", names(vc))][[2]])
  Sigma_W <- as.matrix(vc[grep("^obs_ID", names(vc))][[1]]) + as.matrix(vc[grep("^obs_ID", names(vc))][[2]])
  
  plot_data <- data.frame()
  
  # Loop through traits to calculate R for Group 0 and Group 1 (Appendix Eq. 48)
  for(t in 1:nT) {
    var_u  <- Sigma_B[t, t]
    var_b  <- Sigma_B[t + nT, t + nT]
    cov_ub <- Sigma_B[t, t + nT]
    var_e  <- Sigma_W[t, t]
    
    # Group 0 (Reference / Control) -> Covariate = 0
    V_B_0 <- var_u
    R_0 <- V_B_0 / (V_B_0 + var_e)
    
    # Group 1 (Contrast / Treated) -> Covariate = 1
    # Var(u + b(1)) = Var(u) + Var(b) + 2*Cov(u,b)
    V_B_1 <- var_u + var_b + (2 * cov_ub)
    R_1 <- V_B_1 / (V_B_1 + var_e)
    
    plot_data <- rbind(plot_data, data.frame(
      Trait = trait_vars[t],
      R_Control = R_0,
      R_Treated = R_1
    ))
  }
  
  plot_data$Trait <- factor(plot_data$Trait, levels = rev(trait_vars))
  
  # Reshape for easier plotting
  df_long <- plot_data %>% 
    pivot_longer(cols = c(R_Control, R_Treated), names_to = "Group", values_to = "Repeatability") %>%
    mutate(Group = ifelse(Group == "R_Control", group_names[1], group_names[2]))
  
  # 
  p_dumb <- ggplot(plot_data) +
    # Draw the barbell line connecting the two groups
    geom_segment(aes(y = Trait, yend = Trait, x = R_Control, xend = R_Treated), 
                 color = "grey70", linewidth = 1.5) +
    # Add points for Control (Group 0)
    geom_point(aes(y = Trait, x = R_Control, color = group_names[1]), size = 5) +
    # Add points for Treated (Group 1)
    geom_point(aes(y = Trait, x = R_Treated, color = group_names[2]), size = 5) +
    
    scale_color_manual(values = setNames(c("#2A9D8F", "#E46755"), group_names)) +
    scale_x_continuous(limits = c(0, max(df_long$Repeatability)*1.1)) +
    labs(
      title = "Treatment-Specific Repeatability",
      subtitle = "Shifts in trait consistency between environmental contexts",
      x = expression("Repeatability " * (R[t])),
      y = NULL,
      color = "Context"
    ) +
    theme_bw(base_size = 14) +
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold")
    )
  
  return(p_dumb)
}

# ============================================================
# Execute the plots!
# ============================================================
# Plot 1: Temperature Reaction Norms (using fit_gllvm)
p_Temp_Rxn <- plot_R_reaction_norm(fit_gllvm, trait_vars, covariate_name = "Temperature (z)")

# Plot 2: Treatment Dumbbell Plot (using fit_gllvm2)
p_Treat_Shift <- plot_R_dumbbell(fit_gllvm2, trait_vars, group_names = c("Reference", "Treated"))

# Combine them for a stunning multi-panel layout
p_Temp_Rxn | p_Treat_Shift

## ============================================================
## Re-analysis (behaviour only, redundancy-reduced trait set)
##   Traits (Y): logVelocity, logExit, Ang.vel, logCenter_dur
##   Two-level reduced-rank: ID (between) + obs_ID (within)
##   Fits TWO models with one pipeline + aligned plots:
##     Model 1: trait-specific zTmean slopes (continuous RN)
##     Model 2: trait-specific Treatment slopes (categorical grouping)
## ============================================================

suppressPackageStartupMessages({
  library(here)
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(lubridate)
  library(readr)
  library(glmmTMB)
  library(ggplot2)
  library(ggrepel)
  library(patchwork)
})

## ----------------------------
## Helpers
## ----------------------------
safe_log  <- function(x, eps = 1e-8) log(pmax(as.numeric(x), eps))
safe_log1p <- function(x) log1p(pmax(as.numeric(x), 0))

assert_has_cols <- function(dat, needed) {
  miss <- setdiff(needed, names(dat))
  if (length(miss) > 0) stop("Missing columns: ", paste(miss, collapse = ", "))
  invisible(TRUE)
}

## ----------------------------
## Data prep
## ----------------------------
read_and_make_long <- function(path_xlsx,
                               trait_vars = c("logVelocity", "logExit", "Ang.vel", "logCenter_dur")) {
  
  dat_raw <- read_excel(path_xlsx)
  
  needed <- c(
    "Treatment","Replicate","Indiv","W","Tmean",
    "Velocity","Exit.time","Ang.vel",
    "Center.duration","Shelter.duration"
  )
  assert_has_cols(dat_raw, needed)
  
  dat <- dat_raw %>%
    mutate(
      Date = if ("Date" %in% names(.)) suppressWarnings(dmy(Date)) else NA,
      
      Treatment = factor(Treatment),
      Replicate = factor(Replicate),
      ID        = factor(Indiv),
      
      Round = if ("Round" %in% names(.)) suppressWarnings(as.integer(Round)) else NA_integer_,
      
      obs_ID = if ("Round" %in% names(.) && !all(is.na(Round))) {
        interaction(ID, Replicate, Round, drop = TRUE)
      } else if ("Date" %in% names(.) && !all(is.na(Date))) {
        interaction(ID, Replicate, Date, drop = TRUE)
      } else {
        interaction(ID, Replicate, drop = TRUE)
      },
      
      Tmean   = parse_number(as.character(Tmean)),
      logW    = safe_log(W),
      Ang.vel = parse_number(as.character(`Ang.vel`)),
      zTmean  = as.numeric(scale(Tmean))
    )
  
  dat2 <- dat %>%
    mutate(
      logVelocity   = safe_log(Velocity),
      logExit       = safe_log1p(`Exit.time`),
      logCenter_dur = safe_log1p(`Center.duration`)
    )
  
  df_long <- dat2 %>%
    select(ID, obs_ID, Treatment, Replicate, zTmean, logW, all_of(trait_vars)) %>%
    pivot_longer(cols = all_of(trait_vars), names_to = "trait", values_to = "value_raw") %>%
    mutate(trait = factor(trait, levels = trait_vars)) %>%
    group_by(trait) %>%
    mutate(value = as.numeric(scale(value_raw))) %>%
    ungroup() %>%
    filter(
      is.finite(value),
      !is.na(ID), !is.na(obs_ID),
      !is.na(Treatment), !is.na(Replicate),
      is.finite(zTmean), is.finite(logW)
    ) %>%
    select(ID, obs_ID, trait, value, Treatment, Replicate, zTmean, logW)
  
  dup_check <- df_long %>% count(obs_ID, trait, name = "n") %>% filter(n > 1)
  message("Duplicates in (obs_ID, trait): ", nrow(dup_check))
  
  df_long
}

## ----------------------------
## Model builder (one function for BOTH models)
## ----------------------------
fit_twolevel_rr <- function(df_long, slope_var = c("zTmean", "Treatment"),
                            d_B = 2, d_W = 2,
                            iter.max = 1e5, eval.max = 1e5) {
  
  slope_var <- match.arg(slope_var)
  if (!slope_var %in% names(df_long)) stop("slope_var not found in df_long: ", slope_var)
  
  # Build formula pieces safely as strings, then as.formula()
  # NOTE: fixed effects include trait-specific slopes for slope_var
  fe <- paste0("0 + trait + (0 + trait):", slope_var)
  
  re_ID  <- paste0(
    "rr(0 + trait + (0 + trait):", slope_var, " | ID, d = d_B) + ",
    "diag(0 + trait + (0 + trait):", slope_var, " | ID)"
  )
  re_obs <- "rr(0 + trait | obs_ID, d = d_W) + diag(0 + trait | obs_ID)"
  
  fml <- as.formula(paste("value ~", fe, "+", re_ID, "+", re_obs))
  
  glmmTMB(
    formula = fml,
    dispformula = ~ 0,
    data = df_long,
    control = glmmTMBControl(optCtrl = list(iter.max = iter.max, eval.max = eval.max))
  )
}

## ----------------------------
## Extraction utilities that ALWAYS work with augmented (random-slope) covariance
##   - returns trait-level intercept blocks only (T x T)
##   - plus Rt and communalities based on intercept blocks
## ----------------------------
extract_traitlevel <- function(mod) {
  vc <- VarCorr(mod)$cond
  id_terms  <- vc[grep("^ID", names(vc))]
  obs_terms <- vc[grep("^obs_ID", names(vc))]
  
  Sigma_B_shared <- as.matrix(id_terms[[1]])
  Sigma_B_unique <- as.matrix(id_terms[[2]])
  Sigma_W_shared <- as.matrix(obs_terms[[1]])
  Sigma_W_unique <- as.matrix(obs_terms[[2]])
  
  Sigma_B_total <- Sigma_B_shared + Sigma_B_unique
  Sigma_W_total <- Sigma_W_shared + Sigma_W_unique
  
  # Clean names
  rnB <- sub("^trait", "", rownames(Sigma_B_total))
  rnW <- sub("^trait", "", rownames(Sigma_W_total))
  
  # Intercept-only indices (no ":" term)
  idxB_int <- !grepl(":", rnB)
  idxW_int <- !grepl(":", rnW)
  
  SBsh_int <- Sigma_B_shared[idxB_int, idxB_int, drop = FALSE]
  SBun_int <- Sigma_B_unique[idxB_int, idxB_int, drop = FALSE]
  SWsh_int <- Sigma_W_shared[idxW_int, idxW_int, drop = FALSE]
  SWun_int <- Sigma_W_unique[idxW_int, idxW_int, drop = FALSE]
  
  SB_int <- SBsh_int + SBun_int
  SW_int <- SWsh_int + SWun_int
  
  traits <- rnB[idxB_int]
  dimnames(SB_int) <- list(traits, traits)
  dimnames(SW_int) <- list(traits, traits)
  
  cor_B <- cov2cor(SB_int)
  cor_W <- cov2cor(SW_int)
  
  VB  <- diag(SB_int)
  VW  <- diag(SW_int)
  VBsh <- diag(SBsh_int)
  VWsh <- diag(SWsh_int)
  
  Rt  <- VB / (VB + VW)
  c2B <- VBsh / pmax(VB, 1e-12)
  c2W <- VWsh / pmax(VW, 1e-12)
  
  list(
    traits = traits,
    Sigma_B = SB_int, Sigma_W = SW_int,
    cor_B = cor_B, cor_W = cor_W,
    Rt = Rt, c2_B = c2B, c2_W = c2W
  )
}

## ----------------------------
## Plotters (aligned triangles + ordinations + indices)
## ----------------------------
plot_upper_lower_cor <- function(cor_upper, cor_lower,
                                 title = "", subtitle = "", digits = 2) {
  common <- intersect(rownames(cor_upper), rownames(cor_lower))
  common <- common[order(common)]
  
  U <- cor_upper[common, common, drop = FALSE]
  L <- cor_lower[common, common, drop = FALSE]
  
  comb <- U
  comb[lower.tri(comb)] <- L[lower.tri(L)]
  diag(comb) <- 1
  
  cor_long <- as.data.frame(as.table(comb))
  names(cor_long) <- c("Trait1", "Trait2", "Corr")
  
  ggplot(cor_long, aes(x = Trait1, y = Trait2, fill = Corr)) +
    geom_tile(color = "white") +
    scale_fill_gradient2(limits = c(-1, 1), name = "Corr") +
    geom_text(aes(label = sprintf(paste0("%.", digits, "f"), Corr)), size = 2.6) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank())
}

get_ord_plot_empirical <- function(cor_mat, df_raw,
                                   level = c("between","within"),
                                   title_str = "") {
  
  level <- match.arg(level)
  
  if (level == "between") {
    emp_data <- df_raw %>%
      group_by(ID, trait) %>%
      summarise(val = mean(value), .groups = "drop") %>%
      pivot_wider(names_from = trait, values_from = val, values_fn = mean) %>%
      column_to_rownames("ID")
  } else {
    emp_data <- df_raw %>%
      group_by(ID, trait) %>%
      mutate(val = value - mean(value)) %>%
      ungroup() %>%
      group_by(obs_ID, trait) %>%
      summarise(val = mean(val), .groups = "drop") %>%
      pivot_wider(names_from = trait, values_from = val, values_fn = mean) %>%
      column_to_rownames("obs_ID")
  }
  
  common <- intersect(colnames(cor_mat), colnames(emp_data))
  cor_use <- cor_mat[common, common, drop = FALSE]
  emp_mat <- as.matrix(emp_data[, common, drop = FALSE])
  storage.mode(emp_mat) <- "double"
  emp_mat <- scale(emp_mat, center = TRUE, scale = FALSE)
  
  # PCA on correlation to get rotation; then project empirical scores
  pca <- prcomp(cor_use, center = TRUE, scale. = FALSE)
  rot <- pca$rotation[, 1:2, drop = FALSE]
  
  load_df <- as.data.frame(rot)
  load_df$Trait <- rownames(load_df)
  names(load_df)[1:2] <- c("L1", "L2")
  
  scores_df <- as.data.frame(emp_mat %*% rot)
  colnames(scores_df) <- c("S1", "S2")
  
  max_score_r <- max(sqrt(scores_df$S1^2 + scores_df$S2^2), na.rm = TRUE)
  max_load_r  <- max(sqrt(load_df$L1^2 + load_df$L2^2), na.rm = TRUE)
  arrow_mult  <- 0.90 * max_score_r / pmax(max_load_r, 1e-12)
  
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
    labs(title = title_str, x = "Factor 1", y = "Factor 2") +
    theme_bw() +
    theme(panel.grid.minor = element_blank()) +
    coord_equal()
}

plot_indices <- function(res, title = "Trait-level integration indices") {
  icc_df <- tibble(
    Trait = res$traits,
    R_t   = as.numeric(res$Rt),
    c2_B  = as.numeric(res$c2_B),
    c2_W  = as.numeric(res$c2_W)
  ) %>%
    arrange(R_t) %>%
    mutate(Trait = factor(Trait, levels = Trait))
  
  icc_long <- icc_df %>%
    pivot_longer(cols = c(R_t, c2_B, c2_W), names_to = "Metric", values_to = "Value") %>%
    mutate(
      Metric = factor(
        Metric,
        levels = c("R_t", "c2_B", "c2_W"),
        labels = c("Repeatability (Rt)", "Between communality (c²_B)", "Within communality (c²_W)")
      )
    )
  
  ggplot(icc_long, aes(y = Trait, color = Metric, group = Metric)) +
    geom_linerange(aes(xmin = 0, xmax = Value), linewidth = 1.5, alpha = 0.6,
                   position = position_dodge(width = 0.6)) +
    geom_point(aes(x = Value, shape = Metric), size = 3.5, alpha = 0.9,
               position = position_dodge(width = 0.6)) +
    coord_cartesian(xlim = c(0, 1)) +
    scale_x_continuous(breaks = seq(0, 1, 0.25)) +
    labs(title = title, x = "Proportion / index", y = NULL) +
    theme_bw() +
    theme(legend.position = "bottom", legend.title = element_blank(),
          panel.grid.minor = element_blank())
}

## ----------------------------
## Main run
## ----------------------------
path_xlsx <- here::here("data", "fish", "Data.xlsx")

trait_vars <- c("logVelocity", "logExit", "Ang.vel", "logCenter_dur")
df_long <- read_and_make_long(path_xlsx, trait_vars = trait_vars)

d_B <- 2
d_W <- 2

message("\n--- Fitting Model 1 (zTmean slopes) ---")
fit_zT <- fit_twolevel_rr(df_long, slope_var = "zTmean", d_B = d_B, d_W = d_W)
print(summary(fit_zT))

message("\n--- Fitting Model 2 (Treatment slopes) ---")
fit_Tr <- fit_twolevel_rr(df_long, slope_var = "Treatment", d_B = d_B, d_W = d_W)
print(summary(fit_Tr))

## Extract trait-level intercept blocks + indices
res_zT <- extract_traitlevel(fit_zT)
res_Tr <- extract_traitlevel(fit_Tr)

## Ordinations (using each model separately)
pA1 <- get_ord_plot_empirical(res_zT$cor_B, df_long, "between", "A1) Between syndrome (zTmean model)")
pB1 <- get_ord_plot_empirical(res_zT$cor_W, df_long, "within",  "B1) Within plasticity (zTmean model)")

pA2 <- get_ord_plot_empirical(res_Tr$cor_B, df_long, "between", "A2) Between syndrome (Treatment model)")
pB2 <- get_ord_plot_empirical(res_Tr$cor_W, df_long, "within",  "B2) Within plasticity (Treatment model)")

## Triangles: compare models (upper = zTmean, lower = Treatment)
pC_B <- plot_upper_lower_cor(
  res_zT$cor_B, res_Tr$cor_B,
  title = "C) Between-individual correlations (model comparison)",
  subtitle = "Upper: zTmean model | Lower: Treatment model"
)
pC_W <- plot_upper_lower_cor(
  res_zT$cor_W, res_Tr$cor_W,
  title = "D) Within-individual correlations (model comparison)",
  subtitle = "Upper: zTmean model | Lower: Treatment model"
)

## Indices (show both models side-by-side)
pE1 <- plot_indices(res_zT, title = "E1) Indices (zTmean model)")
pE2 <- plot_indices(res_Tr, title = "E2) Indices (Treatment model)")

## Combine (you can rearrange freely)
final_plot <-
  (pA1 | pB1) / (pA2 | pB2) / (pC_B | pC_W) / (pE1 | pE2)

print(final_plot)

## Optional: save
# ggsave("fish_rr_models_compare.png", final_plot, width = 12, height = 16, dpi = 300)




