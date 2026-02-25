library(MASS)
library(Matrix)
library(dplyr)
library(tidyr)
library(glmmTMB)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(tibble)

set.seed(42)

# ============================================================
# 1) Setup & Simulation  (UPDATED: stronger within-individual correlations)
# ============================================================
n_ind    <- 100
n_obs    <- 10
n_traits <- 10
K        <- 2

v_ind <- 0.7
v_e   <- 0.60   # <- increased within-individual variance so within correlations are clearer
me_sd <- seq(0.04, 0.20, length.out = n_traits)  # <- reduced measurement error so within structure shows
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

# ----------------------------
# Assemble data
# ----------------------------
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
  control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
)

# ============================================================
# 3) Extraction: correlations, repeatability, communality
# ============================================================
extract_phenotypic_integration <- function(mod) {
  vc <- VarCorr(mod)$cond
  
  id_terms  <- vc[grep("^ID", names(vc))]
  obs_terms <- vc[grep("^obs_ID", names(vc))]
  
  # Heuristic: rr term is usually dense; diag term is near-diagonal
  pick_shared_unique <- function(terms) {
    mats <- lapply(terms, as.matrix)
    diag_score <- vapply(mats, function(M) mean(abs(M - diag(diag(M)))), 1.0)
    idx_unique <- which.min(diag_score)
    idx_shared <- setdiff(seq_along(mats), idx_unique)[1]
    list(shared = mats[[idx_shared]], unique = mats[[idx_unique]])
  }
  
  B <- pick_shared_unique(id_terms)
  W <- pick_shared_unique(obs_terms)
  
  Sigma_B_shared <- B$shared
  Sigma_B_unique <- B$unique
  Sigma_W_shared <- W$shared
  Sigma_W_unique <- W$unique
  
  Sigma_B_total <- Sigma_B_shared + Sigma_B_unique
  Sigma_W_total <- Sigma_W_shared + Sigma_W_unique
  
  Cor_B_total <- cov2cor(Sigma_B_total)
  Cor_W_total <- cov2cor(Sigma_W_total)
  
  V_B_total  <- diag(Sigma_B_total)
  V_W_total  <- diag(Sigma_W_total)
  V_B_shared <- diag(Sigma_B_shared)
  V_W_shared <- diag(Sigma_W_shared)
  
  traits_clean <- gsub("^trait", "", rownames(Sigma_B_total))
  dimnames(Cor_B_total) <- list(traits_clean, traits_clean)
  dimnames(Cor_W_total) <- list(traits_clean, traits_clean)
  
  tib <- tibble(
    trait = traits_clean,
    R     = V_B_total / pmax(V_B_total + V_W_total, 1e-12),
    c2_B  = V_B_shared / pmax(V_B_total, 1e-12),
    c2_W  = V_W_shared / pmax(V_W_total, 1e-12)
  )
  
  list(
    traits = traits_clean,
    cor_B  = Cor_B_total,
    cor_W  = Cor_W_total,
    R_t    = tib$R,
    c2_B   = tib$c2_B,
    c2_W   = tib$c2_W,
    trait_table = tib
  )
}

res <- extract_phenotypic_integration(fit2)

# ============================================================
# 4) Ordination plots (empirical projection)
# ============================================================
get_ord_plot_empirical <- function(cor_mat, df_raw, level, title_str) {
  
  if (level == "between") {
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
  arrow_mult  <- 0.90 * max_score_r / pmax(max_load_r, 1e-12)
  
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

pA <- get_ord_plot_empirical(res$cor_B, df_long, "between", "A) Standardized Individual Ordination")
pB <- get_ord_plot_empirical(res$cor_W, df_long, "within",  "B) Standardized Observation Ordination")

# ============================================================
# 5) Panel C: Between vs Within correlation heatmap
# ============================================================
plot_between_within_cor <- function(Cor_B, Cor_W, digits = 2,
                                    title = "C) Trait Correlations (Between vs Within)",
                                    subtitle = "Upper: Between-individual | Lower: Within-individual") {
  
  stopifnot(all(dim(Cor_B) == dim(Cor_W)))
  tr <- rownames(Cor_B)
  if (is.null(tr)) tr <- colnames(Cor_B)
  
  dfB <- as.data.frame(Cor_B) %>%
    mutate(trait_row = tr) %>%
    pivot_longer(-trait_row, names_to = "trait_col", values_to = "rB")
  
  dfW <- as.data.frame(Cor_W) %>%
    mutate(trait_row = tr) %>%
    pivot_longer(-trait_row, names_to = "trait_col", values_to = "rW")
  
  df <- left_join(dfB, dfW, by = c("trait_row", "trait_col"))
  
  ord <- setNames(seq_along(tr), tr)
  df <- df %>%
    mutate(
      i = ord[trait_row],
      j = ord[trait_col],
      r = case_when(
        j > i ~ rB,   # upper = between
        j < i ~ rW,   # lower = within
        TRUE  ~ rB
      ),
      lab = sprintf(paste0("%.", digits, "f"), r),
      trait_row = factor(trait_row, levels = rev(tr)),
      trait_col = factor(trait_col, levels = tr)
    )
  
  ggplot(df, aes(x = trait_col, y = trait_row, fill = r)) +
    geom_tile(color = "white", linewidth = 0.25) +
    geom_text(aes(label = lab), size = 3) +
    scale_fill_gradient2(limits = c(-1, 1), midpoint = 0, name = "Corr") +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL) +
    coord_fixed() +
    theme_bw() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid = element_blank()
    )
}

pC <- plot_between_within_cor(res$cor_B, res$cor_W)

# ============================================================
# 6) Panel D: Repeatability + Communality_B + Communality_W (colored lollipop lines)
# ============================================================
plot_repeatability_communality <- function(trait_table,
                                           title = "D) Repeatability and Communality",
                                           subtitle = "Points = values; colored segments aid comparison") {
  
  # Wide -> long (3 metrics)
  df_long_metrics <- trait_table %>%
    transmute(
      trait,
      Repeatability = R,
      Communality_Between = c2_B,
      Communality_Within  = c2_W
    ) %>%
    pivot_longer(-trait, names_to = "metric", values_to = "value") %>%
    mutate(
      trait = factor(trait, levels = rev(unique(trait))),
      metric = factor(metric, levels = c("Repeatability","Communality_Between","Communality_Within"))
    )
  
  # Baseline "lollipop" start at 0 for each metric/trait
  ggplot(df_long_metrics, aes(y = trait)) +
    geom_segment(aes(x = 0, xend = value, colour = metric), linewidth = 0.8, alpha = 0.9) +
    geom_point(aes(x = value, colour = metric, shape = metric), size = 3) +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
    labs(title = title, subtitle = subtitle, x = "Proportion (0–1)", y = NULL,
         colour = NULL, shape = NULL) +
    theme_bw() +
    theme(panel.grid.minor = element_blank())
}

pD <- plot_repeatability_communality(res$trait_table)

# ============================================================
# 7) Combine panels
# ============================================================
(pA | pB) / (pC | pD)


# ============================================================
# Parametric bootstrap CIs for:
#  - Between & within correlations (off-diagonals only)
#  - Repeatability (R)
#  - Communality between (c2_B) and within (c2_W)
# Requires: your extract_phenotypic_integration(mod) function already defined.
# ============================================================

# ---- helper: vectorize off-diagonal correlations (unique pairs)
vec_offdiag <- function(C) {
  stopifnot(nrow(C) == ncol(C))
  idx <- upper.tri(C, diag = FALSE)
  v <- C[idx]
  nm <- outer(rownames(C), colnames(C), paste, sep = "__")
  names(v) <- nm[idx]
  v
}

# ---- helper: refit safely
.safe_refit <- function(fit, newdata) {
  # update() usually keeps all control/settings; in difficult cases you can add:
  # control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
  update(fit, data = newdata)
}

# ---- MAIN: parametric bootstrap
boot_ci_twolevel <- function(fit,
                             B = 200,
                             conf = 0.95,
                             seed = 1,
                             progress = TRUE) {
  
  if (!is.null(seed)) set.seed(seed)
  
  alpha <- (1 - conf) / 2
  probs <- c(alpha, 1 - alpha)
  
  # original data used in the fit
  dat0 <- fit$frame
  if (is.null(dat0) || !"value" %in% names(dat0)) {
    stop("Could not find original data in fit$frame with a column named 'value'.")
  }
  
  # point estimates from the fitted model
  est0 <- extract_phenotypic_integration(fit)
  
  corB0 <- vec_offdiag(est0$cor_B)
  corW0 <- vec_offdiag(est0$cor_W)
  
  # storage
  trait_names <- est0$trait_table$trait
  nT <- length(trait_names)
  
  store_R   <- matrix(NA_real_, nrow = B, ncol = nT, dimnames = list(NULL, trait_names))
  store_c2B <- matrix(NA_real_, nrow = B, ncol = nT, dimnames = list(NULL, trait_names))
  store_c2W <- matrix(NA_real_, nrow = B, ncol = nT, dimnames = list(NULL, trait_names))
  
  store_corB <- matrix(NA_real_, nrow = B, ncol = length(corB0), dimnames = list(NULL, names(corB0)))
  store_corW <- matrix(NA_real_, nrow = B, ncol = length(corW0), dimnames = list(NULL, names(corW0)))
  
  ok <- 0L
  fail <- 0L
  
  for (b in seq_len(B)) {
    if (progress && (b %% 10 == 0 || b == 1)) {
      message("Bootstrap ", b, "/", B, " (ok=", ok, ", fail=", fail, ")")
    }
    
    # 1) simulate new response under fitted model
    ysim <- try(simulate(fit, nsim = 1)[[1]], silent = TRUE)
    if (inherits(ysim, "try-error")) { fail <- fail + 1L; next }
    
    datb <- dat0
    datb$value <- as.numeric(ysim)
    
    # 2) refit
    fitb <- try(.safe_refit(fit, datb), silent = TRUE)
    if (inherits(fitb, "try-error")) { fail <- fail + 1L; next }
    
    # 3) extract stats
    estb <- try(extract_phenotypic_integration(fitb), silent = TRUE)
    if (inherits(estb, "try-error")) { fail <- fail + 1L; next }
    
    # 4) align traits (just in case)
    tab <- estb$trait_table
    tab <- tab[match(trait_names, tab$trait), ]
    
    # store trait-level
    store_R[b, ]   <- tab$R
    store_c2B[b, ] <- tab$c2_B
    store_c2W[b, ] <- tab$c2_W
    
    # store correlations (off-diagonal)
    vb <- vec_offdiag(estb$cor_B)
    vw <- vec_offdiag(estb$cor_W)
    
    store_corB[b, ] <- vb[names(corB0)]
    store_corW[b, ] <- vw[names(corW0)]
    
    ok <- ok + 1L
  }
  
  # function to compute percentile CI columnwise
  ci_mat <- function(M) {
    lo <- apply(M, 2, quantile, probs = probs[1], na.rm = TRUE, names = FALSE)
    hi <- apply(M, 2, quantile, probs = probs[2], na.rm = TRUE, names = FALSE)
    cbind(lo = lo, hi = hi)
  }
  
  # build tidy outputs ---------------------------------------------------------
  # trait-level table with CIs
  trait_ci <- est0$trait_table %>%
    transmute(
      trait,
      R  = R,
      R_lo  = ci_mat(store_R)[, "lo"],
      R_hi  = ci_mat(store_R)[, "hi"],
      c2_B  = c2_B,
      c2_B_lo = ci_mat(store_c2B)[, "lo"],
      c2_B_hi = ci_mat(store_c2B)[, "hi"],
      c2_W  = c2_W,
      c2_W_lo = ci_mat(store_c2W)[, "lo"],
      c2_W_hi = ci_mat(store_c2W)[, "hi"]
    )
  
  # correlation CIs: parse pair names "B1__B2"
  cor_ci_tbl <- function(v0, Mstore, level_label) {
    cim <- ci_mat(Mstore)
    pairs <- strsplit(names(v0), "__", fixed = TRUE)
    tibble(
      level = level_label,
      trait1 = vapply(pairs, `[[`, "", 1),
      trait2 = vapply(pairs, `[[`, "", 2),
      r = as.numeric(v0),
      r_lo = cim[, "lo"],
      r_hi = cim[, "hi"]
    )
  }
  
  cor_ci_between <- cor_ci_tbl(corB0, store_corB, "between")
  cor_ci_within  <- cor_ci_tbl(corW0, store_corW, "within")
  
  list(
    conf = conf,
    B = B,
    ok = ok,
    fail = fail,
    trait_ci = trait_ci,
    cor_ci = bind_rows(cor_ci_between, cor_ci_within),
    # raw bootstrap draws (optional; useful for diagnostics)
    draws = list(
      R = store_R,
      c2_B = store_c2B,
      c2_W = store_c2W,
      cor_B = store_corB,
      cor_W = store_corW
    )
  )
}

# ============================================================
# Example usage:
boot <- boot_ci_twolevel(fit2, B = 200, conf = 0.95, seed = 123)
boot$trait_ci        # R + c2_B + c2_W with 95% CI
boot$cor_ci          # between + within correlations (off-diagonal) with 95% CI
# ============================================================
