library(readxl)
library(dplyr)
library(tidyr)
library(tibble)
library(lubridate)
library(readr)     
library(glmmTMB)
library(ggplot2)
library(ggrepel)

dat_raw <- read_excel(here::here("data", "fish", "Data.xlsx"))

# ---- minimal checks ----
needed <- c(
  "Treatment","Morph","Replicate","Indiv",
  "W","TL","FL","Tmean",
  "Dtot","Velocity","Exit.time","Ang.vel",
  "Center.duration","Shelter.duration"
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
    Morph     = factor(Morph),
    Replicate = factor(Replicate),
    ID        = factor(Indiv),
    
    Round = if ("Round" %in% names(.)) suppressWarnings(as.integer(Round)) else NA_integer_,
    
    # Use Round if it exists; otherwise Date; otherwise fallback
    obs_ID = if ("Round" %in% names(.) && !all(is.na(Round))) {
      interaction(ID, Replicate, Round, drop = TRUE)
    } else if ("Date" %in% names(.) && !all(is.na(Date))) {
      interaction(ID, Replicate, Date, drop = TRUE)
    } else {
      interaction(ID, Replicate, drop = TRUE)
    },
    
    # Robust numeric parsing (fixes NA coercion warnings)
    Tmean   = readr::parse_number(as.character(Tmean)),
    Ang.vel = readr::parse_number(as.character(`Ang.vel`))
  )

# ---- transformed traits ----
dat2 <- dat %>%
  mutate(
    logW = safe_log(W),
    TL   = readr::parse_number(as.character(TL)),
    FL   = readr::parse_number(as.character(FL)),
    
    logDtot     = safe_log(Dtot),
    logVelocity = safe_log(Velocity),
    logExit     = safe_log1p(`Exit.time`),
    
    logCenter_dur  = safe_log1p(`Center.duration`),
    logShelter_dur = safe_log1p(`Shelter.duration`)
  )

trait_vars <- c(
  "logW", "TL", "FL",
  "logDtot", "logVelocity", "logExit",
  "Ang.vel", "logCenter_dur", "logShelter_dur"
)

# ---- long format (keep NAs for now; we’ll drop after scaling) ----
df_long <- dat2 %>%
  dplyr::select(ID, obs_ID, Treatment, Morph, Replicate, Tmean, all_of(trait_vars)) %>%
  pivot_longer(cols = all_of(trait_vars), names_to = "trait", values_to = "value_raw") %>%
  mutate(trait = factor(trait, levels = trait_vars)) %>%
  group_by(trait) %>%
  mutate(value = as.numeric(scale(value_raw))) %>%
  ungroup() %>%
  filter(
    is.finite(value),
    !is.na(ID), !is.na(obs_ID),
    !is.na(Treatment), !is.na(Morph), !is.na(Replicate),
    is.finite(Tmean)
  ) %>%
  dplyr::select(ID, obs_ID, trait, value, Treatment, Morph, Replicate, Tmean)

# check duplicates that will break pivot_wider() in the within plot
dup_check <- df_long %>%
  count(obs_ID, trait, name = "n") %>%
  filter(n > 1)
message("Duplicates in (obs_ID, trait): ", nrow(dup_check))

# ---- fit model (as you had) ----
d_B <- 2; d_W <- 2

fit_gllvm <- glmmTMB(
  value ~ 0 + trait +
    rr(0 + trait | ID,     d = d_B) + diag(0 + trait | ID) +
    rr(0 + trait | obs_ID, d = d_W) + diag(0 + trait | obs_ID),
  dispformula = ~ 0,
  REML = TRUE,
  data = df_long,
  control = glmmTMBControl(
    start_method = list(method = "res", jitter.sd = 0.1),
    optCtrl = list(iter.max = 1e5, eval.max = 1e5)
    )
)


fit_gllvm2 <- glmmTMB(
  value ~ 0 + trait +
    rr(0 + trait | ID,     d = d_B) + diag(0 + trait | ID) +
    rr(0 + trait | obs_ID, d = d_W) + diag(0 + trait | obs_ID),
  dispformula = ~ 0,
  REML = TRUE,
  data = df_long,
  control = glmmTMBControl(
    #start_method = list(method = "res", jitter.sd = 0.1),
    optCtrl = list(iter.max = 1e5, eval.max = 1e5)
    )
)

summary(fit_gllvm)
summary(fit_gllvm2)


# ------------------------------------------------------------
# Build formula allowing d = 0, 1, 2
# ------------------------------------------------------------
make_gllvm_formula <- function(d_B, d_W,
                               response = "value",
                               trait_var = "trait",
                               id_var = "ID",
                               obs_var = "obs_ID") {
  
  rhs <- c(paste0("0 + ", trait_var))
  
  # Between-individual part
  if (d_B == 0) {
    rhs <- c(rhs, paste0("diag(0 + ", trait_var, " | ", id_var, ")"))
  } else {
    rhs <- c(rhs,
             paste0("rr(0 + ", trait_var, " | ", id_var, ", d = ", d_B, ")"),
             paste0("diag(0 + ", trait_var, " | ", id_var, ")"))
  }
  
  # Within-individual part
  if (d_W == 0) {
    rhs <- c(rhs, paste0("diag(0 + ", trait_var, " | ", obs_var, ")"))
  } else {
    rhs <- c(rhs,
             paste0("rr(0 + ", trait_var, " | ", obs_var, ", d = ", d_W, ")"),
             paste0("diag(0 + ", trait_var, " | ", obs_var, ")"))
  }
  
  as.formula(paste(response, "~", paste(rhs, collapse = " + ")))
}

# ------------------------------------------------------------
# Fit one model
# ------------------------------------------------------------
fit_one_d_combo <- function(data, d_B, d_W,
                            iter.max = 1e5, eval.max = 1e5) {
  
  form <- make_gllvm_formula(d_B = d_B, d_W = d_W)
  
  fit <- tryCatch(
    glmmTMB(
      formula = form,
      dispformula = ~ 0,
      REML = TRUE,
      data = data,
      control = glmmTMBControl(
        optCtrl = list(iter.max = iter.max, eval.max = eval.max)
      )
    ),
    error = function(e) e
  )
  
  if (inherits(fit, "error")) {
    return(list(
      fit = NULL,
      d_B = d_B,
      d_W = d_W,
      AIC = NA_real_,
      BIC = NA_real_,
      logLik = NA_real_,
      converged = FALSE,
      note = paste("ERROR:", fit$message)
    ))
  }
  
  converged <- TRUE
  note <- "OK"
  
  if (!is.null(fit$sdr) && !isTRUE(fit$sdr$pdHess)) {
    converged <- FALSE
    note <- "pdHess_FALSE"
  }
  
  if (!is.null(fit$fit$convergence) && fit$fit$convergence != 0) {
    converged <- FALSE
    note <- paste0(note, "; optimizer_code_", fit$fit$convergence)
  }
  
  if (!is.null(fit$fit$message) && nzchar(fit$fit$message)) {
    note <- paste0(note, "; ", fit$fit$message)
  }
  
  list(
    fit = fit,
    d_B = d_B,
    d_W = d_W,
    AIC = tryCatch(as.numeric(AIC(fit)), error = function(e) NA_real_),
    BIC = tryCatch(as.numeric(BIC(fit)), error = function(e) NA_real_),
    logLik = tryCatch(as.numeric(logLik(fit)), error = function(e) NA_real_),
    converged = converged,
    note = note
  )
}

# ------------------------------------------------------------
# Search all d combinations
# ------------------------------------------------------------
find_best_d_combinations <- function(data,
                                     d_values = 0:2,
                                     iter.max = 1e5,
                                     eval.max = 1e5) {
  
  grid <- expand.grid(d_B = d_values, d_W = d_values) %>%
    as_tibble() %>%
    arrange(d_B, d_W)
  
  fits <- pmap(
    list(grid$d_B, grid$d_W),
    ~ fit_one_d_combo(
      data = data,
      d_B = ..1,
      d_W = ..2,
      iter.max = iter.max,
      eval.max = eval.max
    )
  )
  
  ranking <- tibble(
    orig_idx = seq_along(fits),
    d_B = map_int(fits, "d_B"),
    d_W = map_int(fits, "d_W"),
    AIC = map_dbl(fits, "AIC"),
    BIC = map_dbl(fits, "BIC"),
    logLik = map_dbl(fits, "logLik"),
    converged = map_lgl(fits, "converged"),
    note = map_chr(fits, "note")
  ) %>%
    arrange(AIC)
  
  best_idx <- ranking$orig_idx[1]
  best_fit <- fits[[best_idx]]$fit
  
  list(
    ranking = ranking,
    fits = fits,
    best_fit = best_fit
  )
}

####

res_search <- find_best_d_combinations(df_long, d_values = 0:2)

res_search$ranking
summary(res_search$best_fit)


# ---- extractor (fix trait stripping) ----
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
  
  traits_clean <- sub("^trait", "", rownames(Sigma_B_total))  # << FIXED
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

res <- extract_phenotypic_integration(fit_gllvm)

# ---- ordination plotting (FIX: collapse duplicates + values_fn) ----
get_ord_plot_empirical <- function(cor_mat, df_raw, level = c("between","within"), title_str = "") {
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
      group_by(obs_ID, trait) %>%                      # << collapse duplicates
      summarise(val = mean(val), .groups = "drop") %>%
      pivot_wider(names_from = trait, values_from = val, values_fn = mean) %>%
      column_to_rownames("obs_ID")
  }
  
  # align trait names safely
  common <- intersect(colnames(cor_mat), colnames(emp_data))
  cor_use <- cor_mat[common, common, drop = FALSE]
  emp_mat <- as.matrix(emp_data[, common, drop = FALSE])
  storage.mode(emp_mat) <- "double"
  
  emp_mat <- scale(emp_mat, center = TRUE, scale = FALSE)
  
  pca <- prcomp(cor_use, center = TRUE, scale. = FALSE)
  rot <- pca$rotation[, 1:2, drop = FALSE]
  
  load_df <- as.data.frame(rot)
  load_df$Trait <- rownames(load_df)
  names(load_df)[1:2] <- c("L1", "L2")
  
  scores_df <- as.data.frame(emp_mat %*% rot)
  colnames(scores_df) <- c("S1", "S2")
  
  max_score_r <- max(sqrt(scores_df$S1^2 + scores_df$S2^2), na.rm = TRUE)
  max_load_r  <- max(sqrt(load_df$L1^2 + load_df$L2^2), na.rm = TRUE)
  arrow_mult  <- 0.90 * max_score_r / max_load_r
  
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

