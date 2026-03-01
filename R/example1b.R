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
  value ~ 0 + trait + 
    rr(0 + trait + (0 + trait)*zTmean | ID,     d = d_B) + diag(0 + trait + (0 + trait)*zTmean| ID) +
    rr(0 + trait| obs_ID, d = d_W) + diag(0 + trait| obs_ID),
  dispformula = ~ 0,
  data = df_long,
  control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
)

summary(fit_gllvm)


# fit_gllvm2 <- glmmTMB(
#   value ~ 0 + trait +
#     (0 + trait):(Tmean + logW ) +
#     rr(0 + trait*Treatment | ID,     d = d_B) + diag(0 + trait*Treatment | ID) +
#    #rr(0 + trait*Treatment | obs_ID, d = d_W) + 
#     diag(0 + trait*Treatment | obs_ID),
#   dispformula = ~ 0,
#   data = df_long,
#   control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
# )
# 
# summary(fit_gllvm2)

## ============================================================
## Extractor (between/within cor, Rt, communalities)
## ============================================================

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
  
  traits_clean <- sub("^trait", "", rownames(Sigma_B_total))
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

## ============================================================
## Ordination plots (robust to duplicates)
## ============================================================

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

pA <- get_ord_plot_empirical(res$cor_B, df_long, "between", "A) Between-individual syndrome")
pB <- get_ord_plot_empirical(res$cor_W, df_long, "within",  "B) Within-individual plasticity")

## ============================================================
## C) Correlation heatmap (Between upper, Within lower)
## ============================================================

combined_cor <- res$cor_B
combined_cor[lower.tri(combined_cor)] <- res$cor_W[lower.tri(res$cor_W)]
diag(combined_cor) <- 1

cor_long <- as.data.frame(as.table(combined_cor))
names(cor_long) <- c("Trait1", "Trait2", "Corr")

pC <- ggplot(cor_long, aes(x = Trait1, y = Trait2, fill = Corr)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(limits = c(-1, 1), name = "Corr") +
  geom_text(aes(label = sprintf("%.2f", Corr)), size = 2.6) +
  labs(
    title = "C) Trait correlations",
    subtitle = "Upper: Between-individual | Lower: Within-individual",
    x = NULL, y = NULL
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())

## ============================================================
## D) Integration indices
## ============================================================

icc_df <- tibble(
  Trait = res$traits,
  R_t   = as.numeric(res$R_t),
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

pD <- ggplot(icc_long, aes(y = Trait, color = Metric, group = Metric)) +
  geom_linerange(aes(xmin = 0, xmax = Value), linewidth = 1.5, alpha = 0.6,
                 position = position_dodge(width = 0.6)) +
  geom_point(aes(x = Value, shape = Metric), size = 3.5, alpha = 0.9,
             position = position_dodge(width = 0.6)) +
  coord_cartesian(xlim = c(0, 1)) +
  scale_x_continuous(breaks = seq(0, 1, 0.25)) +
  labs(title = "D) Trait-level integration indices", x = "Proportion / index", y = NULL) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank(), panel.grid.minor = element_blank())

## ============================================================
## Combine plots
## ============================================================
(pA | pB) / (pC | pD)