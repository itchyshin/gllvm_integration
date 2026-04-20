# =============================================================================
# gllvm2lev: Comprehensive Demo
# =============================================================================
# Run this script in RStudio to see all package capabilities.
# Each section is self-contained -- you can run them one at a time.

library(gllvm2lev)
library(tidyr)
library(dplyr)

# =============================================================================
# 1. SIMULATE DATA
# =============================================================================

sim <- simulate_twolevel(
  n_individuals = 200,
  n_repeats     = 10,
  n_traits      = 6,
  d_B           = 1,
  d_W           = 1,
  repeatability = 0.5,
  signal_B      = "strong",
  signal_W      = "moderate",
  profile_B     = "moderate",
  signal_W      = "strong",
  profile_B     = "flat",
  profile_W     = "flat",
  seed          = 777
)

head(sim$dat_long)
str(sim$truth)

# True parameters
sim$truth$repeatability
sim$truth$communality_B
sim$truth$communality_W
round(sim$truth$R_B, 3)
round(sim$truth$R_W, 3)

# =============================================================================
# 2. SELECT LATENT RANKS (d_B, d_W)
# =============================================================================

rs <- select_rank(
  sim$dat_long,
  response    = "value",
  trait       = "trait",
  individual  = "ID",
  observation = "obs_ID",
  d_B_max     = 2,
  d_W_max     = 2,
  criterion   = "AIC",
  verbose     = TRUE
)

rs                      # prints the grid and best model
rs$d_B_best             # should recover d_B = 2
rs$d_W_best             # should recover d_W = 1

# =============================================================================
# 3. FIT THE MODEL
# =============================================================================

fit <- fit_twolevel(
  sim$dat_long,
  response    = "value",
  trait       = "trait",
  individual  = "ID",
  observation = "obs_ID",
  d_B         = rs$d_B_best,
  d_W         = rs$d_W_best
)

fit                     # compact print
check_convergence(fit)  # convergence diagnostics

# =============================================================================
# 4. SUMMARY -- with SE for fixed effects
# =============================================================================

s <- summary(fit)
print(s)
# Note: fixed effects now show Estimate, Std.Error, z value, Pr(>|z|)

# =============================================================================
# 5. SUMMARY -- with bootstrap CIs for ALL derived quantities
# =============================================================================
# This takes ~1-2 minutes with n_boot = 100

s_ci <- summary(fit, ci = TRUE, n_boot = 100, seed = 1)
print(s_ci)
# Now shows CIs for:
#   - Repeatability (per trait)
#   - Communality_B (per trait)
#   - Communality_W (per trait)
#   - Correlations (off-diagonal pairs, both levels)

# =============================================================================
# 6. TIDY DATA FRAME -- for tables and export
# =============================================================================

df <- as.data.frame(s_ci)
print(df, n = 50)
# Columns: trait, level, quantity, estimate, std_error, z_value, p_value, lower, upper
# Includes: fixed_effect, repeatability, communality, correlation rows

# Filter to just correlations with CIs
df |> filter(quantity == "correlation")

# Filter to repeatability
df |> filter(quantity == "repeatability")

# =============================================================================
# 7. confint() -- direct CI access
# =============================================================================

ci_rep <- confint(fit, parm = "repeatability", n_boot = 100, seed = 1)
ci_rep$estimate
ci_rep$lower
ci_rep$upper

# =============================================================================
# 8. INDIVIDUAL EXTRACTORS
# =============================================================================

extract_repeatability(fit)
extract_communality(fit, "B")
extract_communality(fit, "W")

# =============================================================================
# 9. PLOTS -- Correlation heatmap (combined: upper=B, lower=W)
# =============================================================================

plot(fit, type = "correlation")

# Single level
plot(fit, type = "correlation", level = "B")
plot(fit, type = "correlation", level = "W")

# =============================================================================
# 10. PLOTS -- Integration indices (dot-and-whisker with CIs)
# =============================================================================

# Without CIs
plot(fit, type = "integration")

# With bootstrap CIs (pass pre-computed summary to avoid refitting)
plot(fit, type = "integration", summary_obj = s_ci)

# =============================================================================
# 11. PLOTS -- Variance decomposition (stacked bars)
# =============================================================================

plot(fit, type = "variance")

# =============================================================================
# 12. PLOTS -- Factor loadings heatmap
# =============================================================================

plot(fit, type = "loadings")
plot(fit, type = "loadings", level = "B")
plot(fit, type = "loadings", level = "W")

# =============================================================================
# 13. PLOTS -- Ordination (static ggplot2)
# =============================================================================

# Adapts to d: d_B=2 gives a 2D biplot, d_W=1 gives a 1D plot
plot(fit, type = "ordination")

# Single level
plot(fit, type = "ordination", level = "B")
plot(fit, type = "ordination", level = "W")

# =============================================================================
# 14. PLOTS -- Interactive ordination (plotly)
# =============================================================================

# 2D interactive (d_B = 2)
plot(fit, type = "ordination_interactive", level = "B")

# 1D interactive (d_W = 1)
plot(fit, type = "ordination_interactive", level = "W")

# =============================================================================
# 15. PLOTS -- Diagnostics (DHARMa residuals)
# =============================================================================

# Requires DHARMa: install.packages("DHARMa")
if (requireNamespace("DHARMa", quietly = TRUE)) {
  plot(fit, type = "diagnostics")
}

# =============================================================================
# 16. REAL DATA -- Red knot example
# =============================================================================

data(redknots)
str(redknots)

trait_cols <- c("mass", "gizzard", "BMR_W",
                "activity_logit", "feeding_logit", "exploration_logit")

knots_long <- redknots |>
  pivot_longer(
    cols      = all_of(trait_cols),
    names_to  = "trait",
    values_to = "value"
  ) |>
  mutate(trait = factor(trait, levels = trait_cols)) |>
  filter(!is.na(value))

fit_knots <- fit_twolevel(
  knots_long,
  response    = "value",
  trait       = "trait",
  individual  = "RNR",
  observation = "obs_ID",
  d_B         = 1,
  d_W         = 1
)

check_convergence(fit_knots)

s_knots <- summary(fit_knots)
print(s_knots)

# All plots on real data
plot(fit_knots, type = "correlation")
plot(fit_knots, type = "integration")
plot(fit_knots, type = "variance")
plot(fit_knots, type = "loadings")
plot(fit_knots, type = "ordination")

# =============================================================================
# 17. REAL DATA -- Arctic charr example
# =============================================================================

data(charr)
str(charr)

charr_traits <- c("logW", "TL", "FL", "logDtot", "logVelocity",
                   "logExit", "Ang.vel", "logCenter_dur", "logShelter_dur")

charr_long <- charr |>
  pivot_longer(
    cols      = all_of(charr_traits),
    names_to  = "trait",
    values_to = "value"
  ) |>
  mutate(trait = factor(trait, levels = charr_traits)) |>
  filter(!is.na(value))

# Scale traits to comparable units (important for multi-trait models)
charr_long <- charr_long |>
  group_by(trait) |>
  mutate(value = as.numeric(scale(value))) |>
  ungroup()

fit_charr <- fit_twolevel(
  charr_long,
  response    = "value",
  trait       = "trait",
  individual  = "ID",
  observation = "obs_ID",
  d_B         = 2,
  d_W         = 1
)

check_convergence(fit_charr)

s_charr <- summary(fit_charr)
print(s_charr)

plot(fit_charr, type = "correlation")
plot(fit_charr, type = "integration")
plot(fit_charr, type = "variance")
plot(fit_charr, type = "loadings")
plot(fit_charr, type = "ordination", level = "B")
plot(fit_charr, type = "ordination_interactive", level = "B")

# =============================================================================
# 18. COMPARE TRUE vs FITTED (simulation recovery)
# =============================================================================

cat("\n=== Parameter Recovery ===\n")

data.frame(
  trait          = sim$truth$trait_names,
  rep_true       = round(sim$truth$repeatability, 3),
  rep_fitted     = round(s$repeatability, 3),
  commB_true     = round(sim$truth$communality_B, 3),
  commB_fitted   = round(s$communality_B, 3)
)

cat("\nTrue between-level correlation:\n")
round(sim$truth$R_B, 3)
cat("\nFitted between-level correlation:\n")
round(s$R_B, 3)
