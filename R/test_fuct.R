# ============================================================
# SIMULATE SITE-TRAIT DATA AND TEST glmmTMB FORMULAS
# ============================================================

rm(list = ls())

# -----------------------------
# 0. Packages
# -----------------------------
req <- c("glmmTMB", "MASS", "ape")
miss <- req[!vapply(req, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss) > 0) {
  stop("Missing packages: ", paste(miss, collapse = ", "))
}

library(glmmTMB)
library(MASS)
library(ape)

set.seed(123)

# -----------------------------
# 1. Design
# -----------------------------
S  <- 80   # number of sites
I  <- 50   # number of species
Tt <- 3    # number of traits
dB <- 1    # between-site latent rank
dW <- 1    # within-site latent rank

trait_levels <- paste0("tr", 1:Tt)
site_levels  <- paste0("site", 1:S)
sp_levels    <- paste0("sp", 1:I)

# site coordinates
site_df <- data.frame(
  site = factor(site_levels, levels = site_levels),
  lon  = runif(S, -1, 1),
  lat  = runif(S, -1, 1),
  env_temp   = rnorm(S),
  env_precip = rnorm(S)
)

# -----------------------------
# 2. Species phylogeny + covariance
# -----------------------------
tree <- ape::rtree(I, tip.label = sp_levels)
Cphy <- ape::vcv.phylo(tree, corr = TRUE)

# small ridge for numerical stability
diag(Cphy) <- diag(Cphy) + 1e-6

# -----------------------------
# 3. Species occurrence matrix
#    Make recurrence across sites reasonably common
# -----------------------------
# each species occurs in many sites, to give p/q a chance
occ_mat <- matrix(0, nrow = S, ncol = I,
                  dimnames = list(site_levels, sp_levels))

for (i in seq_len(I)) {
  n_occ <- sample(8:20, 1)
  occ_sites <- sample(site_levels, n_occ)
  occ_mat[occ_sites, i] <- 1
}

# ensure each site has enough species
for (s in seq_len(S)) {
  if (sum(occ_mat[s, ]) < 6) {
    add_sp <- sample(which(occ_mat[s, ] == 0), 6 - sum(occ_mat[s, ]))
    occ_mat[s, add_sp] <- 1
  }
}

# -----------------------------
# 4. True parameters
# -----------------------------
# trait-specific fixed effects
alpha <- c(0.0, 0.5, -0.3)
beta_temp   <- c(0.8, -0.4, 0.5)
beta_precip <- c(-0.3, 0.6, 0.2)

# non-spatial between-site reduced-rank loadings
Lambda_B <- matrix(c(0.8, -0.5, 0.4), ncol = dB)

# within-site reduced-rank loadings
Lambda_W <- matrix(c(0.6, 0.5, -0.4), ncol = dW)

# specific variances
S_B <- diag(c(0.2, 0.25, 0.2))
S_W <- diag(c(0.4, 0.35, 0.3))

# spatial variances by trait
sigma_spa <- c(0.5, 0.4, 0.45)

# non-phylogenetic species variances by trait
sigma_q <- c(0.25, 0.20, 0.22)

# phylogenetic species variances by trait
sigma_p <- c(0.35, 0.30, 0.32)

# -----------------------------
# 5. Simulate site-level non-spatial global effect u_st
# -----------------------------
zB <- matrix(rnorm(S * dB), nrow = S, ncol = dB)
sB <- MASS::mvrnorm(S, mu = rep(0, Tt), Sigma = S_B)
U  <- zB %*% t(Lambda_B) + sB
colnames(U) <- trait_levels
rownames(U) <- site_levels

# -----------------------------
# 6. Simulate spatial effect r_st
#    Here we simulate from an exponential kernel directly
# -----------------------------
coords <- as.matrix(site_df[, c("lon", "lat")])
Dsite  <- as.matrix(dist(coords))

make_exp_cov <- function(D, sigma2 = 1, range = 0.4) {
  sigma2 * exp(-D / range)
}

Rmat <- matrix(NA_real_, nrow = S, ncol = Tt,
               dimnames = list(site_levels, trait_levels))
for (t in seq_len(Tt)) {
  Kt <- make_exp_cov(Dsite, sigma2 = sigma_spa[t]^2, range = 0.5)
  diag(Kt) <- diag(Kt) + 1e-6
  Rmat[, t] <- MASS::mvrnorm(1, mu = rep(0, S), Sigma = Kt)
}

# -----------------------------
# 7. Simulate phylogenetic p_it and non-phylogenetic q_it
# -----------------------------
Pmat <- matrix(NA_real_, nrow = I, ncol = Tt,
               dimnames = list(sp_levels, trait_levels))
Qmat <- matrix(NA_real_, nrow = I, ncol = Tt,
               dimnames = list(sp_levels, trait_levels))

for (t in seq_len(Tt)) {
  Pmat[, t] <- MASS::mvrnorm(
    1, mu = rep(0, I), Sigma = sigma_p[t]^2 * Cphy
  )
  Qmat[, t] <- rnorm(I, mean = 0, sd = sigma_q[t])
}

# -----------------------------
# 8. Build long data and simulate local effect e_sit + response
# -----------------------------
rows <- list()
idx <- 1L

for (s in seq_len(S)) {
  spp_here <- sp_levels[occ_mat[s, ] == 1]
  nspp <- length(spp_here)
  
  # simulate within-site latent scores for the species present at this site
  zW_s <- matrix(rnorm(nspp * dW), nrow = nspp, ncol = dW)
  sW_s <- MASS::mvrnorm(nspp, mu = rep(0, Tt), Sigma = S_W)
  E_s  <- zW_s %*% t(Lambda_W) + sW_s
  colnames(E_s) <- trait_levels
  rownames(E_s) <- spp_here
  
  for (sp in spp_here) {
    for (t in seq_len(Tt)) {
      mu_st <- alpha[t] +
        beta_temp[t]   * site_df$env_temp[s] +
        beta_precip[t] * site_df$env_precip[s]
      
      y <- mu_st +
        Rmat[s, t] +
        U[s, t] +
        E_s[sp, t] +
        Pmat[sp, t] +
        Qmat[sp, t]
      
      rows[[idx]] <- data.frame(
        site = site_levels[s],
        species = sp,
        trait = trait_levels[t],
        value = y,
        lon = site_df$lon[s],
        lat = site_df$lat[s],
        env_temp = site_df$env_temp[s],
        env_precip = site_df$env_precip[s],
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
}

df_long <- do.call(rbind, rows)

# factors
df_long$site    <- factor(df_long$site, levels = site_levels)
df_long$species <- factor(df_long$species, levels = sp_levels)
df_long$trait   <- factor(df_long$trait, levels = trait_levels)

# site-species replicate unit for local covariance
df_long$site_species <- interaction(df_long$site, df_long$species, drop = TRUE)

# location factor for structured spatial covariance
df_long$pos <- numFactor(df_long$lon, df_long$lat)

cat("Rows:", nrow(df_long), "\n")
cat("Species recurrence summary:\n")
sp_nsites <- with(df_long, tapply(site, species, function(x) length(unique(x))))
print(summary(as.numeric(sp_nsites)))

# -----------------------------
# 9. Helper to fit safely
# -----------------------------
safe_fit <- function(formula, data, name, ...) {
  cat("\n==============================\n")
  cat("Fitting:", name, "\n")
  cat("==============================\n")
  fit <- try(
    glmmTMB(
      formula = formula,
      data = data,
      dispformula = ~ 0,
      REML = FALSE,
      ...
    ),
    silent = TRUE
  )
  
  if (inherits(fit, "try-error")) {
    cat("FAILED:\n")
    print(fit)
    return(NULL)
  } else {
    cat("SUCCESS\n")
    print(summary(fit)$AICtab)
    return(fit)
  }
}

# -----------------------------
# 10. Stepwise fitting
# -----------------------------

# baseline: u + e
fit0 <- safe_fit(
  value ~ 0 + trait +
    rr(0 + trait | site, d = dB) +
    diag(0 + trait | site) +
    rr(0 + trait | site_species, d = dW) +
    diag(0 + trait | site_species),
  data = df_long,
  name = "baseline u + e"
)

# add fixed effects
fit1 <- safe_fit(
  value ~ 0 + trait +
    (0 + trait):env_temp +
    (0 + trait):env_precip +
    rr(0 + trait | site, d = dB) +
    diag(0 + trait | site) +
    rr(0 + trait | site_species, d = dW) +
    diag(0 + trait | site_species),
  data = df_long,
  name = "fixed effects + u + e"
)

# add spatial term: candidate 1
fit_sp1 <- safe_fit(
  value ~ 0 + trait +
    (0 + trait):env_temp +
    (0 + trait):env_precip +
    exp(pos + 0 | trait) +
    rr(0 + trait | site, d = dB) +
    diag(0 + trait | site) +
    rr(0 + trait | site_species, d = dW) +
    diag(0 + trait | site_species),
  data = df_long,
  name = "spatial exp(pos + 0 | trait) + u + e"
)

# add non-phylogenetic species term using your preferred syntax
fit_q1 <- safe_fit(
  value ~ 0 + trait +
    (0 + trait):env_temp +
    (0 + trait):env_precip +
    exp(pos + 0 | trait) +
    rr(0 + trait | site, d = dB) +
    diag(0 + trait | site) +
    rr(0 + trait | site_species, d = dW) +
    diag(0 + trait | site_species) +
    diag(0 + trait | species),
  data = df_long,
  name = "spatial + u + e + q via diag(0 + trait | species)"
)

# make sure species factor levels are what you expect
df_long$species <- factor(df_long$species, levels = sp_levels)

# rename Cphy to match glmmTMB's expected term names
phylo_names <- paste0("species", levels(df_long$species))
rownames(Cphy) <- phylo_names
colnames(Cphy) <- phylo_names

# check
head(rownames(Cphy))
head(colnames(Cphy))

# add phylogenetic term: likely syntax
fit_p1 <- safe_fit(
  value ~ 0 + trait +
    (0 + trait):env_temp +
    (0 + trait):env_precip +
    exp(pos + 0 | trait) + # not trait specific
    rr(0 + trait | site, d = dB) +
    diag(0 + trait | site) +
    rr(0 + trait | site_species, d = dW) +
    diag(0 + trait | site_species) +
    diag(0 + trait | species) +
    propto(0 + species | trait, Cphy), # not trait specific
  data = df_long,
  name = "full candidate: spatial + u + e + q + p"
)

# mod <- glmmTMB(
#   value ~ 0 + trait +
#     (0 + trait):env_temp +
#     (0 + trait):env_precip +
#     exp(pos + 0 | trait) +
#     rr(0 + trait | site, d = dB) +
#     diag(0 + trait | site) +
#     rr(0 + trait | site_species, d = dW) +
#     diag(0 + trait | site_species) +
#      diag(0 + trait | species) +
#     propto(0 + species | trait, Cphy),
#   data = df_long,
#   dispformula = ~ 0,
#   REML = FALSE
# )


# -----------------------------
# 11. Inspect successful fits
# -----------------------------
ok_fits <- Filter(Negate(is.null), list(
  fit0 = fit0, fit1 = fit1, fit_sp1 = fit_sp1,
  fit_q1 = fit_q1, #fit_q2 = fit_q2,
  fit_p1 = fit_p1 #fit_p2 = fit_p2
))

cat("\nSuccessful fits:\n")
print(names(ok_fits))

AIC(fit0, fit1, fit_sp1, fit_q1, fit_p1)

