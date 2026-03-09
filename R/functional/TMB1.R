library(TMB)
library(here)
library(ggplot2)

## ============================================================
## 1. Compile and load TMB model
## ============================================================

compile("R/site_trait_lvm.cpp")
dyn.load(dynlib("R/site_trait_lvm"))

## ============================================================
## 2. Helper for fixed-effect design matrix
## ============================================================

make_X <- function(dat, fixed_formula) {
  model.matrix(fixed_formula, data = dat)
}

## ============================================================
## 3. Main fitting function
## ============================================================

fit_site_trait_lvm <- function(dat, fixed_formula = ~ 1,
                               k_site = 2, k_spp = 2) {
  
  dat <- dat[complete.cases(dat), ]
  
  dat$site_id    <- as.integer(factor(dat$site)) - 1L
  dat$species_id <- as.integer(factor(dat$species)) - 1L
  dat$trait_id   <- as.integer(factor(dat$trait)) - 1L
  
  site_levels    <- levels(factor(dat$site))
  species_levels <- levels(factor(dat$species))
  trait_levels   <- levels(factor(dat$trait))
  
  X <- make_X(dat, fixed_formula)
  
  nsite  <- length(unique(dat$site_id))
  nspp   <- length(unique(dat$species_id))
  ntrait <- length(unique(dat$trait_id))
  p      <- ncol(X)
  
  data_tmb <- list(
    y = dat$y,
    site_id = dat$site_id,
    species_id = dat$species_id,
    trait_id = dat$trait_id,
    X = X,
    nsite = nsite,
    nspp = nspp,
    ntrait = ntrait,
    k_site = k_site,
    k_spp = k_spp
  )
  
  par_tmb <- list(
    B = matrix(0, p, ntrait),
    Z_site = matrix(rnorm(nsite * k_site, sd = 0.1), nsite, k_site),
    L_site = matrix(rnorm(ntrait * k_site, sd = 0.1), ntrait, k_site),
    Z_spp = matrix(rnorm(nspp * k_spp, sd = 0.1), nspp, k_spp),
    L_spp = matrix(rnorm(ntrait * k_spp, sd = 0.1), ntrait, k_spp),
    log_sigma_e = rep(log(sd(dat$y, na.rm = TRUE) / 2), ntrait)
  )
  
  obj <- MakeADFun(
    data = data_tmb,
    parameters = par_tmb,
    random = c("Z_site", "Z_spp"),
    DLL = "site_trait_lvm",
    silent = TRUE
  )
  
  opt <- nlminb(obj$par, obj$fn, obj$gr)
  
  obj$env$last.par.best <- opt$par
  rep <- sdreport(obj)
  est <- obj$env$parList(obj$env$last.par.best)
  
  colnames(est$B) <- trait_levels
  rownames(est$B) <- colnames(X)
  
  colnames(est$L_site) <- paste0("siteLV", seq_len(k_site))
  rownames(est$L_site) <- trait_levels
  
  colnames(est$L_spp) <- paste0("sppLV", seq_len(k_spp))
  rownames(est$L_spp) <- trait_levels
  
  colnames(est$Z_site) <- paste0("siteLV", seq_len(k_site))
  rownames(est$Z_site) <- site_levels
  
  colnames(est$Z_spp) <- paste0("sppLV", seq_len(k_spp))
  rownames(est$Z_spp) <- species_levels
  
  names(est$log_sigma_e) <- trait_levels
  
  list(
    opt = opt,
    obj = obj,
    rep = rep,
    est = est,
    data = dat,
    X = X,
    site_levels = site_levels,
    species_levels = species_levels,
    trait_levels = trait_levels
  )
}

## ============================================================
## 4. Simple inspection helper
## ============================================================

inspect_site_trait_lvm <- function(fit) {
  cat("\n============================\n")
  cat("Model fit summary\n")
  cat("============================\n")
  cat("Convergence code:", fit$opt$convergence, "\n")
  cat("Message:", fit$opt$message, "\n")
  cat("Objective:", fit$opt$objective, "\n\n")
  
  cat("Fixed effects (B):\n")
  print(round(fit$est$B, 3))
  
  cat("\nSite loadings (L_site):\n")
  print(round(fit$est$L_site, 3))
  
  cat("\nSpecies loadings (L_spp):\n")
  print(round(fit$est$L_spp, 3))
  
  cat("\nResidual SD by trait:\n")
  print(round(exp(fit$est$log_sigma_e), 3))
  
  invisible(NULL)
}

## ============================================================
## 5. Simulate a small test dataset
## ============================================================

simulate_site_trait_data <- function(
    nsite = 20,
    nspp = 30,
    ntrait = 4,
    k_site = 2,
    k_spp = 2,
    obs_per_site = 18,
    seed = 123
) {
  set.seed(seed)
  
  site_names  <- paste0("site_", seq_len(nsite))
  spp_names   <- paste0("sp_", seq_len(nspp))
  trait_names <- paste0("trait_", seq_len(ntrait))
  
  ## site-level environmental covariate
  env_site <- rnorm(nsite, mean = 0, sd = 1)
  
  ## true fixed effects: intercept + env slope per trait
  B_true <- rbind(
    intercept = rnorm(ntrait, 0, 0.5),
    env1      = rnorm(ntrait, 0.8, 0.4)
  )
  colnames(B_true) <- trait_names
  
  ## true site latent structure
  Z_site_true <- matrix(rnorm(nsite * k_site), nsite, k_site)
  L_site_true <- matrix(rnorm(ntrait * k_site, sd = 0.7), ntrait, k_site)
  
  ## true species latent structure
  Z_spp_true <- matrix(rnorm(nspp * k_spp), nspp, k_spp)
  L_spp_true <- matrix(rnorm(ntrait * k_spp, sd = 0.7), ntrait, k_spp)
  
  sigma_e_true <- runif(ntrait, 0.3, 0.7)
  names(sigma_e_true) <- trait_names
  
  ## build observed site-species combinations
  dat_list <- vector("list", nsite * obs_per_site * ntrait)
  idx <- 1L
  
  for (s in seq_len(nsite)) {
    spp_here <- sample(seq_len(nspp), size = obs_per_site, replace = FALSE)
    
    for (i in spp_here) {
      for (t in seq_len(ntrait)) {
        mu_fixed <- B_true["intercept", t] + B_true["env1", t] * env_site[s]
        mu_site  <- sum(Z_site_true[s, ] * L_site_true[t, ])
        mu_spp   <- sum(Z_spp_true[i, ] * L_spp_true[t, ])
        
        y <- rnorm(1, mean = mu_fixed + mu_site + mu_spp, sd = sigma_e_true[t])
        
        dat_list[[idx]] <- data.frame(
          site = site_names[s],
          species = spp_names[i],
          trait = trait_names[t],
          env1 = env_site[s],
          y = y,
          stringsAsFactors = FALSE
        )
        idx <- idx + 1L
      }
    }
  }
  
  dat_long <- do.call(rbind, dat_list)
  
  truth <- list(
    B_true = B_true,
    Z_site_true = Z_site_true,
    L_site_true = L_site_true,
    Z_spp_true = Z_spp_true,
    L_spp_true = L_spp_true,
    sigma_e_true = sigma_e_true,
    site_names = site_names,
    spp_names = spp_names,
    trait_names = trait_names,
    env_site = env_site
  )
  
  list(data = dat_long, truth = truth)
}

## ============================================================
## 6. Plot helpers
## ============================================================

plot_loadings <- function(Lmat, title = "Loadings") {
  df <- as.data.frame(Lmat)
  df$trait <- rownames(Lmat)
  df_long <- reshape(
    df,
    direction = "long",
    varying = seq_len(ncol(Lmat)),
    v.names = "loading",
    timevar = "axis",
    times = colnames(Lmat)
  )
  
  ggplot(df_long, aes(x = axis, y = trait, fill = loading)) +
    geom_tile() +
    labs(title = title, x = NULL, y = NULL)
}

plot_scores <- function(Zmat, axis_x = 1, axis_y = 2, title = "Scores") {
  stopifnot(ncol(Zmat) >= max(axis_x, axis_y))
  
  df <- as.data.frame(Zmat)
  df$label <- rownames(Zmat)
  
  ggplot(df, aes_string(x = colnames(Zmat)[axis_x], y = colnames(Zmat)[axis_y])) +
    geom_point() +
    geom_text(aes(label = label), nudge_y = 0.05, size = 3) +
    labs(title = title)
}

## ============================================================
## 7. Run a test
## ============================================================

sim <- simulate_site_trait_data(
  nsite = 18,
  nspp = 25,
  ntrait = 4,
  k_site = 2,
  k_spp = 2,
  obs_per_site = 12,
  seed = 101
)

dat_long <- sim$data

fit <- fit_site_trait_lvm(
  dat = dat_long,
  fixed_formula = ~ 1 + env1,
  k_site = 2,
  k_spp = 2
)

inspect_site_trait_lvm(fit)

## standard errors etc.
summary(fit$rep)

## ============================================================
## 8. Compare estimated fixed effects with truth
## ============================================================

cat("\nTrue fixed effects:\n")
print(round(sim$truth$B_true, 3))

cat("\nEstimated fixed effects:\n")
print(round(fit$est$B, 3))

cat("\nTrue residual SD:\n")
print(round(sim$truth$sigma_e_true, 3))

cat("\nEstimated residual SD:\n")
print(round(exp(fit$est$log_sigma_e), 3))

## ============================================================
## 9. Basic plots
## ============================================================

p1 <- plot_loadings(fit$est$L_site, "Estimated site loadings")
p2 <- plot_loadings(fit$est$L_spp, "Estimated species loadings")

print(p1)
print(p2)

if (ncol(fit$est$Z_site) >= 2) {
  print(plot_scores(fit$est$Z_site, 1, 2, "Estimated site scores"))
}

if (ncol(fit$est$Z_spp) >= 2) {
  print(plot_scores(fit$est$Z_spp, 1, 2, "Estimated species scores"))
}