## ============================================================
## Two-level GLLVM simulation for behavioural syndromes /
## integrated plasticity
##
## Main goals:
##   1. Create a scenario grid over:
##        - number of traits (T)
##        - number of individuals (N)
##        - repeats per individual (J)
##        - true between-level rank d_B
##        - true within-level rank d_W
##        - eigenspectrum/axis-strength profile at each level
##   2. Define a master (up to 100-trait) truth structure
##   3. Simulate data from the correct hierarchy:
##        y_ijt = mu_t + u_it + e_ijt
##   4. Allow d_B = 0 and/or d_W = 0
##   5. Fit a candidate rank grid in glmmTMB
##
## Notes:
##   - This is Gaussian only for now
##   - This simulates from the same conceptual model as the MS
##   - If d_B = 0, between-individual covariance is diagonal only
##   - If d_W = 0, within-individual covariance is diagonal only
##
## Important terminology:
##   - the loading matrices (Lambda_B, Lambda_W) define the shared
##     covariance structure in the simulation
##   - the eigenspectrum of Sigma_B and Sigma_W is a useful summary
##     of how easy the true dimensions may be to detect
##
## In other words:
##   Sigma_B = Lambda_B Lambda_B' + S_B
##   Sigma_W = Lambda_W Lambda_W' + S_W
##
## Pairwise correlations are therefore induced by the whole covariance
## structure, not by eigenvalues alone.
## ============================================================

rm(list = ls())

## ============================================================
## 1) Packages
## ============================================================
library(MASS)       # mvrnorm
library(data.table)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(glmmTMB)

## ============================================================
## 2) Small helper functions
## ============================================================

## ------------------------------------------------------------
## Safer covariance -> correlation conversion
## ------------------------------------------------------------
cov2cor_safe <- function(Sigma) {
  sd_vec <- sqrt(diag(Sigma))
  Dinv <- diag(1 / sd_vec, nrow = length(sd_vec))
  R <- Dinv %*% Sigma %*% Dinv
  diag(R) <- 1
  R
}

## ------------------------------------------------------------
## Positive-definiteness check
## ------------------------------------------------------------
is_pos_def <- function(M) {
  out <- try(chol(M), silent = TRUE)
  !inherits(out, "try-error")
}

## ------------------------------------------------------------
## Axis-strength profiles
##
## These are not eigenvalues themselves.
## They are column multipliers applied to the loading matrix.
##
## Larger separation among these values tends to induce a steeper
## eigenspectrum in the implied covariance matrix.
## ------------------------------------------------------------
get_axis_strengths <- function(d, type = c("steep", "moderate", "flat")) {
  type <- match.arg(type)
  
  if (d == 0) return(numeric(0))
  
  if (type == "steep") {
    out <- c(1.5, 0.8, 0.4)[seq_len(d)]
  } else if (type == "moderate") {
    out <- c(1.2, 0.9, 0.6)[seq_len(d)]
  } else if (type == "flat") {
    out <- c(1.0, 0.9, 0.8)[seq_len(d)]
  }
  
  out
}

## ------------------------------------------------------------
## Summarise eigenvalues of a covariance matrix
##
## This is useful because detectability of d_B and d_W depends
## strongly on how variance is distributed across latent axes.
##
## Eigenvalues:
##   - summarize variance along orthogonal directions
##   - are not the same as loadings
##
## Eigenvectors:
##   - define orthogonal trait-space directions
##   - are not individual latent scores
## ------------------------------------------------------------
get_eigen_summary <- function(Sigma) {
  ee <- eigen(Sigma, symmetric = TRUE)
  
  tibble(
    axis = seq_along(ee$values),
    eigenvalue = ee$values,
    prop = ee$values / sum(ee$values),
    cumprop = cumsum(ee$values) / sum(ee$values)
  )
}

## ============================================================
## 3) Scenario grid
## ============================================================
## We vary:
##   - n_traits
##   - n_individuals
##   - n_repeats
##   - d_B_true
##   - d_W_true
##   - spectrum_B
##   - spectrum_W
##
## The spectrum labels alter the relative strengths of the latent
## axes and therefore the eigenspectrum of the true covariance
## matrices, which should influence how easily dimensions are found.

make_scenario_grid <- function(
    n_traits_vec      = c(5, 10, 30, 50, 100),
    n_individuals_vec = c(30, 50, 100, 200),
    n_repeats_vec     = c(2, 3, 5, 10),
    dB_true_vec       = c(0, 1, 2, 3),
    dW_true_vec       = c(0, 1, 2, 3),
    spectrum_B_vec    = c("steep", "moderate", "flat"),
    spectrum_W_vec    = c("steep", "moderate", "flat"),
    n_reps            = 100
) {
  
  grid <- expand.grid(
    n_traits      = n_traits_vec,
    n_individuals = n_individuals_vec,
    n_repeats     = n_repeats_vec,
    d_B_true      = dB_true_vec,
    d_W_true      = dW_true_vec,
    spectrum_B    = spectrum_B_vec,
    spectrum_W    = spectrum_W_vec,
    sim_rep       = seq_len(n_reps),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  
  ## Ranks cannot exceed number of traits
  grid <- grid %>%
    filter(d_B_true <= n_traits,
           d_W_true <= n_traits) %>%
    mutate(
      ## If d = 0, spectrum choice is irrelevant; keep a single label
      spectrum_B = ifelse(d_B_true == 0, "none", spectrum_B),
      spectrum_W = ifelse(d_W_true == 0, "none", spectrum_W)
    ) %>%
    distinct() %>%
    mutate(
      scenario_id = row_number()
    )
  
  as.data.table(grid)
}

## Example:
# scenarios <- make_scenario_grid(
#   n_traits_vec      = c(5, 10, 30),
#   n_individuals_vec = c(50, 100),
#   n_repeats_vec     = c(3, 5),
#   dB_true_vec       = c(0, 1, 2),
#   dW_true_vec       = c(0, 1, 2),
#   spectrum_B_vec    = c("steep", "moderate"),
#   spectrum_W_vec    = c("steep", "moderate"),
#   n_reps            = 10
# )
# head(scenarios)

## ============================================================
## 4) Master truth objects for up to 100 traits
## ============================================================
## Strategy:
##   - create master trait means: mu_master
##   - create target total variances per trait
##   - allocate those total variances between levels using a
##     repeatability-like proportion
##   - create master loading matrices Lambda_B_master, Lambda_W_master
##   - create diagonal unique variances
##   - combine to obtain:
##       Sigma_B_master = Lambda_B_master Lambda_B_master' + S_B_master
##       Sigma_W_master = Lambda_W_master Lambda_W_master' + S_W_master
##
## Important:
##   - the loading matrices define the true shared covariance
##   - the induced eigenspectrum of Sigma_B / Sigma_W then summarizes
##     how concentrated that shared covariance is
##   - smaller trait sets are created as submatrices of the master
##     structure
##
## This means:
##   - all scenarios share a coherent 100-trait "world"
##   - smaller T scenarios use the first T rows/columns
##   - true d_B and d_W are known by construction
##
## The master loadings themselves are generic; spectrum-specific
## scaling is applied later in get_scenario_truth().

make_master_truth <- function(
    T_max = 100,
    dB_max = 3,
    dW_max = 3,
    seed = 123
) {
  set.seed(seed)
  
  ## ----------------------------------------------------------
  ## 4A) Trait-specific means
  ##
  ## These can be set to 0 if you want a pure covariance study.
  ## ----------------------------------------------------------
  mu_master <- rnorm(T_max, mean = 0, sd = 0.5)
  
  ## ----------------------------------------------------------
  ## 4B) Trait-specific total SD tendencies
  ## ----------------------------------------------------------
  total_sd_master <- runif(T_max, min = 0.8, max = 1.5)
  
  ## ----------------------------------------------------------
  ## 4C) Trait-specific repeatability tendency
  ##
  ## This controls how total variance is split between the
  ## between-individual and within-individual levels.
  ## ----------------------------------------------------------
  repeatability_master <- runif(T_max, min = 0.1, max = 0.8)
  
  var_total_master <- total_sd_master^2
  varB_target <- repeatability_master * var_total_master
  varW_target <- (1 - repeatability_master) * var_total_master
  
  ## ----------------------------------------------------------
  ## 4D) Master loading matrices
  ##
  ## These are the "base" loading patterns before spectrum-specific
  ## scaling is imposed at the scenario level.
  ## ----------------------------------------------------------
  Lambda_B_master <- matrix(
    rnorm(T_max * dB_max, mean = 0, sd = 0.35),
    nrow = T_max, ncol = dB_max
  )
  
  Lambda_W_master <- matrix(
    rnorm(T_max * dW_max, mean = 0, sd = 0.35),
    nrow = T_max, ncol = dW_max
  )
  
  ## Mild baseline taper so later columns tend to be somewhat smaller.
  if (dB_max > 0) {
    col_scale_B <- seq(from = 1.0, to = 0.7, length.out = dB_max)
    Lambda_B_master <- sweep(Lambda_B_master, 2, col_scale_B, `*`)
  }
  if (dW_max > 0) {
    col_scale_W <- seq(from = 1.0, to = 0.7, length.out = dW_max)
    Lambda_W_master <- sweep(Lambda_W_master, 2, col_scale_W, `*`)
  }
  
  ## ----------------------------------------------------------
  ## 4E) Diagonal unique variances for the full master matrices
  ##
  ## ----------------------------------------------------------
  shared_var_B_full <- rowSums(Lambda_B_master^2)
  shared_var_W_full <- rowSums(Lambda_W_master^2)
  
  uniq_var_B_master <- pmax(varB_target - shared_var_B_full, 0.01)
  uniq_var_W_master <- pmax(varW_target - shared_var_W_full, 0.01)
  
  S_B_master <- diag(uniq_var_B_master, nrow = T_max)
  S_W_master <- diag(uniq_var_W_master, nrow = T_max)
  
  Sigma_B_master <- Lambda_B_master %*% t(Lambda_B_master) + S_B_master
  Sigma_W_master <- Lambda_W_master %*% t(Lambda_W_master) + S_W_master
  
  R_B_master <- cov2cor_safe(Sigma_B_master)
  R_W_master <- cov2cor_safe(Sigma_W_master)
  
  list(
    T_max = T_max,
    dB_max = dB_max,
    dW_max = dW_max,
    mu_master = mu_master,
    total_sd_master = total_sd_master,
    repeatability_master = repeatability_master,
    varB_target = varB_target,
    varW_target = varW_target,
    Lambda_B_master = Lambda_B_master,
    Lambda_W_master = Lambda_W_master,
    uniq_var_B_master = uniq_var_B_master,
    uniq_var_W_master = uniq_var_W_master,
    Sigma_B_master = Sigma_B_master,
    Sigma_W_master = Sigma_W_master,
    R_B_master = R_B_master,
    R_W_master = R_W_master
  )
}

truth_master <- make_master_truth(
  T_max = 100,
  dB_max = 3,
  dW_max = 3,
  seed = 123
)

## Inspect the master 100 x 100 correlation matrices:
dim(truth_master$R_B_master)
dim(truth_master$R_W_master)

## ============================================================
## 5) Build scenario-specific truth from master truth
## ============================================================
## For a given scenario with:
##   - T traits
##   - true d_B
##   - true d_W
##   - spectrum_B
##   - spectrum_W
##
## this function:
##   - takes the first T traits
##   - takes the first d_B / d_W columns of the master loadings
##   - rescales those columns according to the requested spectrum
##   - rebuilds Sigma_B and Sigma_W
##   - recalculates diagonal unique variances so trait-level
##     variances remain anchored to the target variances
##
## This is important:
##   if d_B = 0, then Lambda_B is T x 0 and Sigma_B = S_B
##   if d_W = 0, then Lambda_W is T x 0 and Sigma_W = S_W
##
## The spectrum labels ("steep", "moderate", "flat") influence
## the implied eigenspectrum of Sigma_B / Sigma_W, which should
## affect how easily the true dimensions are recovered.

get_scenario_truth <- function(
    master_truth,
    n_traits,
    d_B_true,
    d_W_true,
    spectrum_B = "moderate",
    spectrum_W = "moderate"
) {
  stopifnot(n_traits <= master_truth$T_max)
  stopifnot(d_B_true <= master_truth$dB_max)
  stopifnot(d_W_true <= master_truth$dW_max)
  
  if (d_B_true == 0) spectrum_B <- "none"
  if (d_W_true == 0) spectrum_W <- "none"
  
  mu <- master_truth$mu_master[1:n_traits]
  
  varB_target <- master_truth$varB_target[1:n_traits]
  varW_target <- master_truth$varW_target[1:n_traits]
  
  ## ----------------------------------------------------------
  ## Between-individual level
  ## ----------------------------------------------------------
  if (d_B_true == 0) {
    Lambda_B <- matrix(0, nrow = n_traits, ncol = 0)
    shared_var_B <- rep(0, n_traits)
  } else {
    Lambda_B <- master_truth$Lambda_B_master[1:n_traits, 1:d_B_true, drop = FALSE]
    strength_B <- get_axis_strengths(d_B_true, spectrum_B)
    Lambda_B <- sweep(Lambda_B, 2, strength_B, `*`)
    shared_var_B <- rowSums(Lambda_B^2)
  }
  
  uniq_var_B <- pmax(varB_target - shared_var_B, 0.05)
  S_B <- diag(uniq_var_B, nrow = n_traits)
  Sigma_B <- Lambda_B %*% t(Lambda_B) + S_B
  R_B <- cov2cor_safe(Sigma_B)
  
  ## ----------------------------------------------------------
  ## Within-individual level
  ## ----------------------------------------------------------
  if (d_W_true == 0) {
    Lambda_W <- matrix(0, nrow = n_traits, ncol = 0)
    shared_var_W <- rep(0, n_traits)
  } else {
    Lambda_W <- master_truth$Lambda_W_master[1:n_traits, 1:d_W_true, drop = FALSE]
    strength_W <- get_axis_strengths(d_W_true, spectrum_W)
    Lambda_W <- sweep(Lambda_W, 2, strength_W, `*`)
    shared_var_W <- rowSums(Lambda_W^2)
  }
  
  uniq_var_W <- pmax(varW_target - shared_var_W, 0.05)
  S_W <- diag(uniq_var_W, nrow = n_traits)
  Sigma_W <- Lambda_W %*% t(Lambda_W) + S_W
  R_W <- cov2cor_safe(Sigma_W)
  
  ## Basic safety checks
  if (!is_pos_def(Sigma_B)) stop("Sigma_B is not positive definite.")
  if (!is_pos_def(Sigma_W)) stop("Sigma_W is not positive definite.")
  
  list(
    n_traits   = n_traits,
    d_B_true   = d_B_true,
    d_W_true   = d_W_true,
    spectrum_B = spectrum_B,
    spectrum_W = spectrum_W,
    mu         = mu,
    Lambda_B   = Lambda_B,
    Lambda_W   = Lambda_W,
    S_B        = S_B,
    S_W        = S_W,
    Sigma_B    = Sigma_B,
    Sigma_W    = Sigma_W,
    R_B        = R_B,
    R_W        = R_W,
    repeatability = diag(Sigma_B) / (diag(Sigma_B) + diag(Sigma_W)),
    eig_B = get_eigen_summary(Sigma_B),
    eig_W = get_eigen_summary(Sigma_W)
  )
}

## Example scenario truth
truth_10 <- get_scenario_truth(
  master_truth = truth_master,
  n_traits = 10,
  d_B_true = 0,
  d_W_true = 2,
  spectrum_B = "moderate",
  spectrum_W = "steep"
)

truth_10$R_B[1:5, 1:5]
truth_10$R_W[1:5, 1:5]
truth_10$eig_B
truth_10$eig_W

## ============================================================
## 6) Simulate one dataset from the correct hierarchy
## ============================================================
## Correct hierarchy:
##
##   For each individual i:
##     draw u_i ~ MVN(0, Sigma_B)
##
##   For each repeat j within individual i:
##     draw e_ij ~ MVN(0, Sigma_W)
##     set y_ij = mu + u_i + e_ij
##
## This fixes the problem in the earlier halfway code, where the
## between-individual component was being drawn at the observation
## level rather than once per individual.

simulate_twolevel_gllvm_data <- function(
    scenario_truth,
    n_individuals,
    n_repeats,
    seed = NULL
) {
  if (!is.null(seed)) set.seed(seed)
  
  Tt <- scenario_truth$n_traits
  N  <- n_individuals
  J  <- n_repeats
  
  ## ----------------------------------------------------------
  ## 6A) Draw one between-individual vector per individual
  ## ----------------------------------------------------------
  U <- MASS::mvrnorm(
    n = N,
    mu = rep(0, Tt),
    Sigma = scenario_truth$Sigma_B
  )
  colnames(U) <- paste0("trait", seq_len(Tt))
  
  ## ----------------------------------------------------------
  ## 6B) Draw one within-individual vector per observation
  ## ----------------------------------------------------------
  n_obs <- N * J
  E <- MASS::mvrnorm(
    n = n_obs,
    mu = rep(0, Tt),
    Sigma = scenario_truth$Sigma_W
  )
  colnames(E) <- paste0("trait", seq_len(Tt))
  
  ## ----------------------------------------------------------
  ## 6C) Build indexing
  ## ----------------------------------------------------------
  id_vec     <- rep(seq_len(N), each = J)
  repeat_vec <- rep(seq_len(J), times = N)
  obs_id_vec <- seq_len(n_obs)
  
  ## ----------------------------------------------------------
  ## 6D) Replicate the individual-level effect across repeats
  ## ----------------------------------------------------------
  U_expanded <- U[id_vec, , drop = FALSE]
  
  ## ----------------------------------------------------------
  ## 6E) Add means once only
  ## ----------------------------------------------------------
  Y <- sweep(U_expanded + E, 2, scenario_truth$mu, `+`)
  colnames(Y) <- paste0("trait", seq_len(Tt))
  
  ## ----------------------------------------------------------
  ## 6F) Wide format
  ## ----------------------------------------------------------
  dat_wide <- data.frame(
    ID      = factor(id_vec),
    repeats  = repeat_vec,
    obs_ID  = factor(obs_id_vec),
    Y,
    check.names = FALSE
  )
  
  ## ----------------------------------------------------------
  ## 6G) Long format for glmmTMB
  ## ----------------------------------------------------------
  dat_long <- dat_wide %>%
    pivot_longer(
      cols = starts_with("trait"),
      names_to = "trait",
      values_to = "value"
    ) %>%
    mutate(
      trait = factor(trait, levels = paste0("trait", seq_len(Tt))),
      ID = factor(ID),
      obs_ID = factor(obs_ID)
    )
  
  list(
    dat_wide = dat_wide,
    dat_long = dat_long,
    U = U,
    E = E,
    Y = Y
  )
}

## Example simulated dataset
sim_ex <- simulate_twolevel_gllvm_data(
  scenario_truth = truth_10,
  n_individuals = 50,
  n_repeats = 5,
  seed = 99
)

head(sim_ex$dat_long)

## ============================================================
## 7) Candidate fitting grid
## ============================================================
## IMPORTANT:
##   glmmTMB does not use rr(..., d = 0).
##   If d = 0, omit the rr() term and keep only diag() at that level.
##
## We therefore build formulas conditionally.

make_glmmTMB_formula <- function(d_B, d_W) {
  
  fixed_part <- "value ~ 0 + trait"
  
  ## Between-individual part
  re_B <- if (d_B == 0) {
    "diag(0 + trait | ID)"
  } else {
    paste0(
      "rr(0 + trait | ID, d = ", d_B, ") + ",
      "diag(0 + trait | ID)"
    )
  }
  
  ## Within-individual part
  re_W <- if (d_W == 0) {
    "diag(0 + trait | obs_ID)"
  } else {
    paste0(
      "rr(0 + trait | obs_ID, d = ", d_W, ") + ",
      "diag(0 + trait | obs_ID)"
    )
  }
  
  as.formula(
    paste(fixed_part, "+", re_B, "+", re_W)
  )
}

## Example formulas:
make_glmmTMB_formula(d_B = 0, d_W = 2)
make_glmmTMB_formula(d_B = 2, d_W = 0)
make_glmmTMB_formula(d_B = 1, d_W = 1)

## ------------------------------------------------------------
## Safe extraction of pdHess
##
## In glmmTMB, pdHess is a useful diagnostic:
##   TRUE  = Hessian appears positive definite
##   FALSE = possible convergence / identifiability problems
##
## It is not a perfect diagnostic, but it is useful.
## ------------------------------------------------------------
extract_pdHess <- function(fit) {
  out <- tryCatch(
    {
      if (!is.null(fit$sdr) && !is.null(fit$sdr$pdHess)) {
        as.logical(fit$sdr$pdHess)
      } else {
        NA
      }
    },
    error = function(e) NA
  )
  out
}

fit_one_glmmTMB <- function(dat_long, d_B, d_W) {
  
  fml <- make_glmmTMB_formula(d_B = d_B, d_W = d_W)
  
  fit <- try(
    glmmTMB(
      formula = fml,
      data = dat_long,
      REML = TRUE,
      dispformula = ~ 0,
      control = glmmTMBControl(
        optCtrl = list(iter.max = 1e4, eval.max = 1e4)
      )
    ),
    silent = TRUE
  )
  
  if (inherits(fit, "try-error")) {
    return(list(
      ok = FALSE,
      fit = NULL,
      d_B = d_B,
      d_W = d_W,
      AIC = NA_real_,
      BIC = NA_real_,
      logLik = NA_real_,
      pdHess = NA,
      message = as.character(fit)
    ))
  }
  
  pdHess_val <- extract_pdHess(fit)
  
  list(
    ok = TRUE,
    fit = fit,
    d_B = d_B,
    d_W = d_W,
    AIC = AIC(fit),
    BIC = BIC(fit),
    logLik = as.numeric(logLik(fit)),
    pdHess = pdHess_val,
    message = NA_character_
  )
}

fit_rank_grid <- function(
    dat_long,
    d_B_candidates = c(0, 1, 2, 3),
    d_W_candidates = c(0, 1, 2, 3)
) {
  
  rank_grid <- expand.grid(
    d_B = d_B_candidates,
    d_W = d_W_candidates,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  
  out <- vector("list", nrow(rank_grid))
  
  for (k in seq_len(nrow(rank_grid))) {
    out[[k]] <- fit_one_glmmTMB(
      dat_long = dat_long,
      d_B = rank_grid$d_B[k],
      d_W = rank_grid$d_W[k]
    )
  }
  
  fits_tbl <- tibble(
    d_B    = map_int(out, "d_B"),
    d_W    = map_int(out, "d_W"),
    ok     = map_lgl(out, "ok"),
    AIC    = map_dbl(out, ~ .x$AIC),
    BIC    = map_dbl(out, ~ .x$BIC),
    logLik = map_dbl(out, ~ .x$logLik),
    pdHess = map_lgl(out, ~ if (is.na(.x$pdHess)) FALSE else .x$pdHess),
    message = map_chr(out, ~ ifelse(is.na(.x$message), "", .x$message))
  ) %>%
    arrange(AIC)
  
  list(
    fits = out,
    summary = fits_tbl
  )
}

## Example fit grid
## (For large T this can be slow; use small examples first.)
# res_fit <- fit_rank_grid(
#   dat_long = sim_ex$dat_long,
#   d_B_candidates = c(0, 1, 2),
#   d_W_candidates = c(0, 1, 2)
# )
# res_fit$summary

## ============================================================
## 8) One wrapper: run one scenario
## ============================================================
run_one_scenario <- function(
    scenario_row,
    master_truth,
    fit_candidates_B = c(0, 1, 2, 3),
    fit_candidates_W = c(0, 1, 2, 3),
    seed_offset = 1000
) {
  
  scenario_row <- as.list(scenario_row)
  
  scen_truth <- get_scenario_truth(
    master_truth = master_truth,
    n_traits = scenario_row$n_traits,
    d_B_true = scenario_row$d_B_true,
    d_W_true = scenario_row$d_W_true,
    spectrum_B = scenario_row$spectrum_B,
    spectrum_W = scenario_row$spectrum_W
  )
  
  sim_dat <- simulate_twolevel_gllvm_data(
    scenario_truth = scen_truth,
    n_individuals = scenario_row$n_individuals,
    n_repeats = scenario_row$n_repeats,
    seed = seed_offset + scenario_row$scenario_id
  )
  
  fit_res <- fit_rank_grid(
    dat_long = sim_dat$dat_long,
    d_B_candidates = fit_candidates_B[fit_candidates_B <= scenario_row$n_traits],
    d_W_candidates = fit_candidates_W[fit_candidates_W <= scenario_row$n_traits]
  )
  
  list(
    scenario = scenario_row,
    truth = scen_truth,
    data = sim_dat,
    fits = fit_res
  )
}

## Example:
# one_res <- run_one_scenario(
#   scenario_row = scenarios[1],
#   master_truth = truth_master,
#   fit_candidates_B = c(0, 1, 2),
#   fit_candidates_W = c(0, 1, 2)
# )
# one_res$fits$summary

## ============================================================
## 9) True summaries from the covariance matrices
## ============================================================
## Even before extracting estimates from glmmTMB, it is useful to
## compute true summaries for each scenario:
##
##   - true between-individual correlation matrix
##   - true within-individual correlation matrix
##   - true repeatability per trait
##   - true communality per trait
##   - true eigenspectrum at each level
##
## Communality:
##   c^2 = diag(Lambda Lambda') / diag(Sigma)
##
## If d = 0, communality is zero.

compute_true_indices <- function(scenario_truth) {
  
  shared_B <- if (ncol(scenario_truth$Lambda_B) == 0) {
    rep(0, scenario_truth$n_traits)
  } else {
    rowSums(scenario_truth$Lambda_B^2)
  }
  
  shared_W <- if (ncol(scenario_truth$Lambda_W) == 0) {
    rep(0, scenario_truth$n_traits)
  } else {
    rowSums(scenario_truth$Lambda_W^2)
  }
  
  comm_B <- shared_B / diag(scenario_truth$Sigma_B)
  comm_W <- shared_W / diag(scenario_truth$Sigma_W)
  
  list(
    repeatability = diag(scenario_truth$Sigma_B) /
      (diag(scenario_truth$Sigma_B) + diag(scenario_truth$Sigma_W)),
    communality_B = comm_B,
    communality_W = comm_W,
    R_B = scenario_truth$R_B,
    R_W = scenario_truth$R_W,
    eig_B = scenario_truth$eig_B,
    eig_W = scenario_truth$eig_W
  )
}

true_idx_ex <- compute_true_indices(truth_10)
str(true_idx_ex)


## ============================================================
## 10) Suggested way to save truth objects
## ============================================================
## This is often useful because Erick may implement this too.
##
## Save:
##   - master truth
##   - scenario grid
##   - scenario-specific truth or summaries
##
## so everyone is using the same data-generating process.

## saveRDS(truth_master, "truth_master_100traits.rds")
## saveRDS(scenarios, "scenario_grid.rds")

## ============================================================
## 12) Minimal worked example
## ============================================================
## A scenario with no between-individual shared covariance but
## within-individual rank = 1:
##
##   d_B_true = 0
##   d_W_true = 1
##
## This is exactly the kind of case you mentioned can occur.

example_scenario <- data.table(
  scenario_id = 999,
  n_traits = 10,
  n_individuals = 40,
  n_repeats = 8,
  d_B_true = 0,
  d_W_true = 1,
  spectrum_B = "none",
  spectrum_W = "steep",
  sim_rep = 1
)

example_res <- run_one_scenario(
  scenario_row = example_scenario,
  master_truth = truth_master,
  fit_candidates_B = c(0, 1, 2),
  fit_candidates_W = c(0, 1, 2)
)

example_res$fits$summary
compute_true_indices(example_res$truth)