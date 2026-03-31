## ============================================================
## Feasibility-first simulation for two-level GLLVM
## ------------------------------------------------------------
## Aim:
##   Determine for which combinations of:
##     - number of traits (T)
##     - number of individuals (N)
##     - repeats per individual (J)
##     - true between-individual rank (d_B)
##     - true within-individual rank (d_W)
##     - signal strength at each level
##   the model can be fitted successfully.
##
## This version is intentionally simpler than the full recovery
## simulation. It is designed to answer:
##
##   "What sample size is required for the model to run?"
##
## Main simplifications:
##   - no master 100-trait world
##   - no spectrum / eigenspectrum scenarios
##   - no rank-selection grid
##   - fit only the true generating model
##   - focus on feasibility metrics:
##       * ok / failed
##       * pdHess
##       * elapsed time
##       * AIC/BIC/logLik
##
## Model structure:
##   y_ijt = mu_t + u_it + e_ijt
##
##   u_i  ~ MVN(0, Sigma_B)   [between-individual level]
##   e_ij ~ MVN(0, Sigma_W)   [within-individual level]
##
## with:
##   Sigma_B = Lambda_B Lambda_B' + S_B
##   Sigma_W = Lambda_W Lambda_W' + S_W
##
## If d_B = 0, Sigma_B is diagonal only.
## If d_W = 0, Sigma_W is diagonal only.
##
## Signal-strength interpretation:
##   - weak     = small shared covariance
##   - moderate = medium shared covariance
##   - strong   = large shared covariance
##
## These signal labels are translated into loading SDs. Because
## shared variance accumulates across dimensions, the loading SD
## is scaled by 1/sqrt(d) so that d = 2 or 3 does not automatically
## imply much stronger total shared variance than d = 1.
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
library(parallel)
library(pbapply)

## ============================================================
## 2) Helper functions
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
## Safe extraction of pdHess
## whether or not the model fitted successfully (via Hessian matrix)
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

## ------------------------------------------------------------
## Map signal labels to loading SDs
##
## Interpretation:
##   - weak     = low shared covariance
##   - moderate = medium shared covariance
##   - strong   = high shared covariance
##
## Because total shared variance accumulates across dimensions,
## we scale by 1/sqrt(d) to keep d = 2 or 3 from becoming too
## extreme relative to d = 1.
## ------------------------------------------------------------
get_loading_sd <- function(
    d,
    signal = c("weak", "moderate", "strong"),
    level_variance = 0.5
) {
  signal <- match.arg(signal)
  
  if (d == 0) return(0)
  
  target_comm <- switch(
    signal,
    weak = 0.10, # 0.05
    moderate = 0.25, # 0.15
    strong = 0.45 # 0.30
  )
  
  sqrt((level_variance * target_comm) / d)
}
  
## ============================================================
## 3) Scenario grid
## ============================================================
## Here we vary only the quantities relevant to feasibility.
##
## Suggested truth cases:
##   - (d_B, d_W) = (0, 0)
##   - (d_B, d_W) = (0, 1)
##   - (d_B, d_W) = (1, 1)
##
## For the first pass, keeping signal_B and signal_W fixed at
## "moderate" is sensible.
##
## If d = 0, signal is irrelevant; we store "none".

make_scenario_grid_feasibility <- function(
    n_traits_vec      = c(5, 10, 20, 30, 50),
    n_individuals_vec = c(20, 30, 50, 100, 200),
    n_repeats_vec     = c(2, 3, 5, 10),
    dB_true_vec       = c(0, 1),
    dW_true_vec       = c(0, 1),
    signal_B_vec      = c("moderate"),
    signal_W_vec      = c("moderate"),
    n_reps            = 100
) {
  
  grid <- expand.grid(
    n_traits      = n_traits_vec,
    n_individuals = n_individuals_vec,
    n_repeats     = n_repeats_vec,
    d_B_true      = dB_true_vec,
    d_W_true      = dW_true_vec,
    signal_B      = signal_B_vec,
    signal_W      = signal_W_vec,
    sim_rep       = seq_len(n_reps),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  ) %>%
    filter(d_B_true <= n_traits,
           d_W_true <= n_traits) %>%
    mutate(
      signal_B = ifelse(d_B_true == 0, "none", signal_B),
      signal_W = ifelse(d_W_true == 0, "none", signal_W)
    ) %>%
    distinct() %>%
    mutate(
      scenario_id = row_number()
    )
  
  as.data.table(grid)
}

## ============================================================
## 4) Create simple scenario-specific truth
## ============================================================
## For each scenario:
##   - trait means are set to 0
##   - total variances are set to 1
##   - repeatability is fixed across traits
##   - if d > 0, a loading matrix is generated directly
##   - diagonal uniqueness is set so total variance remains 1
##
## This is enough for this simulation, which is focused on feasibility.
##
## Key tuning parameters:
##   repeatability : fraction of total variance at between level
##   signal_B      : weak / moderate / strong at between level
##   signal_W      : weak / moderate / strong at within level

make_scenario_truth_feasibility <- function(
    n_traits,
    d_B_true,
    d_W_true,
    repeatability = 0.5,
    signal_B = c("moderate", "weak", "strong"),
    signal_W = c("moderate", "weak", "strong"),
    seed = NULL
) {
  if (!is.null(seed)) set.seed(seed)
  
  signal_B <- match.arg(signal_B)
  signal_W <- match.arg(signal_W)
  
  stopifnot(repeatability > 0, repeatability < 1)
  
  ## ----------------------------------------------------------
  ## Means and total variances
  ## ----------------------------------------------------------
  mu <- rep(0, n_traits)
  
  ## Keep all total variances equal to 1 for simplicity
  var_total <- rep(1, n_traits)
  
  ## Split total variance into between and within
  varB_target <- repeatability * var_total
  varW_target <- (1 - repeatability) * var_total
  
  ## Translate signal labels into loading SDs
  loading_sd_B <- get_loading_sd(d_B_true, signal_B)
  loading_sd_W <- get_loading_sd(d_W_true, signal_W)
  
  ## ----------------------------------------------------------
  ## Between-individual loading matrix
  ## ----------------------------------------------------------
  if (d_B_true == 0) {
    Lambda_B <- matrix(0, nrow = n_traits, ncol = 0)
    shared_var_B <- rep(0, n_traits)
  } else {
    Lambda_B <- matrix(
      rnorm(n_traits * d_B_true, mean = 0, sd = loading_sd_B),
      nrow = n_traits, ncol = d_B_true
    )
    shared_var_B <- rowSums(Lambda_B^2)
  }
  
  ## ----------------------------------------------------------
  ## Within-individual loading matrix
  ## ----------------------------------------------------------
  if (d_W_true == 0) {
    Lambda_W <- matrix(0, nrow = n_traits, ncol = 0)
    shared_var_W <- rep(0, n_traits)
  } else {
    Lambda_W <- matrix(
      rnorm(n_traits * d_W_true, mean = 0, sd = loading_sd_W),
      nrow = n_traits, ncol = d_W_true
    )
    shared_var_W <- rowSums(Lambda_W^2)
  }
  
  ## ----------------------------------------------------------
  ## Diagonal uniquenesses
  ##
  ## Use pmax(...) so the diagonal stays positive.
  ## If signal is too strong relative to repeatability, the
  ## diagonal part will shrink toward the minimum value.
  ## ----------------------------------------------------------
  # 0.05 to stop creating near-singular matrices that cause numerical issues
  uniq_var_B <- pmax(varB_target - shared_var_B, 0.05)
  uniq_var_W <- pmax(varW_target - shared_var_W, 0.05)
  
  S_B <- diag(uniq_var_B, nrow = n_traits)
  S_W <- diag(uniq_var_W, nrow = n_traits)
  
  Sigma_B <- Lambda_B %*% t(Lambda_B) + S_B
  Sigma_W <- Lambda_W %*% t(Lambda_W) + S_W
  
  if (!is_pos_def(Sigma_B)) stop("Sigma_B is not positive definite.")
  if (!is_pos_def(Sigma_W)) stop("Sigma_W is not positive definite.")
  
  list(
    n_traits = n_traits,
    d_B_true = d_B_true,
    d_W_true = d_W_true,
    signal_B = if (d_B_true == 0) "none" else signal_B,
    signal_W = if (d_W_true == 0) "none" else signal_W,
    loading_sd_B = loading_sd_B,
    loading_sd_W = loading_sd_W,
    mu = mu,
    Lambda_B = Lambda_B,
    Lambda_W = Lambda_W,
    S_B = S_B,
    S_W = S_W,
    Sigma_B = Sigma_B,
    Sigma_W = Sigma_W,
    R_B = cov2cor_safe(Sigma_B),
    R_W = cov2cor_safe(Sigma_W),
    repeatability = diag(Sigma_B) / (diag(Sigma_B) + diag(Sigma_W))
  )
}

## ============================================================
## 5) Simulate one dataset from the correct hierarchy
## ============================================================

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
  ## Draw one between-individual vector per individual
  ## ----------------------------------------------------------
  U <- MASS::mvrnorm(
    n = N,
    mu = rep(0, Tt),
    Sigma = scenario_truth$Sigma_B
  )
  colnames(U) <- paste0("trait", seq_len(Tt))
  
  ## ----------------------------------------------------------
  ## Draw one within-individual vector per observation
  ## ----------------------------------------------------------
  n_obs <- N * J
  E <- MASS::mvrnorm(
    n = n_obs,
    mu = rep(0, Tt),
    Sigma = scenario_truth$Sigma_W
  )
  colnames(E) <- paste0("trait", seq_len(Tt))
  
  ## ----------------------------------------------------------
  ## Build indexing
  ## ----------------------------------------------------------
  id_vec     <- rep(seq_len(N), each = J)
  repeat_vec <- rep(seq_len(J), times = N)
  obs_id_vec <- seq_len(n_obs)
  
  ## ----------------------------------------------------------
  ## Replicate ID effect across repeats
  ## ----------------------------------------------------------
  U_expanded <- U[id_vec, , drop = FALSE]
  
  ## ----------------------------------------------------------
  ## Construct responses
  ## ----------------------------------------------------------
  Y <- sweep(U_expanded + E, 2, scenario_truth$mu, `+`)
  colnames(Y) <- paste0("trait", seq_len(Tt))
  
  ## ----------------------------------------------------------
  ## Wide and long formats
  ## ----------------------------------------------------------
  dat_wide <- data.frame(
    ID      = factor(id_vec),
    repeats  = repeat_vec,
    obs_ID  = factor(obs_id_vec),
    Y,
    check.names = FALSE
  )
  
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

## ============================================================
## 6) Build the TRUE model formula only
## ============================================================
## This is the key simplification:
##   fit only the generating model
##
## That answers the feasibility question directly.

make_glmmTMB_formula <- function(d_B, d_W) {
  fixed_part <- "value ~ 0 + trait"
  
  re_B <- if (d_B == 0) {
    "diag(0 + trait | ID)"
  } else {
    paste0(
      "rr(0 + trait | ID, d = ", d_B, ") + ",
      "diag(0 + trait | ID)"
    )
  }
  
  re_W <- if (d_W == 0) {
    "diag(0 + trait | obs_ID)"
  } else {
    paste0(
      "rr(0 + trait | obs_ID, d = ", d_W, ") + ",
      "diag(0 + trait | obs_ID)"
    )
  }
  
  as.formula(paste(fixed_part, "+", re_B, "+", re_W))
}

## ============================================================
## 7) Fit the TRUE generating model only
## ============================================================

fit_true_model <- function(
    dat_long,
    d_B_true,
    d_W_true
) {
  fml <- make_glmmTMB_formula(d_B_true, d_W_true)
  
  t0 <- proc.time()[["elapsed"]]
  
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
  
  elapsed_sec <- proc.time()[["elapsed"]] - t0
  
  if (inherits(fit, "try-error")) {
    return(list(
      ok = FALSE,
      fit = NULL,
      elapsed_sec = elapsed_sec,
      pdHess = NA,
      AIC = NA_real_,
      BIC = NA_real_,
      logLik = NA_real_,
      message = as.character(fit)
    ))
  }
  
  list(
    ok = TRUE,
    fit = fit,
    elapsed_sec = elapsed_sec,
    pdHess = extract_pdHess(fit),
    AIC = AIC(fit),
    BIC = BIC(fit),
    logLik = as.numeric(logLik(fit)),
    message = NA_character_
  )
}

## ============================================================
## 8) Run one feasibility scenario
## ============================================================

run_one_feasibility_scenario <- function(
    scenario_row,
    repeatability = 0.4,
    seed_offset = 1000
) {
  scenario_row <- as.list(scenario_row)
  
  truth <- make_scenario_truth_feasibility(
    n_traits = scenario_row$n_traits,
    d_B_true = scenario_row$d_B_true,
    d_W_true = scenario_row$d_W_true,
    repeatability = repeatability,
    signal_B = if (scenario_row$d_B_true == 0) "moderate" else scenario_row$signal_B,
    signal_W = if (scenario_row$d_W_true == 0) "moderate" else scenario_row$signal_W,
    seed = seed_offset + scenario_row$scenario_id
  )
  
  sim_dat <- simulate_twolevel_gllvm_data(
    scenario_truth = truth,
    n_individuals = scenario_row$n_individuals,
    n_repeats = scenario_row$n_repeats,
    seed = seed_offset + scenario_row$scenario_id + 1e6
  )
  
  fit_res <- fit_true_model(
    dat_long = sim_dat$dat_long,
    d_B_true = scenario_row$d_B_true,
    d_W_true = scenario_row$d_W_true
  )
  
  list(
    scenario = scenario_row,
    truth = truth,
    data = sim_dat,
    fit = fit_res
  )
}

## ============================================================
## 9) Summarise one feasibility result
## ============================================================
## This is the output you care about first.

summarise_one_feasibility_result <- function(one_result) {
  sc <- one_result$scenario
  ft <- one_result$fit
  tr <- one_result$truth
  
  tibble(
    scenario_id = sc$scenario_id,
    sim_rep = sc$sim_rep,
    n_traits = sc$n_traits,
    n_individuals = sc$n_individuals,
    n_repeats = sc$n_repeats,
    d_B_true = sc$d_B_true,
    d_W_true = sc$d_W_true,
    signal_B = tr$signal_B,
    signal_W = tr$signal_W,
    loading_sd_B = tr$loading_sd_B,
    loading_sd_W = tr$loading_sd_W,
    ok = ft$ok,
    pdHess = ifelse(is.na(ft$pdHess), FALSE, ft$pdHess),
    elapsed_sec = ft$elapsed_sec,
    AIC = ft$AIC,
    BIC = ft$BIC,
    logLik = ft$logLik,
    message = ifelse(is.na(ft$message), "", ft$message)
  )
}

## ============================================================
## 10) Run the full feasibility grid in parallel
## ============================================================
## Uses parallel::parLapply, so it should work across platforms.
##
## keep_full_results = TRUE can consume a lot of memory.

run_feasibility_grid_parallel_safe <- function(
    scenarios,
    repeatability = 0.5,
    keep_full_results = FALSE,
    seed_offset = 1000,
    n_cores = max(1, parallel::detectCores() - 1)
) {
  stopifnot(n_cores >= 1)
  
  scenarios_df <- as.data.frame(scenarios)
  
  cl <- parallel::makeCluster(n_cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  
  parallel::clusterEvalQ(cl, {
    library(MASS)
    library(data.table)
    library(dplyr)
    library(tidyr)
    library(purrr)
    library(tibble)
    library(glmmTMB)
    NULL
  })
  
  parallel::clusterExport(
    cl,
    varlist = c(
      "cov2cor_safe",
      "is_pos_def",
      "extract_pdHess",
      "get_loading_sd",
      "make_scenario_truth_feasibility",
      "simulate_twolevel_gllvm_data",
      "make_glmmTMB_formula",
      "fit_true_model",
      "run_one_feasibility_scenario",
      "summarise_one_feasibility_result"
    ),
    envir = environment()
  )
  
  scenario_list <- split(scenarios_df, seq_len(nrow(scenarios_df)))
  
  worker_fun <- function(sc_row) {
    out <- tryCatch(
      {
        one_res <- run_one_feasibility_scenario(
          scenario_row = sc_row,
          repeatability = repeatability,
          seed_offset = seed_offset
        )
        
        one_sum <- summarise_one_feasibility_result(one_res)
        
        if (keep_full_results) {
          list(summary = one_sum, raw = one_res)
        } else {
          list(summary = one_sum, raw = NULL)
        }
      },
      error = function(e) {
        sc <- as.list(sc_row)
        
        fail_sum <- tibble(
          scenario_id = sc$scenario_id,
          sim_rep = sc$sim_rep,
          n_traits = sc$n_traits,
          n_individuals = sc$n_individuals,
          n_repeats = sc$n_repeats,
          d_B_true = sc$d_B_true,
          d_W_true = sc$d_W_true,
          signal_B = if (!is.null(sc$signal_B)) sc$signal_B else NA_character_,
          signal_W = if (!is.null(sc$signal_W)) sc$signal_W else NA_character_,
          loading_sd_B = NA_real_,
          loading_sd_W = NA_real_,
          ok = FALSE,
          pdHess = FALSE,
          elapsed_sec = NA_real_,
          AIC = NA_real_,
          BIC = NA_real_,
          logLik = NA_real_,
          message = paste("worker_error:", conditionMessage(e))
        )
        
        list(summary = fail_sum, raw = NULL)
      }
    )
    
    out
  }
  
  pbapply::pboptions(type = "timer")
  res_list <- pbapply::pblapply(
    X = scenario_list,
    FUN = worker_fun,
    cl = cl
  )
  
  summary_tbl <- bind_rows(lapply(res_list, `[[`, "summary"))
  raw_results <- if (keep_full_results) lapply(res_list, `[[`, "raw") else NULL
  
  list(
    summary = summary_tbl,
    raw_results = raw_results
  )
}

## ============================================================
## 11) Aggregate feasibility results across replicates
## ============================================================
## This is the key table for answering the sample-size question.

aggregate_feasibility_summary <- function(summary_tbl) {
  summary_tbl %>%
    group_by(
      n_traits, n_individuals, n_repeats,
      d_B_true, d_W_true, signal_B, signal_W
    ) %>%
    summarise(
      n_runs = n(),
      prop_ok = mean(ok, na.rm = TRUE),
      prop_pdHess = mean(pdHess, na.rm = TRUE),
      median_elapsed_sec = median(elapsed_sec, na.rm = TRUE),
      mean_elapsed_sec = mean(elapsed_sec, na.rm = TRUE),
      mean_AIC = mean(AIC, na.rm = TRUE),
      mean_BIC = mean(BIC, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(
      d_B_true, d_W_true, signal_B, signal_W,
      n_traits, n_individuals, n_repeats
    )
}

## ============================================================
## 12) Minimal examples
## ============================================================

## ------------------------------------------------------------
## Example 1: one truth object and one fit
## ------------------------------------------------------------
truth_ex <- make_scenario_truth_feasibility(
  n_traits = 10,
  d_B_true = 0,
  d_W_true = 1,
  repeatability = 0.4,
  signal_B = "moderate",
  signal_W = "moderate",
  seed = 123
)

truth_ex$loading_sd_B
truth_ex$loading_sd_W
truth_ex$R_B[1:5, 1:5]
truth_ex$R_W[1:5, 1:5]

sim_ex <- simulate_twolevel_gllvm_data(
  scenario_truth = truth_ex,
  n_individuals = 50,
  n_repeats = 5,
  seed = 99
)

head(sim_ex$dat_long)

fit_ex <- fit_true_model(
  dat_long = sim_ex$dat_long,
  d_B_true = truth_ex$d_B_true,
  d_W_true = truth_ex$d_W_true
)

fit_ex$ok
fit_ex$pdHess
fit_ex$elapsed_sec

## ------------------------------------------------------------
## Example 2: one scenario wrapper
## ------------------------------------------------------------
example_scenario <- data.table(
  scenario_id = 999,
  n_traits = 10,
  n_individuals = 40,
  n_repeats = 8,
  d_B_true = 0,
  d_W_true = 1,
  signal_B = "none",
  signal_W = "moderate",
  sim_rep = 1
)

example_res <- run_one_feasibility_scenario(
  scenario_row = example_scenario,
  repeatability = 0.4
)

example_res$fit
summarise_one_feasibility_result(example_res)

## ------------------------------------------------------------
## Example 3: full parallel workflow
## ------------------------------------------------------------
small_scenarios <- make_scenario_grid_feasibility(
  n_traits_vec = c(5, 10, 20),
  n_individuals_vec = c(20, 40, 50),
  n_repeats_vec = c(3, 5, 10),
  dB_true_vec = c(0, 1),
  dW_true_vec = c(0, 1),
  signal_B_vec = c("weak", "moderate", "strong"),
  signal_W_vec = c("weak", "moderate", "strong"),
  n_reps = 10
)

small_run <- run_feasibility_grid_parallel_safe(
  scenarios = small_scenarios,
  repeatability = 0.5, # variance is shared equally for B and W
  keep_full_results = FALSE,
  n_cores = max(1, parallel::detectCores() - 1)
)

small_run$summary

agg_small <- aggregate_feasibility_summary(small_run$summary)
print(agg_small, n = Inf)

## ============================================================
## 13) Suggested outputs to save
## ============================================================
## saveRDS(small_run$summary, "feasibility_summary.rds")
## saveRDS(agg_small, "feasibility_summary_aggregated.rds")