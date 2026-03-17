## ============================================================
## Version 2: Recovery simulation for two-level GLLVM
## ------------------------------------------------------------
## Aim:
##   In the region where the model can be fitted, assess recovery of:
##     - true between-individual rank (d_B)
##     - true within-individual rank (d_W)
##     - between-individual covariance / correlation structure
##     - within-individual covariance / correlation structure
##     - repeatability
##     - approximate communality
##
## Design:
##   - uses the simpler direct truth construction from the
##     feasibility-first simulation
##   - allows d_B = 0 and/or d_W = 0
##   - uses signal_B / signal_W = weak / moderate / strong
##   - optionally uses profile_B / profile_W = flat / moderate / steep
##     to determine how shared variance is distributed across axes
##   - fits a small grid of candidate models
##   - selects one model by AIC or BIC
##   - computes recovery summaries
##
## Important note:
##   Exact extraction of the model-implied Sigma_B and Sigma_W from
##   glmmTMB reduced-rank fits is not straightforward. Here, recovery
##   of covariance/correlation is summarized pragmatically using the
##   covariance of fitted conditional modes from ranef():
##      - ID     -> approximate between-individual structure
##      - obs_ID -> approximate within-individual structure
##
## This is a practical summary for simulation, but not identical to
## reading off the internal variance parameters.
## ============================================================

rm(list = ls())

## ============================================================
## 1) Packages
## ============================================================
library(MASS)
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
## Check that a matrix is square and finite
## ------------------------------------------------------------
is_finite_square_matrix <- function(M) {
  is.matrix(M) &&
    nrow(M) == ncol(M) &&
    all(is.finite(M))
}

## ------------------------------------------------------------
## Extract pdHess from glmmTMB fits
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
## Return one SD per latent axis
##
## signal:
##   weak / moderate / strong
##
## profile:
##   flat      = all axes similar
##   moderate  = first axis somewhat larger
##   steep     = first axis clearly dominant
##
## level_variance:
##   variance budget available at that level
##   e.g. repeatability for the between level
##
## Logic:
##   target average communality = target_comm
##   total expected shared variance per trait at the level is
##   approximately:
##       total_shared_var = level_variance * target_comm
##   This shared variance is then distributed across d axes using
##   weights determined by the profile.
## ------------------------------------------------------------
get_loading_sds <- function(
    d,
    signal = c("weak", "moderate", "strong"),
    level_variance = 0.5,
    profile = c("flat", "moderate", "steep")
) {
  signal <- match.arg(signal)
  profile <- match.arg(profile)
  
  if (d == 0) return(numeric(0))
  
  target_comm <- switch(
    signal,
    weak = 0.05,
    moderate = 0.15,
    strong = 0.30
  )
  
  total_shared_var <- level_variance * target_comm
  
  weights <- switch(
    profile,
    flat = rep(1, d),
    moderate = seq(from = d, to = 1, length.out = d),
    steep = exp(seq(from = 0, to = -2, length.out = d))
  )
  
  weights <- weights / sum(weights)
  
  ## If axis k gets expected contribution total_shared_var * weights[k],
  ## then its loading SD is sqrt(contribution).
  sds <- sqrt(total_shared_var * weights)
  
  sds
}

## ------------------------------------------------------------
## Extract lower triangle of a square matrix
## ------------------------------------------------------------
vec_lower_tri <- function(M, diag = FALSE) {
  M[lower.tri(M, diag = diag)]
}

## ------------------------------------------------------------
## Safe covariance
## ------------------------------------------------------------
safe_cov <- function(X) {
  X <- as.matrix(X)
  if (nrow(X) < 2) {
    return(matrix(NA_real_, ncol(X), ncol(X)))
  }
  out <- try(stats::cov(X), silent = TRUE)
  if (inherits(out, "try-error")) {
    return(matrix(NA_real_, ncol(X), ncol(X)))
  }
  out
}

## ------------------------------------------------------------
## Compare lower triangles of two matrices
## ------------------------------------------------------------
compare_matrix_lower <- function(M_hat, M_true) {
  if (is.null(M_hat) || is.null(M_true)) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  if (!all(dim(M_hat) == dim(M_true))) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  
  x <- vec_lower_tri(M_hat, diag = FALSE)
  y <- vec_lower_tri(M_true, diag = FALSE)
  keep <- is.finite(x) & is.finite(y)
  
  if (sum(keep) < 2) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  
  x <- x[keep]
  y <- y[keep]
  
  list(
    cor = suppressWarnings(cor(x, y)),
    bias = mean(x - y),
    rmse = sqrt(mean((x - y)^2))
  )
}

## ------------------------------------------------------------
## Compare vectors
## ------------------------------------------------------------
compare_vector <- function(x_hat, x_true) {
  if (is.null(x_hat) || is.null(x_true)) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  if (length(x_hat) != length(x_true)) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  
  keep <- is.finite(x_hat) & is.finite(x_true)
  if (sum(keep) < 2) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  
  x_hat <- x_hat[keep]
  x_true <- x_true[keep]
  
  list(
    cor = suppressWarnings(cor(x_hat, x_true)),
    bias = mean(x_hat - x_true),
    rmse = sqrt(mean((x_hat - x_true)^2))
  )
}

## ============================================================
## 3) Scenario grid for recovery
## ============================================================
## Usually this should be run only in a feasible region identified
## by the feasibility-first simulation.
##
## profile_B and profile_W control how variance is distributed
## across multiple axes when d > 1.
## If d = 0, both signal and profile are irrelevant and are stored
## as "none".
## ============================================================

make_scenario_grid_recovery <- function(
    n_traits_vec      = c(5, 10, 20),
    n_individuals_vec = c(50, 100, 200),
    n_repeats_vec     = c(3, 5, 10),
    dB_true_vec       = c(0, 1, 2),
    dW_true_vec       = c(0, 1, 2),
    signal_B_vec      = c("moderate"),
    signal_W_vec      = c("moderate"),
    profile_B_vec     = c("moderate"),
    profile_W_vec     = c("moderate"),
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
    profile_B     = profile_B_vec,
    profile_W     = profile_W_vec,
    sim_rep       = seq_len(n_reps),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  ) %>%
    filter(d_B_true <= n_traits,
           d_W_true <= n_traits) %>%
    mutate(
      signal_B = ifelse(d_B_true == 0, "none", signal_B),
      signal_W = ifelse(d_W_true == 0, "none", signal_W),
      profile_B = ifelse(d_B_true == 0, "none", profile_B),
      profile_W = ifelse(d_W_true == 0, "none", profile_W)
    ) %>%
    distinct() %>%
    mutate(
      scenario_id = row_number()
    )
  
  as.data.table(grid)
}

## ============================================================
## 4) Truth construction
## ============================================================
## We simulate a two-level covariance structure:
##
##   Sigma_B = Lambda_B Lambda_B' + S_B
##   Sigma_W = Lambda_W Lambda_W' + S_W
##
## with total trait variance fixed at 1 and split across levels by
## repeatability.
##
## Key points:
##   - signal controls the total shared variance at a level
##   - profile controls how that shared variance is distributed
##     across multiple axes
##   - loading_sds_B/W are vectors of SDs, one per axis
## ============================================================

make_scenario_truth_recovery <- function(
    n_traits,
    d_B_true,
    d_W_true,
    repeatability = 0.5,
    signal_B = c("moderate", "weak", "strong"),
    signal_W = c("moderate", "weak", "strong"),
    profile_B = c("flat", "moderate", "steep"),
    profile_W = c("flat", "moderate", "steep"),
    seed = NULL
) {
  if (!is.null(seed)) set.seed(seed)
  
  signal_B <- match.arg(signal_B)
  signal_W <- match.arg(signal_W)
  profile_B <- match.arg(profile_B)
  profile_W <- match.arg(profile_W)
  
  stopifnot(repeatability > 0, repeatability < 1)
  
  mu <- rep(0, n_traits)
  var_total <- rep(1, n_traits)
  
  varB_target <- repeatability * var_total
  varW_target <- (1 - repeatability) * var_total
  
  ## Axis-specific SDs
  loading_sds_B <- get_loading_sds(
    d = d_B_true,
    signal = signal_B,
    level_variance = repeatability,
    profile = profile_B
  )
  
  loading_sds_W <- get_loading_sds(
    d = d_W_true,
    signal = signal_W,
    level_variance = 1 - repeatability,
    profile = profile_W
  )
  
  ## ----------------------------------------------------------
  ## Between-individual loading matrix
  ## ----------------------------------------------------------
  if (d_B_true == 0) {
    Lambda_B <- matrix(0, nrow = n_traits, ncol = 0)
    shared_var_B <- rep(0, n_traits)
  } else {
    ## First draw standard-normal loadings, then scale each column
    ## by its own axis-specific SD.
    Lambda_B <- matrix(
      rnorm(n_traits * d_B_true, mean = 0, sd = 1),
      nrow = n_traits, ncol = d_B_true
    )
    Lambda_B <- sweep(Lambda_B, 2, loading_sds_B, `*`)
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
      rnorm(n_traits * d_W_true, mean = 0, sd = 1),
      nrow = n_traits, ncol = d_W_true
    )
    Lambda_W <- sweep(Lambda_W, 2, loading_sds_W, `*`)
    shared_var_W <- rowSums(Lambda_W^2)
  }
  
  ## ----------------------------------------------------------
  ## Diagonal uniquenesses
  ## ----------------------------------------------------------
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
    profile_B = if (d_B_true == 0) "none" else profile_B,
    profile_W = if (d_W_true == 0) "none" else profile_W,
    loading_sds_B = loading_sds_B,
    loading_sds_W = loading_sds_W,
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
    Sigma_B = scenario_truth$Sigma_B,
    Sigma_W = scenario_truth$Sigma_W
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
  
  ## One between-individual vector per individual
  U <- MASS::mvrnorm(
    n = N,
    mu = rep(0, Tt),
    Sigma = scenario_truth$Sigma_B
  )
  colnames(U) <- paste0("trait", seq_len(Tt))
  
  ## One within-individual vector per observation
  n_obs <- N * J
  E <- MASS::mvrnorm(
    n = n_obs,
    mu = rep(0, Tt),
    Sigma = scenario_truth$Sigma_W
  )
  colnames(E) <- paste0("trait", seq_len(Tt))
  
  id_vec     <- rep(seq_len(N), each = J)
  repeat_vec <- rep(seq_len(J), times = N)
  obs_id_vec <- seq_len(n_obs)
  
  U_expanded <- U[id_vec, , drop = FALSE]
  Y <- sweep(U_expanded + E, 2, scenario_truth$mu, `+`)
  colnames(Y) <- paste0("trait", seq_len(Tt))
  
  dat_wide <- data.frame(
    ID     = factor(id_vec),
    repeats = repeat_vec,
    obs_ID = factor(obs_id_vec),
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
## 6) Candidate fitting grid
## ============================================================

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

fit_one_glmmTMB <- function(dat_long, d_B, d_W) {
  fml <- make_glmmTMB_formula(d_B = d_B, d_W = d_W)
  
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
      d_B = d_B,
      d_W = d_W,
      elapsed_sec = elapsed_sec,
      AIC = NA_real_,
      BIC = NA_real_,
      logLik = NA_real_,
      pdHess = NA,
      message = as.character(fit)
    ))
  }
  
  list(
    ok = TRUE,
    fit = fit,
    d_B = d_B,
    d_W = d_W,
    elapsed_sec = elapsed_sec,
    AIC = AIC(fit),
    BIC = BIC(fit),
    logLik = as.numeric(logLik(fit)),
    pdHess = extract_pdHess(fit),
    message = NA_character_
  )
}

make_candidate_grid <- function(
    d_B_true,
    d_W_true,
    max_rank = 3
) {
  d_B_candidates <- sort(unique(pmax(0, pmin(max_rank, c(d_B_true - 1, d_B_true, d_B_true + 1)))))
  d_W_candidates <- sort(unique(pmax(0, pmin(max_rank, c(d_W_true - 1, d_W_true, d_W_true + 1)))))
  
  expand.grid(
    d_B = d_B_candidates,
    d_W = d_W_candidates,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
}

fit_rank_grid <- function(
    dat_long,
    d_B_true,
    d_W_true,
    max_rank = 3
) {
  rank_grid <- make_candidate_grid(
    d_B_true = d_B_true,
    d_W_true = d_W_true,
    max_rank = max_rank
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
    d_B = map_int(out, "d_B"),
    d_W = map_int(out, "d_W"),
    ok = map_lgl(out, "ok"),
    elapsed_sec = map_dbl(out, "elapsed_sec"),
    AIC = map_dbl(out, "AIC"),
    BIC = map_dbl(out, "BIC"),
    logLik = map_dbl(out, "logLik"),
    pdHess = map_lgl(out, ~ if (is.na(.x$pdHess)) FALSE else .x$pdHess),
    message = map_chr(out, ~ ifelse(is.na(.x$message), "", .x$message))
  ) %>%
    arrange(AIC)
  
  list(
    fits = out,
    summary = fits_tbl
  )
}

select_best_model <- function(
    fit_grid_obj,
    criterion = c("AIC", "BIC"),
    require_pdHess = TRUE
) {
  criterion <- match.arg(criterion)
  
  tab <- fit_grid_obj$summary
  cand <- tab %>% filter(ok)
  
  if (nrow(cand) == 0) return(NULL)
  
  if (require_pdHess) {
    cand_pd <- cand %>% filter(pdHess)
    if (nrow(cand_pd) > 0) cand <- cand_pd
  }
  
  cand <- cand %>% arrange(.data[[criterion]], .data$BIC)
  best_row <- cand[1, ]
  
  idx <- which(
    map_int(fit_grid_obj$fits, "d_B") == best_row$d_B &
      map_int(fit_grid_obj$fits, "d_W") == best_row$d_W
  )[1]
  
  list(
    selected_row = best_row,
    selected_fit = fit_grid_obj$fits[[idx]]
  )
}

## ============================================================
## 7) Extract approximate recovered covariance structure
## ============================================================

ranef_group_to_matrix <- function(fit, group_name) {
  re_obj <- try(ranef(fit), silent = TRUE)
  if (inherits(re_obj, "try-error")) return(NULL)
  if (is.null(re_obj$cond[[group_name]])) return(NULL)
  
  x <- re_obj$cond[[group_name]]
  
  if (is.data.frame(x) || is.matrix(x)) {
    X <- as.data.frame(x)
    rn <- rownames(X)
    X <- as.matrix(X)
    rownames(X) <- rn
    return(X)
  }
  
  if (is.array(x)) {
    dm <- dim(x)
    if (length(dm) == 2) {
      X <- matrix(x, nrow = dm[1], ncol = dm[2])
      rownames(X) <- dimnames(x)[[1]]
      colnames(X) <- dimnames(x)[[2]]
      return(X)
    }
    if (length(dm) == 3) {
      x2 <- drop(x)
      if (is.matrix(x2)) return(x2)
    }
  }
  
  NULL
}

extract_empirical_cov_from_fit <- function(fit) {
  RE_ID  <- ranef_group_to_matrix(fit, "ID")
  RE_obs <- ranef_group_to_matrix(fit, "obs_ID")
  
  Sigma_B_hat <- if (!is.null(RE_ID)) safe_cov(RE_ID) else NULL
  Sigma_W_hat <- if (!is.null(RE_obs)) safe_cov(RE_obs) else NULL
  
  if (!is.null(Sigma_B_hat) && !is_finite_square_matrix(Sigma_B_hat)) {
    Sigma_B_hat <- NULL
  }
  if (!is.null(Sigma_W_hat) && !is_finite_square_matrix(Sigma_W_hat)) {
    Sigma_W_hat <- NULL
  }
  
  R_B_hat <- if (!is.null(Sigma_B_hat) && all(diag(Sigma_B_hat) > 0)) {
    cov2cor_safe(Sigma_B_hat)
  } else {
    NULL
  }
  
  R_W_hat <- if (!is.null(Sigma_W_hat) && all(diag(Sigma_W_hat) > 0)) {
    cov2cor_safe(Sigma_W_hat)
  } else {
    NULL
  }
  
  list(
    RE_ID = RE_ID,
    RE_obs = RE_obs,
    Sigma_B_hat = Sigma_B_hat,
    Sigma_W_hat = Sigma_W_hat,
    R_B_hat = R_B_hat,
    R_W_hat = R_W_hat
  )
}

extract_repeatability_hat <- function(Sigma_B_hat, Sigma_W_hat) {
  if (is.null(Sigma_B_hat) || is.null(Sigma_W_hat)) return(NULL)
  
  vb <- diag(Sigma_B_hat)
  vw <- diag(Sigma_W_hat)
  
  if (length(vb) != length(vw)) return(NULL)
  vb / (vb + vw)
}

approx_communality_from_cov <- function(Sigma_hat, d) {
  if (is.null(Sigma_hat)) return(NULL)
  if (d == 0) return(rep(0, nrow(Sigma_hat)))
  
  if (!is_finite_square_matrix(Sigma_hat)) return(NULL)
  if (any(diag(Sigma_hat) <= 0)) return(NULL)
  
  ee <- try(eigen(Sigma_hat, symmetric = TRUE), silent = TRUE)
  if (inherits(ee, "try-error")) return(NULL)
  if (any(!is.finite(ee$values))) return(NULL)
  
  ## Numerical safeguard
  eigvals <- pmax(ee$values, 0)
  
  d_use <- min(d, length(eigvals))
  if (d_use == 0) return(rep(0, nrow(Sigma_hat)))
  
  Qd <- ee$vectors[, seq_len(d_use), drop = FALSE]
  Dd <- diag(eigvals[seq_len(d_use)], nrow = d_use)
  shared_hat <- Qd %*% Dd %*% t(Qd)
  
  out <- diag(shared_hat) / diag(Sigma_hat)
  out[!is.finite(out)] <- NA_real_
  out
}

## ============================================================
## 8) Run one recovery scenario
## ============================================================

run_one_recovery_scenario <- function(
    scenario_row,
    repeatability = 0.5,
    max_rank = 3,
    seed_offset = 1000
) {
  scenario_row <- as.list(scenario_row)
  
  truth <- make_scenario_truth_recovery(
    n_traits = scenario_row$n_traits,
    d_B_true = scenario_row$d_B_true,
    d_W_true = scenario_row$d_W_true,
    repeatability = repeatability,
    signal_B = if (scenario_row$d_B_true == 0) "moderate" else scenario_row$signal_B,
    signal_W = if (scenario_row$d_W_true == 0) "moderate" else scenario_row$signal_W,
    profile_B = if (scenario_row$d_B_true == 0) "flat" else scenario_row$profile_B,
    profile_W = if (scenario_row$d_W_true == 0) "flat" else scenario_row$profile_W,
    seed = seed_offset + scenario_row$scenario_id
  )
  
  sim_dat <- simulate_twolevel_gllvm_data(
    scenario_truth = truth,
    n_individuals = scenario_row$n_individuals,
    n_repeats = scenario_row$n_repeats,
    seed = seed_offset + scenario_row$scenario_id + 1e6
  )
  
  fit_res <- fit_rank_grid(
    dat_long = sim_dat$dat_long,
    d_B_true = scenario_row$d_B_true,
    d_W_true = scenario_row$d_W_true,
    max_rank = max_rank
  )
  
  list(
    scenario = scenario_row,
    truth = truth,
    data = sim_dat,
    fits = fit_res
  )
}

## ============================================================
## 9) Summarise one recovery result
## ============================================================

summarise_one_recovery_result <- function(
    one_result,
    criterion = c("AIC", "BIC"),
    require_pdHess = TRUE
) {
  criterion <- match.arg(criterion)
  
  best <- select_best_model(
    fit_grid_obj = one_result$fits,
    criterion = criterion,
    require_pdHess = require_pdHess
  )
  
  sc <- one_result$scenario
  truth <- one_result$truth
  true_idx <- compute_true_indices(truth)
  
  if (is.null(best)) {
    return(tibble(
      scenario_id = sc$scenario_id,
      sim_rep = sc$sim_rep,
      n_traits = sc$n_traits,
      n_individuals = sc$n_individuals,
      n_repeats = sc$n_repeats,
      d_B_true = sc$d_B_true,
      d_W_true = sc$d_W_true,
      signal_B = truth$signal_B,
      signal_W = truth$signal_W,
      profile_B = truth$profile_B,
      profile_W = truth$profile_W,
      criterion = criterion,
      selected_d_B = NA_integer_,
      selected_d_W = NA_integer_,
      recovered_d_B = NA,
      recovered_d_W = NA,
      recovered_both = NA,
      pdHess = NA,
      AIC = NA_real_,
      BIC = NA_real_,
      logLik = NA_real_,
      elapsed_sec = NA_real_,
      cor_R_B = NA_real_,
      bias_R_B = NA_real_,
      rmse_R_B = NA_real_,
      cor_R_W = NA_real_,
      bias_R_W = NA_real_,
      rmse_R_W = NA_real_,
      cor_Sigma_B = NA_real_,
      bias_Sigma_B = NA_real_,
      rmse_Sigma_B = NA_real_,
      cor_Sigma_W = NA_real_,
      bias_Sigma_W = NA_real_,
      rmse_Sigma_W = NA_real_,
      cor_repeatability = NA_real_,
      bias_repeatability = NA_real_,
      rmse_repeatability = NA_real_,
      cor_communality_B = NA_real_,
      bias_communality_B = NA_real_,
      rmse_communality_B = NA_real_,
      cor_communality_W = NA_real_,
      bias_communality_W = NA_real_,
      rmse_communality_W = NA_real_
    ))
  }
  
  fit_obj <- best$selected_fit$fit
  fit_sum <- best$selected_row
  
  est <- extract_empirical_cov_from_fit(fit_obj)
  
  repeat_hat <- extract_repeatability_hat(
    Sigma_B_hat = est$Sigma_B_hat,
    Sigma_W_hat = est$Sigma_W_hat
  )
  
  comm_B_hat <- approx_communality_from_cov(
    Sigma_hat = est$Sigma_B_hat,
    d = fit_sum$d_B
  )
  comm_W_hat <- approx_communality_from_cov(
    Sigma_hat = est$Sigma_W_hat,
    d = fit_sum$d_W
  )
  
  cmp_R_B <- compare_matrix_lower(est$R_B_hat, truth$R_B)
  cmp_R_W <- compare_matrix_lower(est$R_W_hat, truth$R_W)
  
  cmp_Sigma_B <- compare_matrix_lower(est$Sigma_B_hat, truth$Sigma_B)
  cmp_Sigma_W <- compare_matrix_lower(est$Sigma_W_hat, truth$Sigma_W)
  
  cmp_rep <- compare_vector(repeat_hat, true_idx$repeatability)
  cmp_comm_B <- compare_vector(comm_B_hat, true_idx$communality_B)
  cmp_comm_W <- compare_vector(comm_W_hat, true_idx$communality_W)
  
  tibble(
    scenario_id = sc$scenario_id,
    sim_rep = sc$sim_rep,
    n_traits = sc$n_traits,
    n_individuals = sc$n_individuals,
    n_repeats = sc$n_repeats,
    d_B_true = sc$d_B_true,
    d_W_true = sc$d_W_true,
    signal_B = truth$signal_B,
    signal_W = truth$signal_W,
    profile_B = truth$profile_B,
    profile_W = truth$profile_W,
    criterion = criterion,
    
    selected_d_B = fit_sum$d_B,
    selected_d_W = fit_sum$d_W,
    recovered_d_B = fit_sum$d_B == sc$d_B_true,
    recovered_d_W = fit_sum$d_W == sc$d_W_true,
    recovered_both = (fit_sum$d_B == sc$d_B_true) & (fit_sum$d_W == sc$d_W_true),
    
    pdHess = fit_sum$pdHess,
    AIC = fit_sum$AIC,
    BIC = fit_sum$BIC,
    logLik = fit_sum$logLik,
    elapsed_sec = fit_sum$elapsed_sec,
    
    cor_R_B = cmp_R_B$cor,
    bias_R_B = cmp_R_B$bias,
    rmse_R_B = cmp_R_B$rmse,
    
    cor_R_W = cmp_R_W$cor,
    bias_R_W = cmp_R_W$bias,
    rmse_R_W = cmp_R_W$rmse,
    
    cor_Sigma_B = cmp_Sigma_B$cor,
    bias_Sigma_B = cmp_Sigma_B$bias,
    rmse_Sigma_B = cmp_Sigma_B$rmse,
    
    cor_Sigma_W = cmp_Sigma_W$cor,
    bias_Sigma_W = cmp_Sigma_W$bias,
    rmse_Sigma_W = cmp_Sigma_W$rmse,
    
    cor_repeatability = cmp_rep$cor,
    bias_repeatability = cmp_rep$bias,
    rmse_repeatability = cmp_rep$rmse,
    
    cor_communality_B = cmp_comm_B$cor,
    bias_communality_B = cmp_comm_B$bias,
    rmse_communality_B = cmp_comm_B$rmse,
    
    cor_communality_W = cmp_comm_W$cor,
    bias_communality_W = cmp_comm_W$bias,
    rmse_communality_W = cmp_comm_W$rmse
  )
}

## ============================================================
## 10) Run the recovery grid in parallel
## ============================================================

run_recovery_grid_parallel_safe <- function(
    scenarios,
    repeatability = 0.5,
    max_rank = 3,
    criterion = c("AIC", "BIC"),
    require_pdHess = TRUE,
    keep_full_results = FALSE,
    seed_offset = 1000,
    n_cores = max(1, parallel::detectCores() - 1)
) {
  criterion <- match.arg(criterion)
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
      "is_finite_square_matrix",
      "extract_pdHess",
      "get_loading_sds",
      "vec_lower_tri",
      "safe_cov",
      "compare_matrix_lower",
      "compare_vector",
      "make_scenario_truth_recovery",
      "compute_true_indices",
      "simulate_twolevel_gllvm_data",
      "make_glmmTMB_formula",
      "fit_one_glmmTMB",
      "make_candidate_grid",
      "fit_rank_grid",
      "select_best_model",
      "ranef_group_to_matrix",
      "extract_empirical_cov_from_fit",
      "extract_repeatability_hat",
      "approx_communality_from_cov",
      "run_one_recovery_scenario",
      "summarise_one_recovery_result"
    ),
    envir = environment()
  )
  
  scenario_list <- split(scenarios_df, seq_len(nrow(scenarios_df)))
  
  worker_fun <- function(sc_row) {
    out <- tryCatch(
      {
        one_res <- run_one_recovery_scenario(
          scenario_row = sc_row,
          repeatability = repeatability,
          max_rank = max_rank,
          seed_offset = seed_offset
        )
        
        one_sum <- summarise_one_recovery_result(
          one_result = one_res,
          criterion = criterion,
          require_pdHess = require_pdHess
        )
        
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
          profile_B = if (!is.null(sc$profile_B)) sc$profile_B else NA_character_,
          profile_W = if (!is.null(sc$profile_W)) sc$profile_W else NA_character_,
          criterion = criterion,
          selected_d_B = NA_integer_,
          selected_d_W = NA_integer_,
          recovered_d_B = FALSE,
          recovered_d_W = FALSE,
          recovered_both = FALSE,
          pdHess = FALSE,
          AIC = NA_real_,
          BIC = NA_real_,
          logLik = NA_real_,
          elapsed_sec = NA_real_,
          cor_R_B = NA_real_,
          bias_R_B = NA_real_,
          rmse_R_B = NA_real_,
          cor_R_W = NA_real_,
          bias_R_W = NA_real_,
          rmse_R_W = NA_real_,
          cor_Sigma_B = NA_real_,
          bias_Sigma_B = NA_real_,
          rmse_Sigma_B = NA_real_,
          cor_Sigma_W = NA_real_,
          bias_Sigma_W = NA_real_,
          rmse_Sigma_W = NA_real_,
          cor_repeatability = NA_real_,
          bias_repeatability = NA_real_,
          rmse_repeatability = NA_real_,
          cor_communality_B = NA_real_,
          bias_communality_B = NA_real_,
          rmse_communality_B = NA_real_,
          cor_communality_W = NA_real_,
          bias_communality_W = NA_real_,
          rmse_communality_W = NA_real_,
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
## 11) Aggregate recovery results
## ============================================================

aggregate_recovery_summary <- function(summary_tbl) {
  summary_tbl %>%
    group_by(
      n_traits, n_individuals, n_repeats,
      d_B_true, d_W_true, signal_B, signal_W,
      profile_B, profile_W, criterion
    ) %>%
    summarise(
      n_runs = n(),
      
      prop_recovered_d_B = mean(recovered_d_B, na.rm = TRUE),
      prop_recovered_d_W = mean(recovered_d_W, na.rm = TRUE),
      prop_recovered_both = mean(recovered_both, na.rm = TRUE),
      
      prop_pdHess = mean(pdHess, na.rm = TRUE),
      
      mean_selected_d_B = mean(selected_d_B, na.rm = TRUE),
      mean_selected_d_W = mean(selected_d_W, na.rm = TRUE),
      
      mean_cor_R_B = mean(cor_R_B, na.rm = TRUE),
      mean_rmse_R_B = mean(rmse_R_B, na.rm = TRUE),
      
      mean_cor_R_W = mean(cor_R_W, na.rm = TRUE),
      mean_rmse_R_W = mean(rmse_R_W, na.rm = TRUE),
      
      mean_cor_Sigma_B = mean(cor_Sigma_B, na.rm = TRUE),
      mean_rmse_Sigma_B = mean(rmse_Sigma_B, na.rm = TRUE),
      
      mean_cor_Sigma_W = mean(cor_Sigma_W, na.rm = TRUE),
      mean_rmse_Sigma_W = mean(rmse_Sigma_W, na.rm = TRUE),
      
      mean_cor_repeatability = mean(cor_repeatability, na.rm = TRUE),
      mean_rmse_repeatability = mean(rmse_repeatability, na.rm = TRUE),
      
      mean_cor_communality_B = mean(cor_communality_B, na.rm = TRUE),
      mean_rmse_communality_B = mean(rmse_communality_B, na.rm = TRUE),
      
      mean_cor_communality_W = mean(cor_communality_W, na.rm = TRUE),
      mean_rmse_communality_W = mean(rmse_communality_W, na.rm = TRUE),
      
      mean_elapsed_sec = mean(elapsed_sec, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(
      d_B_true, d_W_true, signal_B, signal_W,
      profile_B, profile_W,
      n_traits, n_individuals, n_repeats
    )
}

## ============================================================
## 12) Minimal examples
## ============================================================

## ------------------------------------------------------------
## Example 1: one scenario
## ------------------------------------------------------------
example_scenario <- data.table(
  scenario_id = 999,
  n_traits = 10,
  n_individuals = 100,
  n_repeats = 5,
  d_B_true = 2,
  d_W_true = 2,
  signal_B = "moderate",
  signal_W = "moderate",
  profile_B = "steep",
  profile_W = "flat",
  sim_rep = 1
)

example_res <- run_one_recovery_scenario(
  scenario_row = example_scenario,
  repeatability = 0.5,
  max_rank = 3
)

example_res$truth$loading_sds_B
example_res$truth$loading_sds_W
example_res$fits$summary

summary_ex <- summarise_one_recovery_result(
  one_result = example_res,
  criterion = "AIC",
  require_pdHess = TRUE
)

summary_ex

## ------------------------------------------------------------
## Example 2: full parallel workflow
## ------------------------------------------------------------
small_scenarios <- make_scenario_grid_recovery(
  n_traits_vec = c(5, 10),
  n_individuals_vec = c(50, 100),
  n_repeats_vec = c(3, 5),
  dB_true_vec = c(0, 1, 2),
  dW_true_vec = c(0, 1, 2),
  signal_B_vec = c("moderate"),
  signal_W_vec = c("moderate"),
  profile_B_vec = c("moderate"),
  profile_W_vec = c("moderate"),
  n_reps = 5
)

small_run <- run_recovery_grid_parallel_safe(
  scenarios = small_scenarios,
  repeatability = 0.5,
  max_rank = 2,
  criterion = "AIC",
  require_pdHess = TRUE,
  keep_full_results = FALSE,
  n_cores = max(1, parallel::detectCores() - 1)
)

small_run$summary

agg_small <- aggregate_recovery_summary(small_run$summary)
agg_small

## ============================================================
## 13) Suggested outputs to save
## ============================================================
## saveRDS(small_run$summary, "recovery_summary.rds")
## saveRDS(agg_small, "recovery_summary_aggregated.rds")