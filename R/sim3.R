## ============================================================
## Statistical target:
##   At the between-individual level,
##     Sigma_B = Lambda_B %*% t(Lambda_B) + S_B
##   At the within-individual level,
##     Sigma_W = Lambda_W %*% t(Lambda_W) + S_W
##
##   We then ask whether the fitted reduced-rank model recovers:
##     - d_B and d_W
##     - Sigma_B and Sigma_W
##     - R_B and R_W
##     - repeatability
##     - communality
## ============================================================

rm(list = ls())

## ============================================================
## Packages
## ============================================================
library(MASS)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(glmmTMB)


## ============================================================
## 1. GENERATE TRUTH
## ============================================================
## Theory first:
##   y_ijt = mu_t + u_it + e_ijt
##   u_i   ~ N(0, Sigma_B)
##   e_ij  ~ N(0, Sigma_W)
##
##   Sigma_B = Lambda_B Lambda_B' + S_B
##   Sigma_W = Lambda_W Lambda_W' + S_W
##
## We fix total trait variance to 1 for every trait and partition
## that into between- and within-individual components.

generate_truth <- function(
    n_traits,
    d_B_true,
    d_W_true,
    repeatability = 0.5,
    signal_B = c("weak", "moderate", "strong", "none"),
    signal_W = c("weak", "moderate", "strong", "none"),
    profile_B = c("flat", "moderate", "steep", "none"),
    profile_W = c("flat", "moderate", "steep", "none"),
    min_uniqueness = 0.02,
    seed = NULL
) {
  if (!is.null(seed)) set.seed(seed)
  
  signal_B  <- match.arg(signal_B)
  signal_W  <- match.arg(signal_W)
  profile_B <- match.arg(profile_B)
  profile_W <- match.arg(profile_W)
  
  trait_names <- paste0("trait", seq_len(n_traits))
  mu <- rep(0, n_traits)
  
  ## ----------------------------------------------------------
  ## Target marginal variances
  ## ----------------------------------------------------------
  var_total <- rep(1, n_traits)
  var_B_target <- repeatability * var_total
  var_W_target <- (1 - repeatability) * var_total
  
  ## ----------------------------------------------------------
  ## Axis-level loading SDs
  ## ----------------------------------------------------------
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
  ## Helper: construct one level safely
  ## ----------------------------------------------------------
  build_one_level <- function(n_traits, d_true, loading_sds, var_target, trait_names) {
    if (d_true == 0) {
      Lambda <- matrix(0, nrow = n_traits, ncol = 0)
      shared <- rep(0, n_traits)
      uniq   <- pmax(var_target, min_uniqueness)
      Sigma  <- diag(uniq, nrow = n_traits)
    } else {
      ## raw loadings
      Lambda <- matrix(rnorm(n_traits * d_true), nrow = n_traits, ncol = d_true)
      Lambda <- sweep(Lambda, 2, loading_sds, `*`)
      
      ## shared variance implied by raw loadings
      shared_raw <- rowSums(Lambda^2)
      
      ## rescale traitwise if shared variance exceeds available target variance
      ## this preserves direction of loadings within each trait row
      scale_row <- rep(1, n_traits)
      too_large <- shared_raw > (var_target - min_uniqueness)
      
      if (any(too_large)) {
        scale_row[too_large] <- sqrt((var_target[too_large] - min_uniqueness) / shared_raw[too_large])
        scale_row[!is.finite(scale_row)] <- 1
        Lambda <- Lambda * scale_row
      }
      
      shared <- rowSums(Lambda^2)
      
      ## exact residual uniqueness, bounded below by min_uniqueness
      uniq <- pmax(var_target - shared, min_uniqueness)
      
      Sigma <- Lambda %*% t(Lambda) + diag(uniq, nrow = n_traits)
    }
    
    rownames(Lambda) <- trait_names
    rownames(Sigma) <- colnames(Sigma) <- trait_names
    
    S_mat <- diag(uniq, nrow = n_traits)
    rownames(S_mat) <- trait_names
    colnames(S_mat) <- trait_names
    
    list(
      Lambda = Lambda,
      shared = shared,
      uniq = uniq,
      S = S_mat,
      Sigma = Sigma
    )
  }
  
  ## ----------------------------------------------------------
  ## Build between and within levels
  ## ----------------------------------------------------------
  B_obj <- build_one_level(
    n_traits = n_traits,
    d_true = d_B_true,
    loading_sds = loading_sds_B,
    var_target = var_B_target,
    trait_names = trait_names
  )
  
  W_obj <- build_one_level(
    n_traits = n_traits,
    d_true = d_W_true,
    loading_sds = loading_sds_W,
    var_target = var_W_target,
    trait_names = trait_names
  )
  
  Sigma_B <- B_obj$Sigma
  Sigma_W <- W_obj$Sigma
  
  if (!is_pos_def(Sigma_B)) stop("Sigma_B is not positive definite.")
  if (!is_pos_def(Sigma_W)) stop("Sigma_W is not positive definite.")
  
  ## actual repeatability implied by the constructed truth
  repeatability_actual <- diag(Sigma_B) / (diag(Sigma_B) + diag(Sigma_W))
  
  list(
    n_traits      = n_traits,
    trait_names   = trait_names,
    d_B_true      = d_B_true,
    d_W_true      = d_W_true,
    mu            = mu,
    Lambda_B      = B_obj$Lambda,
    Lambda_W      = W_obj$Lambda,
    S_B           = B_obj$S,
    S_W           = W_obj$S,
    Sigma_B       = Sigma_B,
    Sigma_W       = Sigma_W,
    R_B           = cov2cor_safe(Sigma_B),
    R_W           = cov2cor_safe(Sigma_W),
    repeatability = repeatability_actual,
    communality_B = communality_from_truth(B_obj$Lambda, Sigma_B),
    communality_W = communality_from_truth(W_obj$Lambda, Sigma_W)
  )
}


## ============================================================
## 2. GENERATE OBSERVED DATASET
## ============================================================
## For each individual i:
##   U_i ~ MVN(0, Sigma_B)
## For each repeat j within individual i:
##   E_ij ~ MVN(0, Sigma_W)
## Observed vector:
##   Y_ij = mu + U_i + E_ij

simulate_dataset <- function(truth, n_individuals, n_repeats, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  
  Tt <- truth$n_traits
  N  <- n_individuals
  J  <- n_repeats
  n_obs <- N * J
  
  U <- MASS::mvrnorm(n = N, mu = rep(0, Tt), Sigma = truth$Sigma_B)
  E <- MASS::mvrnorm(n = n_obs, mu = rep(0, Tt), Sigma = truth$Sigma_W)
  
  colnames(U) <- truth$trait_names
  colnames(E) <- truth$trait_names
  
  id_vec        <- rep(seq_len(N), each = J)
  repeat_id_vec <- rep(seq_len(J), times = N)
  obs_id_vec    <- seq_len(n_obs)
  
  U_expanded <- U[id_vec, , drop = FALSE]
  Y <- sweep(U_expanded + E, 2, truth$mu, `+`)
  colnames(Y) <- truth$trait_names
  
  dat_wide <- data.frame(
    ID        = factor(id_vec),
    repeat_id = repeat_id_vec,
    obs_ID    = factor(obs_id_vec),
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
      trait  = factor(trait, levels = truth$trait_names),
      ID     = factor(ID),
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
## 3 & 4. CANDIDATE MODEL FITTING + FEASIBILITY QUESTION
## ============================================================
## The fitted model always has trait-specific intercepts:
##   value ~ 0 + trait
##
## Between-individual level:
##   ID
## Within-individual level:
##   obs_ID
##
## If d = 0:
##   diagonal covariance only
## If d > 0:
##   rr() + diag()
##   where rr() captures shared covariance and diag() captures
##   trait-specific uniqueness.

make_formula <- function(d_B, d_W) {
  fixed_part <- "value ~ 0 + trait"
  
  re_B <- if (d_B == 0) {
    "diag(0 + trait | ID)"
  } else {
    paste0("rr(0 + trait | ID, d = ", d_B, ") + diag(0 + trait | ID)")
  }
  
  re_W <- if (d_W == 0) {
    "diag(0 + trait | obs_ID)"
  } else {
    paste0("rr(0 + trait | obs_ID, d = ", d_W, ") + diag(0 + trait | obs_ID)")
  }
  
  as.formula(paste(fixed_part, "+", re_B, "+", re_W))
}

make_candidate_grid <- function(d_B_true, d_W_true, max_rank = 3) {
  d_B_candidates <- sort(unique(pmax(0, pmin(max_rank, c(d_B_true - 1, d_B_true, d_B_true + 1)))))
  d_W_candidates <- sort(unique(pmax(0, pmin(max_rank, c(d_W_true - 1, d_W_true, d_W_true + 1)))))
  
  expand.grid(
    d_B = d_B_candidates,
    d_W = d_W_candidates,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
}

fit_one_candidate <- function(dat_long, d_B, d_W) {
  fml <- make_formula(d_B, d_W)
  t0 <- proc.time()[["elapsed"]]
  
  fit <- try(
    glmmTMB(
      formula = fml,
      data = dat_long,
      REML = FALSE,  ## for model selection, use ML
      dispformula = ~ 0,
      control = glmmTMBControl(optCtrl = list(iter.max = 1e4, eval.max = 1e4))
    ),
    silent = TRUE
  )
  
  elapsed <- proc.time()[["elapsed"]] - t0
  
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
      elapsed_sec = elapsed,
      message = as.character(fit)
    ))
  }
  
  list(
    ok = TRUE,
    fit = fit,
    d_B = d_B,
    d_W = d_W,
    AIC = AIC(fit),
    BIC = BIC(fit),
    logLik = as.numeric(logLik(fit)),
    pdHess = extract_pdHess(fit),
    elapsed_sec = elapsed,
    message = ""
  )
}

fit_candidate_grid <- function(dat_long, d_B_true, d_W_true, max_rank = 3) {
  candidate_grid <- make_candidate_grid(d_B_true, d_W_true, max_rank)
  
  fits <- vector("list", nrow(candidate_grid))
  for (k in seq_len(nrow(candidate_grid))) {
    fits[[k]] <- fit_one_candidate(
      dat_long = dat_long,
      d_B = candidate_grid$d_B[k],
      d_W = candidate_grid$d_W[k]
    )
  }
  
  summary_tbl <- tibble(
    d_B = map_int(fits, "d_B"),
    d_W = map_int(fits, "d_W"),
    ok = map_lgl(fits, "ok"),
    AIC = map_dbl(fits, "AIC"),
    BIC = map_dbl(fits, "BIC"),
    logLik = map_dbl(fits, "logLik"),
    pdHess = map_lgl(fits, ~ if (is.na(.x$pdHess)) FALSE else .x$pdHess),
    elapsed_sec = map_dbl(fits, "elapsed_sec"),
    message = map_chr(fits, "message")
  )
  
  list(fits = fits, summary = summary_tbl)
}

select_best_model <- function(fit_grid_obj, criterion = c("AIC", "BIC"), require_pdHess = TRUE) {
  criterion <- match.arg(criterion)
  
  tab <- fit_grid_obj$summary %>% filter(ok)
  if (nrow(tab) == 0) return(NULL)
  
  if (require_pdHess) {
    tab_pd <- tab %>% filter(pdHess)
    if (nrow(tab_pd) > 0) tab <- tab_pd
  }
  
  tab <- tab %>% arrange(.data[[criterion]], .data$BIC)
  best_row <- tab[1, ]
  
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
## 5 & 6. RECOVERY STAGE + SCORING RECOVERY
## ============================================================
## Once a model is selected, we reconstruct:
##   Sigma_B_hat, Sigma_W_hat, R_B_hat, R_W_hat,
##   repeatability_hat, communality_hat.
## Then we compare them with truth.

score_recovery <- function(scenario_row, truth, fit_grid_obj,
                           criterion = c("AIC", "BIC"),
                           require_pdHess = TRUE) {
  criterion <- match.arg(criterion)
  
  best <- select_best_model(
    fit_grid_obj = fit_grid_obj,
    criterion = criterion,
    require_pdHess = require_pdHess
  )
  
  if (is.null(best)) {
    return(tibble(
      scenario_id = scenario_row$scenario_id,
      sim_rep = scenario_row$sim_rep,
      n_traits = scenario_row$n_traits,
      n_individuals = scenario_row$n_individuals,
      n_repeats = scenario_row$n_repeats,
      d_B_true = scenario_row$d_B_true,
      d_W_true = scenario_row$d_W_true,
      selected_d_B = NA_integer_,
      selected_d_W = NA_integer_,
      recovered_d_B = NA,
      recovered_d_W = NA,
      recovered_both = NA,
      cor_R_B = NA_real_,
      cor_R_W = NA_real_,
      cor_Sigma_B = NA_real_,
      cor_Sigma_W = NA_real_,
      cor_repeatability = NA_real_,
      cor_communality_B = NA_real_,
      cor_communality_W = NA_real_,
      bias_repeatability = NA_real_,
      rmse_repeatability = NA_real_
    ))
  }
  
  fit_obj <- best$selected_fit$fit
  fit_row <- best$selected_row
  
  est <- extract_model_implied_cov_from_fit(
    fit = fit_obj,
    d_B = fit_row$d_B,
    d_W = fit_row$d_W,
    trait_names = truth$trait_names
  )
  
  repeat_hat <- extract_repeatability_hat(est$Sigma_B_hat, est$Sigma_W_hat)
  comm_B_hat <- extract_communality_hat(est$Lambda_B_hat, est$Sigma_B_hat)
  comm_W_hat <- extract_communality_hat(est$Lambda_W_hat, est$Sigma_W_hat)
  
  cmp_R_B <- compare_matrix_lower(est$R_B_hat, truth$R_B)
  cmp_R_W <- compare_matrix_lower(est$R_W_hat, truth$R_W)
  cmp_Sigma_B <- compare_matrix_lower(est$Sigma_B_hat, truth$Sigma_B)
  cmp_Sigma_W <- compare_matrix_lower(est$Sigma_W_hat, truth$Sigma_W)
  cmp_rep <- compare_vector(repeat_hat, truth$repeatability)
  cmp_comm_B <- compare_vector(comm_B_hat, truth$communality_B)
  cmp_comm_W <- compare_vector(comm_W_hat, truth$communality_W)
  
  tibble(
    scenario_id = scenario_row$scenario_id,
    sim_rep = scenario_row$sim_rep,
    n_traits = scenario_row$n_traits,
    n_individuals = scenario_row$n_individuals,
    n_repeats = scenario_row$n_repeats,
    d_B_true = scenario_row$d_B_true,
    d_W_true = scenario_row$d_W_true,
    selected_d_B = fit_row$d_B,
    selected_d_W = fit_row$d_W,
    recovered_d_B = fit_row$d_B == scenario_row$d_B_true,
    recovered_d_W = fit_row$d_W == scenario_row$d_W_true,
    recovered_both = (fit_row$d_B == scenario_row$d_B_true) &
      (fit_row$d_W == scenario_row$d_W_true),
    pdHess = fit_row$pdHess,
    AIC = fit_row$AIC,
    BIC = fit_row$BIC,
    elapsed_sec = fit_row$elapsed_sec,
    cor_R_B = cmp_R_B$cor,
    cor_R_W = cmp_R_W$cor,
    cor_Sigma_B = cmp_Sigma_B$cor,
    cor_Sigma_W = cmp_Sigma_W$cor,
    cor_repeatability = cmp_rep$cor,
    cor_communality_B = cmp_comm_B$cor,
    cor_communality_W = cmp_comm_W$cor,
    bias_repeatability = cmp_rep$bias,
    rmse_repeatability = cmp_rep$rmse
  )
}


## ============================================================
## HELPER FUNCTIONS
## ============================================================
## These are essential

cov2cor_safe <- function(Sigma) {
  if (is.null(Sigma)) return(NULL)
  if (!is.matrix(Sigma)) return(NULL)
  if (nrow(Sigma) != ncol(Sigma)) return(NULL)
  
  sd_vec <- sqrt(diag(Sigma))
  if (any(!is.finite(sd_vec)) || any(sd_vec <= 0)) return(NULL)
  
  Dinv <- diag(1 / sd_vec, nrow = length(sd_vec))
  R <- Dinv %*% Sigma %*% Dinv
  diag(R) <- 1
  R
}

safe_cor <- function(x, y) {
  out <- suppressWarnings(cor(x, y))
  if (!is.finite(out)) NA_real_ else out
}

is_pos_def <- function(M) {
  out <- try(chol(M), silent = TRUE)
  !inherits(out, "try-error")
}

extract_pdHess <- function(fit) {
  tryCatch(
    {
      if (!is.null(fit$sdr) && !is.null(fit$sdr$pdHess)) {
        as.logical(fit$sdr$pdHess)
      } else {
        NA
      }
    },
    error = function(e) NA
  )
}

get_loading_sds <- function(
    d,
    signal = c("weak", "moderate", "strong", "none"),
    level_variance = 0.5,
    profile = c("flat", "moderate", "steep", "none")
) {
  signal <- match.arg(signal)
  profile <- match.arg(profile)
  
  if (d == 0 || signal == "none") return(numeric(0))
  
  target_comm <- switch(
    signal,
    weak = 0.10, # 0.05
    moderate = 0.25, # 0.15
    strong = 0.45, # 0.30
    none = 0
  )
  
  total_shared_var <- level_variance * target_comm
  
  weights <- switch(
    profile,
    flat = rep(1, d),
    moderate = seq(from = d, to = 1, length.out = d),
    steep = exp(seq(from = 0, to = -1.25, length.out = d)),
    none = rep(0, d)
  )
  
  weights <- weights / sum(weights)
  
  ## If loadings are N(0, sd_k^2), expected shared variance per trait
  ## from axis k is approximately sd_k^2.
  sqrt(total_shared_var * weights)
}

communality_from_truth <- function(Lambda, Sigma) {
  if (is.null(Sigma)) return(NULL)
  if (is.null(Lambda) || ncol(Lambda) == 0) return(rep(0, nrow(Sigma)))
  rowSums(Lambda^2) / diag(Sigma)
}

vec_lower_tri <- function(M, diag = FALSE) {
  if (is.null(M)) return(NULL)
  M[lower.tri(M, diag = diag)]
}

compare_matrix_lower <- function(M_hat, M_true) {
  if (is.null(M_hat) || is.null(M_true)) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  x_hat <- vec_lower_tri(M_hat)
  x_true <- vec_lower_tri(M_true)
  keep <- is.finite(x_hat) & is.finite(x_true)
  if (sum(keep) < 2) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  diff <- x_hat[keep] - x_true[keep]
  list(
    cor = safe_cor(x_hat[keep], x_true[keep]),
    bias = mean(diff),
    rmse = sqrt(mean(diff^2))
  )
}

compare_vector <- function(x_hat, x_true) {
  if (is.null(x_hat) || is.null(x_true)) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  keep <- is.finite(x_hat) & is.finite(x_true)
  if (sum(keep) < 2) {
    return(list(cor = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  diff <- x_hat[keep] - x_true[keep]
  list(
    cor = safe_cor(x_hat[keep], x_true[keep]),
    bias = mean(diff),
    rmse = sqrt(mean(diff^2))
  )
}

reorder_matrix_to_traits <- function(M, trait_names) {
  if (is.null(M)) return(NULL)
  if (is.null(rownames(M)) || is.null(colnames(M))) return(M)
  M[trait_names, trait_names, drop = FALSE]
}

reorder_loadings_to_traits <- function(Lambda, trait_names) {
  if (is.null(Lambda)) return(NULL)
  if (ncol(Lambda) == 0) return(Lambda)
  if (is.null(rownames(Lambda))) return(Lambda)
  Lambda[trait_names, , drop = FALSE]
}

normalize_trait_names <- function(x) {
  x <- gsub("^traittrait", "trait", x)
  x
}

collect_matrices_recursive <- function(x, path = character(0)) {
  out <- list()
  if (is.matrix(x)) {
    nm <- paste(path, collapse = "::")
    out[[nm]] <- x
    return(out)
  }
  if (is.list(x)) {
    nms <- names(x)
    if (is.null(nms)) nms <- seq_along(x)
    for (i in seq_along(x)) {
      out <- c(out, collect_matrices_recursive(x[[i]], c(path, nms[i])))
    }
  }
  out
}

extract_fact_load_list <- function(fit) {
  rep_obj <- try(fit$obj$env$report(fit$fit$parfull), silent = TRUE)
  if (inherits(rep_obj, "try-error")) return(NULL)
  if (is.null(rep_obj$fact_load)) return(NULL)
  rep_obj$fact_load
}

extract_rr_loadings_by_group <- function(fit, group_name, trait_names) {
  fact_load <- extract_fact_load_list(fit)
  if (is.null(fact_load)) return(NULL)
  
  mats <- collect_matrices_recursive(fact_load)
  if (length(mats) == 0) return(NULL)
  
  ## exact group matching by path component, so "ID" does not match "obs_ID"
  path_parts <- strsplit(names(mats), "::", fixed = TRUE)
  
  matches_group <- vapply(path_parts, function(x) {
    any(x == group_name)
  }, logical(1))
  
  candidates <- mats[matches_group]
  if (length(candidates) == 0) {
    return(NULL)
  }
  
  score_candidate <- function(M) {
    score <- 0
    rn <- rownames(M)
    if (!is.null(rn)) {
      rn <- normalize_trait_names(rn)
      score <- score + sum(trait_names %in% rn)
    }
    score + 0.01 * nrow(M)
  }
  
  best_idx <- which.max(vapply(candidates, score_candidate, numeric(1)))
  Lambda <- candidates[[best_idx]]
  
  if (!is.null(rownames(Lambda))) {
    rownames(Lambda) <- normalize_trait_names(rownames(Lambda))
  }
  
  if (!is.null(rownames(Lambda)) && all(trait_names %in% rownames(Lambda))) {
    Lambda <- Lambda[trait_names, , drop = FALSE]
  }
  
  Lambda
}

## fallback: if glmmTMB internals do not label rr loadings by group,
## approximate rank-d loadings from the full fitted covariance matrix
approx_rr_loadings_from_sigma <- function(Sigma_hat, d, trait_names) {
  if (is.null(Sigma_hat)) return(NULL)
  if (d == 0) {
    return(matrix(0, nrow = length(trait_names), ncol = 0,
                  dimnames = list(trait_names, NULL)))
  }
  
  ee <- eigen(Sigma_hat, symmetric = TRUE)
  vals <- pmax(ee$values[seq_len(min(d, length(ee$values)))], 0)
  vecs <- ee$vectors[, seq_len(length(vals)), drop = FALSE]
  
  Lambda_hat <- vecs %*% diag(sqrt(vals), nrow = length(vals))
  rownames(Lambda_hat) <- trait_names
  Lambda_hat
}

extract_full_Sigma_from_VarCorr <- function(fit, group_name, trait_names) {
  vc <- try(VarCorr(fit), silent = TRUE)
  if (inherits(vc, "try-error")) return(NULL)
  
  vc <- vc$cond
  if (is.null(vc)) return(NULL)
  
  group_names <- names(vc)
  if (is.null(group_names)) return(NULL)
  
  ## first try exact match
  use_name <- group_names[group_names == group_name]
  
  ## if no exact match, try names ending in the group name
  if (length(use_name) == 0) {
    use_name <- group_names[grepl(paste0("(^|\\.)", group_name, "$"), group_names)]
  }
  
  ## if still nothing, try simple contains as a last resort
  if (length(use_name) == 0) {
    use_name <- group_names[grepl(group_name, group_names, fixed = TRUE)]
  }
  
  if (length(use_name) == 0) {
    return(NULL)
  }
  
  M <- try(as.matrix(vc[[use_name[1]]]), silent = TRUE)
  if (inherits(M, "try-error")) return(NULL)
  
  if (is.null(rownames(M)) || is.null(colnames(M))) return(NULL)
  
  rownames(M) <- normalize_trait_names(rownames(M))
  colnames(M) <- normalize_trait_names(colnames(M))
  
  if (!all(trait_names %in% rownames(M)) || !all(trait_names %in% colnames(M))) {
    return(NULL)
  }
  
  M[trait_names, trait_names, drop = FALSE]
}

recover_uniqueness_from_Sigma_and_Lambda <- function(Sigma_hat, Lambda_hat, trait_names) {
  if (is.null(Sigma_hat)) return(NULL)
  
  if (is.null(Lambda_hat) || ncol(Lambda_hat) == 0) {
    uniq <- diag(Sigma_hat)
  } else {
    shared_hat <- Lambda_hat %*% t(Lambda_hat)
    uniq <- diag(Sigma_hat - shared_hat)
  }
  
  ## guard against tiny negative values from numerical noise
  uniq[!is.finite(uniq)] <- NA_real_
  uniq <- pmax(uniq, 0)
  
  S_mat <- diag(uniq, nrow = length(trait_names))
  rownames(S_mat) <- trait_names
  colnames(S_mat) <- trait_names
  S_mat
}

extract_model_implied_cov_from_fit <- function(fit, d_B, d_W, trait_names) {
  ## ----------------------------------------------------------
  ## First get full fitted covariance from VarCorr
  ## ----------------------------------------------------------
  Sigma_B_full <- extract_full_Sigma_from_VarCorr(fit, "ID", trait_names)
  Sigma_W_full <- extract_full_Sigma_from_VarCorr(fit, "obs_ID", trait_names)
  
  ## ----------------------------------------------------------
  ## Try direct extraction of rr loadings from glmmTMB internals
  ## ----------------------------------------------------------
  Lambda_B_hat <- if (d_B > 0) {
    extract_rr_loadings_by_group(fit, "ID", trait_names)
  } else {
    matrix(0, nrow = length(trait_names), ncol = 0,
           dimnames = list(trait_names, NULL))
  }
  
  Lambda_W_hat <- if (d_W > 0) {
    extract_rr_loadings_by_group(fit, "obs_ID", trait_names)
  } else {
    matrix(0, nrow = length(trait_names), ncol = 0,
           dimnames = list(trait_names, NULL))
  }
  
  Lambda_B_hat <- reorder_loadings_to_traits(Lambda_B_hat, trait_names)
  Lambda_W_hat <- reorder_loadings_to_traits(Lambda_W_hat, trait_names)
  
  ## ----------------------------------------------------------
  ## If direct extraction fails, approximate loadings from Sigma
  ## using truncated eigendecomposition
  ## ----------------------------------------------------------
  if (is.null(Lambda_B_hat) && !is.null(Sigma_B_full)) {
    Lambda_B_hat <- approx_rr_loadings_from_sigma(Sigma_B_full, d_B, trait_names)
  }
  
  if (is.null(Lambda_W_hat) && !is.null(Sigma_W_full)) {
    Lambda_W_hat <- approx_rr_loadings_from_sigma(Sigma_W_full, d_W, trait_names)
  }
  
  ## ----------------------------------------------------------
  ## Recover uniqueness as diagonal remainder
  ## ----------------------------------------------------------
  S_B_hat <- recover_uniqueness_from_Sigma_and_Lambda(
    Sigma_hat = Sigma_B_full,
    Lambda_hat = Lambda_B_hat,
    trait_names = trait_names
  )
  
  S_W_hat <- recover_uniqueness_from_Sigma_and_Lambda(
    Sigma_hat = Sigma_W_full,
    Lambda_hat = Lambda_W_hat,
    trait_names = trait_names
  )
  
  ## ----------------------------------------------------------
  ## Reconstruct model-implied covariance from extracted pieces
  ## ----------------------------------------------------------
  Sigma_B_hat <- NULL
  Sigma_W_hat <- NULL
  
  if (!is.null(S_B_hat) && !is.null(Lambda_B_hat)) {
    Sigma_B_hat <- Lambda_B_hat %*% t(Lambda_B_hat) + S_B_hat
    Sigma_B_hat <- reorder_matrix_to_traits(Sigma_B_hat, trait_names)
  } else if (!is.null(Sigma_B_full)) {
    Sigma_B_hat <- reorder_matrix_to_traits(Sigma_B_full, trait_names)
  }
  
  if (!is.null(S_W_hat) && !is.null(Lambda_W_hat)) {
    Sigma_W_hat <- Lambda_W_hat %*% t(Lambda_W_hat) + S_W_hat
    Sigma_W_hat <- reorder_matrix_to_traits(Sigma_W_hat, trait_names)
  } else if (!is.null(Sigma_W_full)) {
    Sigma_W_hat <- reorder_matrix_to_traits(Sigma_W_full, trait_names)
  }
  
  list(
    Lambda_B_hat = Lambda_B_hat,
    Lambda_W_hat = Lambda_W_hat,
    S_B_hat = S_B_hat,
    S_W_hat = S_W_hat,
    Sigma_B_hat = Sigma_B_hat,
    Sigma_W_hat = Sigma_W_hat,
    R_B_hat = cov2cor_safe(Sigma_B_hat),
    R_W_hat = cov2cor_safe(Sigma_W_hat)
  )
}

extract_repeatability_hat <- function(Sigma_B_hat, Sigma_W_hat) {
  if (is.null(Sigma_B_hat) || is.null(Sigma_W_hat)) return(NULL)
  diag(Sigma_B_hat) / (diag(Sigma_B_hat) + diag(Sigma_W_hat))
}

extract_communality_hat <- function(Lambda_hat, Sigma_hat) {
  if (is.null(Sigma_hat)) return(NULL)
  if (is.null(Lambda_hat) || ncol(Lambda_hat) == 0) return(rep(0, nrow(Sigma_hat)))
  rowSums(Lambda_hat^2) / diag(Sigma_hat)
}


## ============================================================
## TESTING + 7. REPETITION ACROSS SCENARIOS
## ============================================================
## User settings
## ============================================================
selection_criterion   <- "AIC"   # or "BIC"
require_pdHess        <- TRUE
max_rank_to_try       <- 2       # or 3
repeatability_target  <- 0.5


## ============================================================
## 0. DEFINE THE DESIGN GRID
## ============================================================
## We keep the grid simple and explicit.
## You can expand it later.

scenario_grid <- expand.grid(
  n_traits      = c(10),
  n_individuals = c(50, 100),
  n_repeats     = c(3),
  d_B_true      = c(1, 2),
  d_W_true      = c(1, 2),
  signal_B      = c("moderate"),
  signal_W      = c("moderate"),
  profile_B     = c("moderate"),
  profile_W     = c("moderate"),
  sim_rep       = 1:20,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
) %>%
  as_tibble() %>%
  filter(d_B_true <= n_traits,
         d_W_true <= n_traits) %>%
  mutate(
    signal_B  = ifelse(d_B_true == 0, "none", signal_B),
    signal_W  = ifelse(d_W_true == 0, "none", signal_W),
    profile_B = ifelse(d_B_true == 0, "none", profile_B),
    profile_W = ifelse(d_W_true == 0, "none", profile_W),
    scenario_id = row_number()
  )

## ============================================================
## TEST SECTION: SHOW ONE COMPLETE SCENARIO FIRST
## ============================================================
## Before running the full simulation, we run one scenario from
## start to finish so it is obvious how the pieces connect.

one_scenario <- scenario_grid[1, ]

## Step A: generate the true parameters for this scenario
truth_one <- generate_truth(
  n_traits      = one_scenario$n_traits,
  d_B_true      = one_scenario$d_B_true,
  d_W_true      = one_scenario$d_W_true,
  repeatability = repeatability_target,
  signal_B      = one_scenario$signal_B,
  signal_W      = one_scenario$signal_W,
  profile_B     = one_scenario$profile_B,
  profile_W     = one_scenario$profile_W,
  seed          = 1000 + one_scenario$scenario_id
)

## Step B: simulate one dataset from that truth
sim_one <- simulate_dataset(
  truth         = truth_one,
  n_individuals = one_scenario$n_individuals,
  n_repeats     = one_scenario$n_repeats,
  seed          = 1000000 + one_scenario$scenario_id
)

## Step C: fit a small rank grid around the true ranks
fit_grid_one <- fit_candidate_grid(
  dat_long = sim_one$dat_long,
  d_B_true = one_scenario$d_B_true,
  d_W_true = one_scenario$d_W_true,
  max_rank = max_rank_to_try
)

## Step D: choose the best model by AIC or BIC
best_one <- select_best_model(
  fit_grid_obj   = fit_grid_one,
  criterion      = selection_criterion,
  require_pdHess = require_pdHess
)

## Optional diagnostic check on extracted objects
fit_obj <- best_one$selected_fit$fit
est_one <- extract_model_implied_cov_from_fit(
  fit = fit_obj,
  d_B = best_one$selected_row$d_B,
  d_W = best_one$selected_row$d_W,
  trait_names = truth_one$trait_names
)
print(lapply(est_one, function(x) if (is.null(x)) "NULL" else dim(x)))

## Step E: score recovery for that scenario
summary_one <- score_recovery(
  scenario_row   = one_scenario,
  truth          = truth_one,
  fit_grid_obj   = fit_grid_one,
  criterion      = selection_criterion,
  require_pdHess = require_pdHess
)

print(summary_one)

# a few tests
summary_one$cor_R_B
summary_one$cor_R_W
summary_one$cor_Sigma_B

## ============================================================
## FULL SIMULATION LOOP
## ============================================================
## The general loop is just repetition of the same sequence.

all_results <- vector("list", nrow(scenario_grid))

for (i in seq_len(nrow(scenario_grid))) {
  sc <- scenario_grid[i, ]
  
  truth_i <- generate_truth(
    n_traits      = sc$n_traits,
    d_B_true      = sc$d_B_true,
    d_W_true      = sc$d_W_true,
    repeatability = repeatability_target,
    signal_B      = sc$signal_B,
    signal_W      = sc$signal_W,
    profile_B     = sc$profile_B,
    profile_W     = sc$profile_W,
    seed          = 1000 + sc$scenario_id
  )
  
  sim_i <- simulate_dataset(
    truth         = truth_i,
    n_individuals = sc$n_individuals,
    n_repeats     = sc$n_repeats,
    seed          = 1000000 + sc$scenario_id
  )
  
  fit_grid_i <- fit_candidate_grid(
    dat_long = sim_i$dat_long,
    d_B_true = sc$d_B_true,
    d_W_true = sc$d_W_true,
    max_rank = max_rank_to_try
  )
  
  all_results[[i]] <- score_recovery(
    scenario_row   = sc,
    truth          = truth_i,
    fit_grid_obj   = fit_grid_i,
    criterion      = selection_criterion,
    require_pdHess = require_pdHess
  )
  
  message("Finished scenario ", i, " / ", nrow(scenario_grid))
}

results_tbl <- bind_rows(all_results)
# write.csv(results_tbl, "sim2_easy_results.csv", row.names = FALSE)