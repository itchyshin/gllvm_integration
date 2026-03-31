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
## HELPER FUNCTIONS
## ============================================================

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
    weak = 0.05,
    moderate = 0.15,
    strong = 0.30,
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
  sqrt(total_shared_var * weights)
}

communality_from_truth <- function(Lambda, Sigma) {
  if (is.null(Sigma)) return(NULL)
  if (is.null(Lambda) || ncol(Lambda) == 0) return(rep(0, nrow(Sigma)))
  rowSums(Lambda^2) / diag(Sigma)
}

extract_communality_from_Sigma_and_S <- function(Sigma_hat, S_hat) {
  if (is.null(Sigma_hat) || is.null(S_hat)) return(NULL)
  out <- 1 - diag(S_hat) / diag(Sigma_hat)
  out[!is.finite(out)] <- NA_real_
  out
}

extract_communality_from_rr_and_diag <- function(rr_cov, S_diag) {
  if (is.null(rr_cov) || is.null(S_diag)) return(NULL)
  
  common_diag <- diag(rr_cov)
  total_diag  <- diag(rr_cov) + diag(S_diag)
  
  out <- common_diag / total_diag
  out[!is.finite(out)] <- NA_real_
  out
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
  
  path_parts <- strsplit(names(mats), "::", fixed = TRUE)
  
  matches_group <- vapply(path_parts, function(x) {
    any(x == group_name)
  }, logical(1))
  
  candidates <- mats[matches_group]
  if (length(candidates) == 0) return(NULL)
  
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

## ------------------------------------------------------------
## Extract all VarCorr matrices matching a grouping factor
## e.g. for "ID", collect "ID" and "ID.1", but not "obs_ID"
## ------------------------------------------------------------
extract_group_matrices_from_VarCorr <- function(fit, group_name, trait_names) {
  vc <- try(VarCorr(fit), silent = TRUE)
  if (inherits(vc, "try-error")) return(NULL)
  
  vc <- vc$cond
  if (is.null(vc)) return(NULL)
  
  group_names <- names(vc)
  if (is.null(group_names)) return(NULL)
  
  pat <- paste0("^", gsub("([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1", group_name), "(\\.|$)")
  use_names <- group_names[grepl(pat, group_names)]
  
  if (length(use_names) == 0) return(NULL)
  
  mats <- vector("list", length(use_names))
  names(mats) <- use_names
  
  for (i in seq_along(use_names)) {
    M <- try(as.matrix(vc[[use_names[i]]]), silent = TRUE)
    if (inherits(M, "try-error")) next
    if (is.null(rownames(M)) || is.null(colnames(M))) next
    
    rownames(M) <- normalize_trait_names(rownames(M))
    colnames(M) <- normalize_trait_names(colnames(M))
    
    if (!all(trait_names %in% rownames(M)) || !all(trait_names %in% colnames(M))) next
    
    mats[[i]] <- M[trait_names, trait_names, drop = FALSE]
  }
  
  mats <- mats[!vapply(mats, is.null, logical(1))]
  if (length(mats) == 0) return(NULL)
  
  mats
}

extract_rr_cov_from_VarCorr <- function(fit, group_name, trait_names, tol = 1e-10) {
  mats <- extract_group_matrices_from_VarCorr(fit, group_name, trait_names)
  if (is.null(mats)) return(NULL)
  
  rr_mats <- mats[vapply(mats, function(M) {
    offdiag <- M
    diag(offdiag) <- 0
    max(abs(offdiag)) > tol
  }, logical(1))]
  
  if (length(rr_mats) == 0) return(NULL)
  
  out <- rr_mats[[1]]
  if (length(rr_mats) > 1) {
    for (i in 2:length(rr_mats)) out <- out + rr_mats[[i]]
  }
  out
}

extract_diag_S_from_VarCorr <- function(fit, group_name, trait_names, tol = 1e-10) {
  mats <- extract_group_matrices_from_VarCorr(fit, group_name, trait_names)
  if (is.null(mats)) return(NULL)
  
  diag_mats <- mats[vapply(mats, function(M) {
    offdiag <- M
    diag(offdiag) <- 0
    max(abs(offdiag)) < tol
  }, logical(1))]
  
  if (length(diag_mats) == 0) return(NULL)
  
  out <- diag_mats[[1]]
  if (length(diag_mats) > 1) {
    for (i in 2:length(diag_mats)) out <- out + diag_mats[[i]]
  }
  out
}

extract_full_Sigma_from_VarCorr <- function(fit, group_name, trait_names) {
  rr_cov <- extract_rr_cov_from_VarCorr(fit, group_name, trait_names)
  S_diag <- extract_diag_S_from_VarCorr(fit, group_name, trait_names)
  
  if (is.null(rr_cov) && is.null(S_diag)) return(NULL)
  if (is.null(rr_cov)) return(S_diag)
  if (is.null(S_diag)) return(rr_cov)
  
  rr_cov + S_diag
}

## ------------------------------------------------------------
## Optional Lambda recovery from common covariance
## Only for diagnostics. Communality is NOT computed from this.
## ------------------------------------------------------------
recover_lambda_from_common_cov <- function(common_cov, d, trait_names) {
  if (is.null(common_cov)) return(NULL)
  
  p <- nrow(common_cov)
  
  if (d == 0) {
    return(matrix(0, nrow = p, ncol = 0,
                  dimnames = list(trait_names, NULL)))
  }
  
  common_cov <- (common_cov + t(common_cov)) / 2
  
  ee <- eigen(common_cov, symmetric = TRUE)
  vals <- ee$values[seq_len(min(d, length(ee$values)))]
  vals <- pmax(vals, 0)
  
  if (all(vals == 0)) {
    Lambda_hat <- matrix(0, nrow = p, ncol = d)
  } else {
    vecs <- ee$vectors[, seq_len(length(vals)), drop = FALSE]
    Lambda_hat <- vecs %*% diag(sqrt(vals), nrow = length(vals))
    if (ncol(Lambda_hat) < d) {
      Lambda_hat <- cbind(
        Lambda_hat,
        matrix(0, nrow = p, ncol = d - ncol(Lambda_hat))
      )
    }
  }
  
  rownames(Lambda_hat) <- trait_names
  Lambda_hat
}

## ============================================================
## 1. GENERATE TRUTH
## ============================================================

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
  
  var_total <- rep(1, n_traits)
  var_B_target <- repeatability * var_total
  var_W_target <- (1 - repeatability) * var_total
  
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
  
  build_one_level <- function(n_traits, d_true, loading_sds, var_target, trait_names) {
    if (d_true == 0) {
      Lambda <- matrix(0, nrow = n_traits, ncol = 0)
      shared <- rep(0, n_traits)
      uniq   <- pmax(var_target, min_uniqueness)
      Sigma  <- diag(uniq, nrow = n_traits)
    } else {
      Lambda <- matrix(rnorm(n_traits * d_true), nrow = n_traits, ncol = d_true)
      Lambda <- sweep(Lambda, 2, loading_sds, `*`)
      
      shared_raw <- rowSums(Lambda^2)
      
      scale_row <- rep(1, n_traits)
      too_large <- shared_raw > (var_target - min_uniqueness)
      
      if (any(too_large)) {
        scale_row[too_large] <- sqrt((var_target[too_large] - min_uniqueness) / shared_raw[too_large])
        scale_row[!is.finite(scale_row)] <- 1
        Lambda <- Lambda * scale_row
      }
      
      shared <- rowSums(Lambda^2)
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
      REML = FALSE,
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

extract_model_implied_cov_from_fit <- function(fit, d_B, d_W, trait_names) {
  rr_B_hat <- if (d_B > 0) {
    extract_rr_cov_from_VarCorr(fit, "ID", trait_names)
  } else {
    matrix(0, nrow = length(trait_names), ncol = length(trait_names),
           dimnames = list(trait_names, trait_names))
  }
  
  rr_W_hat <- if (d_W > 0) {
    extract_rr_cov_from_VarCorr(fit, "obs_ID", trait_names)
  } else {
    matrix(0, nrow = length(trait_names), ncol = length(trait_names),
           dimnames = list(trait_names, trait_names))
  }
  
  S_B_hat <- extract_diag_S_from_VarCorr(fit, "ID", trait_names)
  S_W_hat <- extract_diag_S_from_VarCorr(fit, "obs_ID", trait_names)
  
  if (is.null(S_B_hat)) {
    S_B_hat <- matrix(0, nrow = length(trait_names), ncol = length(trait_names),
                      dimnames = list(trait_names, trait_names))
  }
  if (is.null(S_W_hat)) {
    S_W_hat <- matrix(0, nrow = length(trait_names), ncol = length(trait_names),
                      dimnames = list(trait_names, trait_names))
  }
  
  Sigma_B_hat <- rr_B_hat + S_B_hat
  Sigma_W_hat <- rr_W_hat + S_W_hat
  
  ## Optional loading recovery for diagnostics only
  Lambda_B_hat <- NULL
  Lambda_W_hat <- NULL
  
  if (d_B > 0 && !is.null(rr_B_hat)) {
    Lambda_B_hat <- recover_lambda_from_common_cov(rr_B_hat, d_B, trait_names)
  }
  if (d_W > 0 && !is.null(rr_W_hat)) {
    Lambda_W_hat <- recover_lambda_from_common_cov(rr_W_hat, d_W, trait_names)
  }
  
  list(
    rr_B_hat = rr_B_hat,
    rr_W_hat = rr_W_hat,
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
      bias_R_B = NA_real_,
      bias_R_W = NA_real_,
      bias_Sigma_B = NA_real_,
      bias_Sigma_W = NA_real_,
      bias_repeatability = NA_real_,
      bias_communality_B = NA_real_,
      bias_communality_W = NA_real_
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
  comm_B_hat <- extract_communality_from_rr_and_diag(est$rr_B_hat, est$S_B_hat)
  comm_W_hat <- extract_communality_from_rr_and_diag(est$rr_W_hat, est$S_W_hat)
  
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
    bias_R_B = cmp_R_B$bias,
    bias_R_W = cmp_R_W$bias,
    bias_Sigma_B = cmp_Sigma_B$bias,
    bias_Sigma_W = cmp_Sigma_W$bias,
    bias_repeatability = cmp_rep$bias,
    bias_communality_B = cmp_comm_B$bias,
    bias_communality_W = cmp_comm_W$bias
  )
}

## ============================================================
## TESTING + 7. REPETITION ACROSS SCENARIOS
## ============================================================

selection_criterion   <- "AIC"
require_pdHess        <- TRUE
max_rank_to_try       <- 2
repeatability_target  <- 0.5

## ============================================================
## 0. DEFINE THE DESIGN GRID
## ============================================================

scenario_grid <- expand.grid(
  n_traits      = c(10),
  n_individuals = c(100, 150),
  n_repeats     = c(5, 10),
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

one_scenario <- scenario_grid[1, ]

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

sim_one <- simulate_dataset(
  truth         = truth_one,
  n_individuals = one_scenario$n_individuals,
  n_repeats     = one_scenario$n_repeats,
  seed          = 1000000 + one_scenario$scenario_id
)

fit_grid_one <- fit_candidate_grid(
  dat_long = sim_one$dat_long,
  d_B_true = one_scenario$d_B_true,
  d_W_true = one_scenario$d_W_true,
  max_rank = max_rank_to_try
)

best_one <- select_best_model(
  fit_grid_obj   = fit_grid_one,
  criterion      = selection_criterion,
  require_pdHess = require_pdHess
)

fit_obj <- best_one$selected_fit$fit
est_one <- extract_model_implied_cov_from_fit(
  fit = fit_obj,
  d_B = best_one$selected_row$d_B,
  d_W = best_one$selected_row$d_W,
  trait_names = truth_one$trait_names
)

print(lapply(est_one, function(x) if (is.null(x)) "NULL" else dim(x)))

## quick communality diagnostic
comm_B_hat_one <- extract_communality_from_rr_and_diag(est_one$rr_B_hat, est_one$S_B_hat)
comm_W_hat_one <- extract_communality_from_rr_and_diag(est_one$rr_W_hat, est_one$S_W_hat)

print(
  cbind(
    trait = truth_one$trait_names,
    truth_B = round(truth_one$communality_B, 4),
    est_B = round(comm_B_hat_one, 4),
    truth_W = round(truth_one$communality_W, 4),
    est_W = round(comm_W_hat_one, 4)
  )
)

summary_one <- score_recovery(
  scenario_row   = one_scenario,
  truth          = truth_one,
  fit_grid_obj   = fit_grid_one,
  criterion      = selection_criterion,
  require_pdHess = require_pdHess
)

print(summary_one)
print(as.data.frame(summary_one))

## ============================================================
## FULL SIMULATION LOOP
## ============================================================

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