## ============================================================
## Recovery simulation for two-level GLLVM
## ------------------------------------------------------------
## Aim:
##   In the region where the model can be fitted, assess recovery of:
##     - true between-individual rank (d_B)
##     - true within-individual rank (d_W)
##     - between-individual covariance / correlation structure
##     - within-individual covariance / correlation structure
##     - repeatability
##     - communality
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
##   This version targets model-parameter recovery.
##   It reconstructs:
##
##      Sigma_B_hat = Lambda_B_hat %*% t(Lambda_B_hat) + S_B_hat
##      Sigma_W_hat = Lambda_W_hat %*% t(Lambda_W_hat) + S_W_hat
##
##   where:
##      - Lambda_*_hat are extracted from the rr() structure
##      - S_*_hat are extracted from the diagonal diag() structure
##
##   This is the correct target for parameter recovery.
##
##   Because glmmTMB internals may evolve across versions, the
##   extraction helpers below are written defensively. If the exact
##   decomposition cannot be reconstructed, the corresponding outputs
##   are returned as NA rather than silently replaced by empirical
##   BLUP covariances.
## ============================================================

rm(list = ls())

## ============================================================
## 1) Packages
## ============================================================
## MASS       : mvrnorm() for simulating multivariate Gaussian data
## data.table : convenient scenario-grid handling
## dplyr      : data manipulation / summaries
## tidyr      : pivot_longer() to build long-format data for glmmTMB
## purrr      : map_* helpers when summarising model grids
## tibble     : clean tabular outputs
## glmmTMB    : fitting reduced-rank mixed models
## parallel   : cluster creation
## pbapply    : progress-bar aware parallel apply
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
## This section contains small utility functions that keep the
## main workflow readable.
##
## Broadly, these helpers do five jobs:
##   (i)   safe matrix algebra / checks
##   (ii)  comparison of estimates against truth
##   (iii) extraction of rr() loadings and diag() uniqueness
##   (iv)  reconstruction of model-implied covariance matrices
##   (v)   optional diagnostic extraction
## ============================================================

## ------------------------------------------------------------
## Safer covariance -> correlation conversion
## ------------------------------------------------------------
## Purpose:
##   Convert a covariance matrix Sigma into a correlation matrix R,
##   but only if Sigma is usable.
##
## Why "safe"?
##   Base cov2cor() will error or behave badly if:
##     - Sigma is NULL
##     - Sigma is not a square matrix
##     - Sigma has non-positive diagonal entries
##     - Sigma contains non-finite values
##
## Logic:
##   If Sigma = D R D, then
##     R = D^{-1} Sigma D^{-1}
##   where D is the diagonal matrix of standard deviations.
##
## Returns:
##   - correlation matrix if possible
##   - NULL otherwise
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

## ------------------------------------------------------------
## Safe correlation helper
## ------------------------------------------------------------
## Purpose:
##   Compute correlation between two vectors without throwing
##   warnings/errors into the main workflow.
##
## Returns:
##   - ordinary correlation if finite
##   - NA if undefined (e.g. constant vector, too few usable values)
safe_cor <- function(x, y) {
  out <- suppressWarnings(cor(x, y))
  if (!is.finite(out)) NA_real_ else out
}

## ------------------------------------------------------------
## Positive-definiteness check
## ------------------------------------------------------------
## Purpose:
##   Check whether a matrix is positive definite.
##
## Why this matters:
##   The simulated covariance matrices Sigma_B and Sigma_W must be
##   valid covariance matrices. A Cholesky decomposition exists
##   only if the matrix is positive definite.
##
## Returns:
##   TRUE  if chol() works
##   FALSE otherwise
is_pos_def <- function(M) {
  out <- try(chol(M), silent = TRUE)
  !inherits(out, "try-error")
}

## ------------------------------------------------------------
## Check that a matrix is square and finite
## ------------------------------------------------------------
## Purpose:
##   Simple structural check used throughout extraction code.
##
## Returns:
##   TRUE only if:
##     - object is a matrix
##     - square
##     - every entry is finite
is_finite_square_matrix <- function(M) {
  is.matrix(M) &&
    nrow(M) == ncol(M) &&
    all(is.finite(M))
}

## ------------------------------------------------------------
## Extract pdHess from glmmTMB fits
## ------------------------------------------------------------
## Purpose:
##   Retrieve the "positive-definite Hessian" indicator from the
##   fitted model object.
##
## Why it matters:
##   pdHess = TRUE is a useful convergence / regularity check.
##   If FALSE, the fit may not be trustworthy even if the optimiser
##   returned a solution.
##
## Returns:
##   TRUE / FALSE / NA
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
##
## Logic:
##   target average communality = target_comm
##   total expected shared variance per trait at the level is
##   approximately:
##       total_shared_var = level_variance * target_comm
##   This shared variance is then distributed across d axes using
##   weights determined by the profile.
## ------------------------------------------------------------
## This function is central to truth generation.
##
## Interpretation:
##   Suppose you want the between-individual level to have:
##     - a given total variance budget (e.g. repeatability = 0.5)
##     - a chosen amount of shared variance ("signal")
##     - a chosen shape over latent axes ("profile")
##
## Then this helper returns the latent-axis standard deviations
## used to scale the random loadings.
##
## Example:
##   d = 3, signal = "strong", profile = "steep"
##   -> first latent axis gets most of the shared variance,
##      later axes get less.
##
## If d = 0:
##   there is no latent shared structure at that level,
##   so return numeric(0).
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
  
  sqrt(total_shared_var * weights)
}

## ------------------------------------------------------------
## Extract lower triangle of a square matrix
## ------------------------------------------------------------
## Purpose:
##   Turn the unique off-diagonal elements of a symmetric matrix
##   into a vector for comparison.
##
## Why useful?
##   When comparing two covariance or correlation matrices, the
##   lower triangle contains all unique pairwise relationships.
##
## diag = FALSE:
##   compare only off-diagonal associations
##
## diag = TRUE:
##   include diagonal as well
vec_lower_tri <- function(M, diag = FALSE) {
  M[lower.tri(M, diag = diag)]
}

## ------------------------------------------------------------
## Safe covariance
## ------------------------------------------------------------
## Purpose:
##   Compute covariance matrix of columns of X robustly.
##
## Cases handled:
##   - vector input -> converted to 1-column matrix
##   - too few rows  -> returns NA matrix of correct dimension
##   - covariance failure -> returns NA matrix
##
## Used mainly for the optional empirical BLUP-based diagnostic,
## not for the main recovery target.
safe_cov <- function(X) {
  X <- as.matrix(X)
  
  if (is.null(dim(X))) {
    X <- matrix(X, ncol = 1)
  }
  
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
## Purpose:
##   Summarise how close an estimated matrix is to the true matrix.
##
## Comparison is based on the vector of unique off-diagonal entries.
##
## Returns:
##   cor  = correlation between estimated and true pairwise entries
##   bias = average signed error
##   rmse = root mean squared error
##
## Why lower triangle only?
##   Covariance/correlation matrices are symmetric, so using the
##   full matrix would double-count each pair.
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
    cor = safe_cor(x, y),
    bias = mean(x - y),
    rmse = sqrt(mean((x - y)^2))
  )
}

## ------------------------------------------------------------
## Compare vectors
## ------------------------------------------------------------
## Purpose:
##   Same idea as compare_matrix_lower(), but for trait-level
##   summaries such as repeatability or communality.
##
## Returns:
##   correlation, bias, rmse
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
    cor = safe_cor(x_hat, x_true),
    bias = mean(x_hat - x_true),
    rmse = sqrt(mean((x_hat - x_true)^2))
  )
}

## ------------------------------------------------------------
## Utilities for matrix matching
## ------------------------------------------------------------
## These small helpers are used during extraction from fitted
## glmmTMB objects. Because internal object structure may vary,
## the code tries to identify the right matrices by structure and
## then reorder them to the intended trait order.

## Check whether a matrix is effectively diagonal.
is_diagonal_matrix <- function(M, tol = 1e-10) {
  if (!is.matrix(M)) return(FALSE)
  if (nrow(M) != ncol(M)) return(FALSE)
  all(abs(M[row(M) != col(M)]) < tol)
}

## Reorder a square matrix so rows/columns follow trait_names.
## This prevents accidental mismatch between fitted order and
## truth order.
reorder_matrix_to_traits <- function(M, trait_names) {
  if (is.null(M)) return(NULL)
  if (!is.matrix(M)) return(NULL)
  if (nrow(M) != ncol(M)) return(NULL)
  
  rn <- rownames(M)
  cn <- colnames(M)
  
  if (!is.null(rn) && !is.null(cn) &&
      all(trait_names %in% rn) && all(trait_names %in% cn)) {
    M <- M[trait_names, trait_names, drop = FALSE]
  }
  
  M
}

## Reorder rows of loading matrix to trait order.
## Loadings are traits x latent axes, so only row order matters.
reorder_loadings_to_traits <- function(Lambda, trait_names) {
  if (is.null(Lambda)) return(NULL)
  if (!is.matrix(Lambda)) return(NULL)
  
  rn <- rownames(Lambda)
  
  if (!is.null(rn) && all(trait_names %in% rn)) {
    Lambda <- Lambda[trait_names, , drop = FALSE]
  } else {
    if (nrow(Lambda) == length(trait_names)) {
      rownames(Lambda) <- trait_names
    }
  }
  
  Lambda
}

## ------------------------------------------------------------
## Recursively collect matrices from an object
## ------------------------------------------------------------
## Purpose:
##   Traverse a nested list-like object and return all matrices
##   found anywhere inside it.
##
## Why this is needed:
##   VarCorr(fit) can contain nested structures whose exact layout
##   may vary between versions / model types. Rather than assuming
##   a single path, we recursively inspect everything and then
##   select the matrix that looks like the diagonal uniqueness S.
collect_matrices_recursive <- function(x, path = character(0)) {
  out <- list()
  
  if (is.matrix(x)) {
    out[[paste(path, collapse = "/")]] <- x
    return(out)
  }
  
  if (is.list(x)) {
    nms <- names(x)
    if (is.null(nms)) nms <- seq_along(x)
    for (i in seq_along(x)) {
      out <- c(
        out,
        collect_matrices_recursive(x[[i]], path = c(path, nms[i]))
      )
    }
  }
  
  out
}

## ------------------------------------------------------------
## Extract loadings from rr() terms
##
## Official glmmTMB route:
##   fit$obj$env$report(fit$fit$parfull)$fact_load
##
## We map rr terms by the order in which they appear in the formula:
##   1) ID rr term    if d_B > 0
##   2) obs_ID rr term if d_W > 0
## ------------------------------------------------------------
## This is one of the most important extraction steps.
##
## The fitted model contains factor loadings for each rr() term.
## In your formula, there can be up to two such terms:
##   - one for between-individual structure (group = ID)
##   - one for within-individual structure (group = obs_ID)
##
## We recover the full list of factor-loading matrices, then map
## the first one to B-level and the second one to W-level,
## following the order in the model formula.
extract_fact_load_list <- function(fit) {
  rep_obj <- try(fit$obj$env$report(fit$fit$parfull), silent = TRUE)
  if (inherits(rep_obj, "try-error") || is.null(rep_obj)) return(NULL)
  
  fact_load <- rep_obj$fact_load
  if (is.null(fact_load)) return(NULL)
  
  if (is.matrix(fact_load)) {
    fact_load <- list(fact_load)
  }
  
  fact_load
}

extract_rr_loadings_by_group <- function(
    fit,
    d_B,
    d_W,
    trait_names
) {
  fact_load <- extract_fact_load_list(fit)
  
  Lambda_B_hat <- NULL
  Lambda_W_hat <- NULL
  
  if (is.null(fact_load)) {
    return(list(
      Lambda_B_hat = NULL,
      Lambda_W_hat = NULL
    ))
  }
  
  rr_counter <- 0
  
  if (d_B > 0) {
    rr_counter <- rr_counter + 1
    if (length(fact_load) >= rr_counter) {
      Lambda_B_hat <- as.matrix(fact_load[[rr_counter]])
      Lambda_B_hat <- reorder_loadings_to_traits(Lambda_B_hat, trait_names)
    }
  } else {
    ## If the selected model has d_B = 0, there is no reduced-rank
    ## shared component at the between-individual level.
    ## We represent that with a zero-column loading matrix.
    Lambda_B_hat <- matrix(0, nrow = length(trait_names), ncol = 0)
    rownames(Lambda_B_hat) <- trait_names
  }
  
  if (d_W > 0) {
    rr_counter <- rr_counter + 1
    if (length(fact_load) >= rr_counter) {
      Lambda_W_hat <- as.matrix(fact_load[[rr_counter]])
      Lambda_W_hat <- reorder_loadings_to_traits(Lambda_W_hat, trait_names)
    }
  } else {
    ## Same convention for d_W = 0.
    Lambda_W_hat <- matrix(0, nrow = length(trait_names), ncol = 0)
    rownames(Lambda_W_hat) <- trait_names
  }
  
  list(
    Lambda_B_hat = Lambda_B_hat,
    Lambda_W_hat = Lambda_W_hat
  )
}

## ------------------------------------------------------------
## Extract diagonal uniqueness matrix for one grouping factor
##
## Strategy:
##   - inspect VarCorr(fit)$cond[[group_name]]
##   - recursively collect matrix-valued entries
##   - among square matrices of size n_traits, choose a diagonal one
## ------------------------------------------------------------
## Interpretation:
##   The rr() part captures shared covariance.
##   The diag() part captures trait-specific leftover variance
##   (often called uniqueness in factor-analytic language).
##
##   This function tries to recover that diagonal matrix S for a
##   chosen grouping factor:
##     - "ID"     for between-individual uniqueness S_B
##     - "obs_ID" for within-individual uniqueness S_W
extract_diag_S_from_VarCorr <- function(
    fit,
    group_name,
    trait_names
) {
  vc <- try(VarCorr(fit), silent = TRUE)
  if (inherits(vc, "try-error") || is.null(vc)) return(NULL)
  
  cond_part <- vc$cond
  if (is.null(cond_part)) return(NULL)
  if (is.null(cond_part[[group_name]])) return(NULL)
  
  mats <- collect_matrices_recursive(cond_part[[group_name]])
  
  if (length(mats) == 0) return(NULL)
  
  n_traits <- length(trait_names)
  
  mats <- mats[vapply(
    mats,
    function(M) is.matrix(M) && nrow(M) == n_traits && ncol(M) == n_traits,
    logical(1)
  )]
  
  if (length(mats) == 0) return(NULL)
  
  ## Prefer diagonal matrices whose dimnames match trait names
  diag_candidates <- mats[vapply(mats, is_diagonal_matrix, logical(1))]
  
  if (length(diag_candidates) == 0) return(NULL)
  
  score_candidate <- function(M) {
    score <- 0
    rn <- rownames(M)
    cn <- colnames(M)
    if (!is.null(rn) && all(trait_names %in% rn)) score <- score + 1
    if (!is.null(cn) && all(trait_names %in% cn)) score <- score + 1
    score
  }
  
  scores <- vapply(diag_candidates, score_candidate, numeric(1))
  S_hat <- diag_candidates[[which.max(scores)]]
  S_hat <- reorder_matrix_to_traits(S_hat, trait_names)
  
  ## If no dimnames are available but dimensions match, assign trait names
  if (is.null(rownames(S_hat)) && nrow(S_hat) == n_traits) {
    rownames(S_hat) <- trait_names
  }
  if (is.null(colnames(S_hat)) && ncol(S_hat) == n_traits) {
    colnames(S_hat) <- trait_names
  }
  
  S_hat
}

## ------------------------------------------------------------
## Reconstruct model-implied covariance matrices
## ------------------------------------------------------------
## This is the key reconstruction step used for recovery.
##
## Factor-analytic decomposition:
##   Sigma = Lambda Lambda' + S
##
## so at each level we try to recover:
##   - Lambda from rr()
##   - S from diag()
## and then rebuild Sigma_hat.
##
## Outputs include:
##   - loadings
##   - uniqueness matrices
##   - covariance matrices
##   - corresponding correlation matrices
extract_model_implied_cov_from_fit <- function(
    fit,
    d_B,
    d_W,
    trait_names
) {
  load_obj <- extract_rr_loadings_by_group(
    fit = fit,
    d_B = d_B,
    d_W = d_W,
    trait_names = trait_names
  )
  
  Lambda_B_hat <- load_obj$Lambda_B_hat
  Lambda_W_hat <- load_obj$Lambda_W_hat
  
  S_B_hat <- extract_diag_S_from_VarCorr(
    fit = fit,
    group_name = "ID",
    trait_names = trait_names
  )
  
  S_W_hat <- extract_diag_S_from_VarCorr(
    fit = fit,
    group_name = "obs_ID",
    trait_names = trait_names
  )
  
  ## If d = 0, we still need a zero-column Lambda
  if (is.null(Lambda_B_hat) && d_B == 0) {
    Lambda_B_hat <- matrix(0, nrow = length(trait_names), ncol = 0)
    rownames(Lambda_B_hat) <- trait_names
  }
  
  if (is.null(Lambda_W_hat) && d_W == 0) {
    Lambda_W_hat <- matrix(0, nrow = length(trait_names), ncol = 0)
    rownames(Lambda_W_hat) <- trait_names
  }
  
  ## For diagonal-only models, S should contain the whole covariance
  if (d_B == 0 && is.null(S_B_hat)) {
    S_B_hat <- NULL
  }
  if (d_W == 0 && is.null(S_W_hat)) {
    S_W_hat <- NULL
  }
  
  Sigma_B_hat <- NULL
  Sigma_W_hat <- NULL
  
  if (!is.null(Lambda_B_hat) && !is.null(S_B_hat)) {
    Sigma_B_hat <- Lambda_B_hat %*% t(Lambda_B_hat) + S_B_hat
  } else if (d_B == 0 && !is.null(S_B_hat)) {
    Sigma_B_hat <- S_B_hat
  }
  
  if (!is.null(Lambda_W_hat) && !is.null(S_W_hat)) {
    Sigma_W_hat <- Lambda_W_hat %*% t(Lambda_W_hat) + S_W_hat
  } else if (d_W == 0 && !is.null(S_W_hat)) {
    Sigma_W_hat <- S_W_hat
  }
  
  ## Final structural checks: if reconstruction yielded something
  ## malformed, discard it and return NULL for that component.
  if (!is.null(Sigma_B_hat) && !is_finite_square_matrix(Sigma_B_hat)) {
    Sigma_B_hat <- NULL
  }
  if (!is.null(Sigma_W_hat) && !is_finite_square_matrix(Sigma_W_hat)) {
    Sigma_W_hat <- NULL
  }
  
  R_B_hat <- cov2cor_safe(Sigma_B_hat)
  R_W_hat <- cov2cor_safe(Sigma_W_hat)
  
  list(
    Lambda_B_hat = Lambda_B_hat,
    Lambda_W_hat = Lambda_W_hat,
    S_B_hat = S_B_hat,
    S_W_hat = S_W_hat,
    Sigma_B_hat = Sigma_B_hat,
    Sigma_W_hat = Sigma_W_hat,
    R_B_hat = R_B_hat,
    R_W_hat = R_W_hat
  )
}

## ------------------------------------------------------------
## Exact repeatability from reconstructed covariance matrices
## ------------------------------------------------------------
## Trait-specific repeatability here is:
##
##   R_t = Var_B(t) / [Var_B(t) + Var_W(t)]
##
## where Var_B(t) and Var_W(t) are the diagonal entries of the
## reconstructed covariance matrices.
##
## This is "exact" relative to the reconstructed model-implied
## covariance decomposition, not an approximation from BLUPs.
extract_repeatability_hat <- function(Sigma_B_hat, Sigma_W_hat) {
  if (is.null(Sigma_B_hat) || is.null(Sigma_W_hat)) return(NULL)
  if (!all(dim(Sigma_B_hat) == dim(Sigma_W_hat))) return(NULL)
  
  vb <- diag(Sigma_B_hat)
  vw <- diag(Sigma_W_hat)
  denom <- vb + vw
  
  out <- vb / denom
  out[!is.finite(out)] <- NA_real_
  out
}

## ------------------------------------------------------------
## Exact communality from Lambda and Sigma
## ------------------------------------------------------------
## Trait-specific communality is the proportion of a trait's total
## variance explained by the shared latent structure:
##
##   communality_t = shared_var_t / total_var_t
##
## with:
##   shared_var_t = sum_k lambda_{tk}^2
##
## If ncol(Lambda_hat) == 0:
##   there is no shared latent structure, so communality is 0.
extract_communality_hat <- function(Lambda_hat, Sigma_hat) {
  if (is.null(Lambda_hat) || is.null(Sigma_hat)) return(NULL)
  if (!is.matrix(Lambda_hat) || !is.matrix(Sigma_hat)) return(NULL)
  if (nrow(Lambda_hat) != nrow(Sigma_hat)) return(NULL)
  if (nrow(Sigma_hat) != ncol(Sigma_hat)) return(NULL)
  if (any(diag(Sigma_hat) <= 0)) return(NULL)
  
  if (ncol(Lambda_hat) == 0) {
    return(rep(0, nrow(Sigma_hat)))
  }
  
  shared <- rowSums(Lambda_hat^2)
  out <- shared / diag(Sigma_hat)
  out[!is.finite(out)] <- NA_real_
  out
}

## ------------------------------------------------------------
## Optional diagnostic:
## empirical covariance of fitted group-specific coefficients
## Not used as the main recovery target anymore.
## ------------------------------------------------------------
## These helpers are retained only as diagnostics.
##
## Idea:
##   coef(fit)$cond[[group_name]] gives empirical fitted
##   group-level coefficients. Taking their covariance gives an
##   empirical covariance among fitted effects.
##
## But:
##   this is NOT the model-implied covariance decomposition we want
##   for parameter recovery, so this route is not used as the main
##   target anymore.
coef_group_to_trait_matrix <- function(fit, group_name, trait_prefix = "trait") {
  cf <- try(coef(fit)$cond[[group_name]], silent = TRUE)
  if (inherits(cf, "try-error") || is.null(cf)) return(NULL)
  
  X <- as.data.frame(cf)
  keep <- grepl(paste0("^", trait_prefix), colnames(X))
  if (!any(keep)) return(NULL)
  
  X <- as.matrix(X[, keep, drop = FALSE])
  
  trait_names <- colnames(X)
  trait_num <- suppressWarnings(as.numeric(sub(trait_prefix, "", trait_names)))
  if (all(is.finite(trait_num))) {
    X <- X[, order(trait_num), drop = FALSE]
  }
  
  X
}

extract_empirical_cov_from_fit <- function(fit) {
  RE_ID  <- coef_group_to_trait_matrix(fit, "ID")
  RE_obs <- coef_group_to_trait_matrix(fit, "obs_ID")
  
  Sigma_B_hat <- if (!is.null(RE_ID)) safe_cov(RE_ID) else NULL
  Sigma_W_hat <- if (!is.null(RE_obs)) safe_cov(RE_obs) else NULL
  
  if (!is.null(Sigma_B_hat) && !is_finite_square_matrix(Sigma_B_hat)) {
    Sigma_B_hat <- NULL
  }
  if (!is.null(Sigma_W_hat) && !is_finite_square_matrix(Sigma_W_hat)) {
    Sigma_W_hat <- NULL
  }
  
  list(
    RE_ID = RE_ID,
    RE_obs = RE_obs,
    Sigma_B_hat_empirical = Sigma_B_hat,
    Sigma_W_hat_empirical = Sigma_W_hat
  )
}

## ============================================================
## 3) Scenario grid for recovery
## ============================================================
## This function creates the full factorial grid of simulation
## scenarios.
##
## A "scenario" is one combination of:
##   - number of traits
##   - number of individuals
##   - number of repeats
##   - true between rank d_B_true
##   - true within rank  d_W_true
##   - signal strength at each level
##   - profile shape at each level
##   - simulation replicate number
##
## After expanding all combinations, it:
##   - removes impossible cases (rank > n_traits)
##   - replaces signal/profile with "none" whenever d = 0
##   - assigns a unique scenario_id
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
    filter(
      d_B_true <= n_traits,
      d_W_true <= n_traits
    ) %>%
    mutate(
      signal_B  = ifelse(d_B_true == 0, "none", signal_B),
      signal_W  = ifelse(d_W_true == 0, "none", signal_W),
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
## This section builds the true generative parameters for one
## scenario.
##
## Core idea:
##   Total trait variance is fixed at 1 for every trait.
##   That total is partitioned into:
##     - between-individual variance (targeted by repeatability)
##     - within-individual variance (1 - repeatability)
##
## Then, at each level:
##   Sigma = Lambda Lambda' + S
##
## where:
##   - Lambda produces shared covariance
##   - S is diagonal uniqueness
##
## The "signal" and "profile" settings control how much shared
## variance exists and how it is distributed across latent axes.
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
  
  signal_B  <- match.arg(signal_B)
  signal_W  <- match.arg(signal_W)
  profile_B <- match.arg(profile_B)
  profile_W <- match.arg(profile_W)
  
  stopifnot(repeatability > 0, repeatability < 1)
  
  ## Trait means are zero throughout this simulation.
  mu <- rep(0, n_traits)
  
  ## Each trait has total variance 1 by construction.
  var_total <- rep(1, n_traits)
  
  ## Partition total variance into between and within components.
  varB_target <- repeatability * var_total
  varW_target <- (1 - repeatability) * var_total
  
  ## Determine latent-axis SDs from the requested signal/profile.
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
  
  ## Build between-level loading matrix.
  if (d_B_true == 0) {
    Lambda_B <- matrix(0, nrow = n_traits, ncol = 0)
    shared_var_B <- rep(0, n_traits)
  } else {
    ## Start with standard normal random loadings.
    Lambda_B <- matrix(
      rnorm(n_traits * d_B_true, mean = 0, sd = 1),
      nrow = n_traits, ncol = d_B_true
    )
    ## Scale each latent axis to achieve the desired variance profile.
    Lambda_B <- sweep(Lambda_B, 2, loading_sds_B, `*`)
    shared_var_B <- rowSums(Lambda_B^2)
  }
  
  ## Build within-level loading matrix.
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
  
  ## Trait-specific uniqueness = target variance budget minus
  ## shared variance. pmax(..., 0.05) ensures strictly positive
  ## diagonal variance, helping keep Sigma positive definite.
  uniq_var_B <- pmax(varB_target - shared_var_B, 0.05)
  uniq_var_W <- pmax(varW_target - shared_var_W, 0.05)
  
  S_B <- diag(uniq_var_B, nrow = n_traits)
  S_W <- diag(uniq_var_W, nrow = n_traits)
  
  ## Full true covariance matrices.
  Sigma_B <- Lambda_B %*% t(Lambda_B) + S_B
  Sigma_W <- Lambda_W %*% t(Lambda_W) + S_W
  
  ## Guard against invalid covariance construction.
  if (!is_pos_def(Sigma_B)) stop("Sigma_B is not positive definite.")
  if (!is_pos_def(Sigma_W)) stop("Sigma_W is not positive definite.")
  
  trait_names <- paste0("trait", seq_len(n_traits))
  rownames(Lambda_B) <- trait_names
  rownames(Lambda_W) <- trait_names
  rownames(S_B) <- colnames(S_B) <- trait_names
  rownames(S_W) <- colnames(S_W) <- trait_names
  rownames(Sigma_B) <- colnames(Sigma_B) <- trait_names
  rownames(Sigma_W) <- colnames(Sigma_W) <- trait_names
  
  list(
    n_traits = n_traits,
    d_B_true = d_B_true,
    d_W_true = d_W_true,
    signal_B = if (d_B_true == 0) "none" else signal_B,
    signal_W = if (d_W_true == 0) "none" else signal_W,
    profile_B = if (d_B_true == 0) "none" else profile_B,
    profile_W = if (d_W_true == 0) "none" else profile_W,
    trait_names = trait_names,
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

## This helper computes "true" derived quantities from the truth
## object, namely:
##   - repeatability
##   - communality at B and W levels
##   - covariance and correlation matrices
##
## These are the targets against which fitted-model reconstructions
## will be compared.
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
## This function generates observed data from the true covariance
## structure.
##
## Hierarchy:
##   For each individual i:
##     U_i ~ MVN(0, Sigma_B)        between-individual effect
##
##   For each observation ij:
##     E_ij ~ MVN(0, Sigma_W)       within-individual deviation
##
##   Observed trait vector:
##     Y_ij = mu + U_i + E_ij
##
## Output:
##   - wide data  : one row per observation, one column per trait
##   - long data  : one row per trait-observation, for glmmTMB
##   - latent components U, E, and Y matrices for reference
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
  
  ## Between-individual multivariate random effects:
  ## one row per individual, one column per trait.
  U <- MASS::mvrnorm(
    n = N,
    mu = rep(0, Tt),
    Sigma = scenario_truth$Sigma_B
  )
  colnames(U) <- scenario_truth$trait_names
  
  ## Within-individual deviations:
  ## one row per observation (individual x repeat).
  n_obs <- N * J
  E <- MASS::mvrnorm(
    n = n_obs,
    mu = rep(0, Tt),
    Sigma = scenario_truth$Sigma_W
  )
  colnames(E) <- scenario_truth$trait_names
  
  id_vec     <- rep(seq_len(N), each = J)
  repeat_vec <- rep(seq_len(J), times = N)
  obs_id_vec <- seq_len(n_obs)
  
  ## Expand each individual's between-effect across its repeated
  ## observations, then add within-observation deviations.
  U_expanded <- U[id_vec, , drop = FALSE]
  Y <- sweep(U_expanded + E, 2, scenario_truth$mu, `+`)
  colnames(Y) <- scenario_truth$trait_names
  
  dat_wide <- data.frame(
    ID      = factor(id_vec),
    repeats = repeat_vec,
    obs_ID  = factor(obs_id_vec),
    Y,
    check.names = FALSE
  )
  
  ## glmmTMB needs long format:
  ##   columns: ID, obs_ID, trait, value
  dat_long <- dat_wide %>%
    pivot_longer(
      cols = starts_with("trait"),
      names_to = "trait",
      values_to = "value"
    ) %>%
    mutate(
      trait  = factor(trait, levels = scenario_truth$trait_names),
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
## 6) Candidate fitting grid
## ============================================================
## This section defines:
##   - how each model formula is built
##   - how one candidate model is fitted
##   - how the candidate rank grid is generated
##   - how the best candidate is selected
##
## Key modelling idea:
##   The fixed part is always:
##     value ~ 0 + trait
##
##   meaning trait-specific intercepts only.
##
##   The random part has two levels:
##     - ID     : between-individual covariance
##     - obs_ID : within-individual covariance
##
##   At each level:
##     d = 0 -> diagonal-only covariance
##     d > 0 -> rr() + diag()
##
##   so rr() captures shared covariance and diag() captures
##   trait-specific uniqueness.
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

## Fit one candidate model and store key fit diagnostics.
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

## Candidate rank grid:
##   By default, search a small neighbourhood around the truth
##   (true rank - 1, true rank, true rank + 1), truncated to
##   [0, max_rank].
##
## This makes the simulation cheaper while still testing whether
## the selection criterion can recover the true ranks.
make_candidate_grid <- function(
    d_B_true,
    d_W_true,
    max_rank = 3
) {
  d_B_candidates <- sort(unique(
    pmax(0, pmin(max_rank, c(d_B_true - 1, d_B_true, d_B_true + 1)))
  ))
  
  d_W_candidates <- sort(unique(
    pmax(0, pmin(max_rank, c(d_W_true - 1, d_W_true, d_W_true + 1)))
  ))
  
  expand.grid(
    d_B = d_B_candidates,
    d_W = d_W_candidates,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
}

## Fit the whole small rank grid and summarise candidate results.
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

## Choose the best model from the candidate grid.
##
## Steps:
##   1. keep successful fits
##   2. optionally restrict to pdHess = TRUE
##   3. rank by AIC or BIC
##   4. return both the selected summary row and the actual fit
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
## 7) Run one recovery scenario
## ============================================================
## This wraps together:
##   - truth generation
##   - data simulation
##   - fitting the candidate rank grid
##
## It returns all of these pieces, so later code can summarise
## performance however desired.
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
## 8) Summarise one recovery result
## ============================================================
## This function is the main "scoring" step.
##
## Given one scenario result:
##   - select best candidate model
##   - reconstruct model-implied covariance matrices
##   - compute recovered repeatability and communality
##   - compare estimates with truth
##   - return one tidy row of summary metrics
##
## If no acceptable model is available:
##   return a row full of NAs / FALSE flags.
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
      rmse_communality_W = NA_real_,
      extracted_Lambda_B = FALSE,
      extracted_Lambda_W = FALSE,
      extracted_S_B = FALSE,
      extracted_S_W = FALSE
    ))
  }
  
  fit_obj <- best$selected_fit$fit
  fit_sum <- best$selected_row
  trait_names <- truth$trait_names
  
  ## Recover model-implied decomposed covariance pieces.
  est <- extract_model_implied_cov_from_fit(
    fit = fit_obj,
    d_B = fit_sum$d_B,
    d_W = fit_sum$d_W,
    trait_names = trait_names
  )
  
  ## Derived trait-level summaries from reconstructed covariance.
  repeat_hat <- extract_repeatability_hat(
    Sigma_B_hat = est$Sigma_B_hat,
    Sigma_W_hat = est$Sigma_W_hat
  )
  
  comm_B_hat <- extract_communality_hat(
    Lambda_hat = est$Lambda_B_hat,
    Sigma_hat = est$Sigma_B_hat
  )
  
  comm_W_hat <- extract_communality_hat(
    Lambda_hat = est$Lambda_W_hat,
    Sigma_hat = est$Sigma_W_hat
  )
  
  ## Matrix-level comparisons.
  cmp_R_B <- compare_matrix_lower(est$R_B_hat, truth$R_B)
  cmp_R_W <- compare_matrix_lower(est$R_W_hat, truth$R_W)
  
  cmp_Sigma_B <- compare_matrix_lower(est$Sigma_B_hat, truth$Sigma_B)
  cmp_Sigma_W <- compare_matrix_lower(est$Sigma_W_hat, truth$Sigma_W)
  
  ## Trait-level comparisons.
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
    recovered_both = (fit_sum$d_B == sc$d_B_true) &
      (fit_sum$d_W == sc$d_W_true),
    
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
    rmse_communality_W = cmp_comm_W$rmse,
    
    extracted_Lambda_B = !is.null(est$Lambda_B_hat),
    extracted_Lambda_W = !is.null(est$Lambda_W_hat),
    extracted_S_B = !is.null(est$S_B_hat),
    extracted_S_W = !is.null(est$S_W_hat)
  )
}

## ============================================================
## 9) Run the recovery grid in parallel
## ============================================================
## This is the high-level batch runner.
##
## Workflow:
##   - create a cluster
##   - load needed packages on each worker
##   - export all user-defined helper functions
##   - split scenario table into a list of one-row scenarios
##   - for each scenario:
##       * generate truth
##       * simulate data
##       * fit rank grid
##       * summarise recovery
##   - bind all summaries together
##
## It is written "safe":
##   if a worker errors, that scenario gets an NA/failed row
##   rather than killing the whole simulation.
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
      "safe_cor",
      "is_pos_def",
      "is_finite_square_matrix",
      "extract_pdHess",
      "get_loading_sds",
      "vec_lower_tri",
      "safe_cov",
      "compare_matrix_lower",
      "compare_vector",
      "is_diagonal_matrix",
      "reorder_matrix_to_traits",
      "reorder_loadings_to_traits",
      "collect_matrices_recursive",
      "extract_fact_load_list",
      "extract_rr_loadings_by_group",
      "extract_diag_S_from_VarCorr",
      "extract_model_implied_cov_from_fit",
      "extract_repeatability_hat",
      "extract_communality_hat",
      "coef_group_to_trait_matrix",
      "extract_empirical_cov_from_fit",
      "make_scenario_truth_recovery",
      "compute_true_indices",
      "simulate_twolevel_gllvm_data",
      "make_glmmTMB_formula",
      "fit_one_glmmTMB",
      "make_candidate_grid",
      "fit_rank_grid",
      "select_best_model",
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
          extracted_Lambda_B = FALSE,
          extracted_Lambda_W = FALSE,
          extracted_S_B = FALSE,
          extracted_S_W = FALSE,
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
## 10) Aggregate recovery results
## ============================================================
## After running many replicates per scenario, this function
## collapses replicate-level results to scenario-level summaries.
##
## Main summaries include:
##   - proportion of correct rank recovery
##   - proportion with pdHess
##   - average selected ranks
##   - average matrix/vector recovery metrics
##   - proportion of successful extraction of Lambda/S
##   - mean elapsed time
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
      
      prop_extracted_Lambda_B = mean(extracted_Lambda_B, na.rm = TRUE),
      prop_extracted_Lambda_W = mean(extracted_Lambda_W, na.rm = TRUE),
      prop_extracted_S_B = mean(extracted_S_B, na.rm = TRUE),
      prop_extracted_S_W = mean(extracted_S_W, na.rm = TRUE),
      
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
## 11) Minimal examples
## ============================================================
## These examples show how to use the functions above.
##
## Example 1:
##   Run one scenario end-to-end, inspect truth, candidate fits,
##   and extracted matrices from the selected model.
##
## Example 2:
##   Run a small scenario grid in parallel, then aggregate results.
##
## These are intentionally small demonstration runs, not the final
## large simulation study.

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

## Inspect the target latent-axis SDs used to generate truth.
example_res$truth$loading_sds_B
example_res$truth$loading_sds_W

## Inspect candidate-model fit table.
example_res$fits$summary

summary_ex <- summarise_one_recovery_result(
  one_result = example_res,
  criterion = "AIC",
  require_pdHess = TRUE
)

summary_ex

## Optional diagnostics for the selected model
best_ex <- select_best_model(
  example_res$fits,
  criterion = "AIC",
  require_pdHess = TRUE
)

if (!is.null(best_ex)) {
  est_ex <- extract_model_implied_cov_from_fit(
    fit = best_ex$selected_fit$fit,
    d_B = best_ex$selected_row$d_B,
    d_W = best_ex$selected_row$d_W,
    trait_names = example_res$truth$trait_names
  )
  
  ## Dimensions of recovered loading matrices:
  ## traits x selected latent rank
  print(dim(est_ex$Lambda_B_hat))
  print(dim(est_ex$Lambda_W_hat))
  
  ## Recovered diagonal uniqueness matrices
  print(est_ex$S_B_hat)
  print(est_ex$S_W_hat)
  
  ## Top-left corner of reconstructed covariance matrices
  print(est_ex$Sigma_B_hat[1:min(5, nrow(est_ex$Sigma_B_hat)),
                           1:min(5, ncol(est_ex$Sigma_B_hat))])
  print(est_ex$Sigma_W_hat[1:min(5, nrow(est_ex$Sigma_W_hat)),
                           1:min(5, ncol(est_ex$Sigma_W_hat))])
}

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
print(agg_small, n = Inf)

## ============================================================
## 12) Suggested outputs to save
## ============================================================
## saveRDS(small_run$summary, "recovery_summary.rds")
## saveRDS(agg_small, "recovery_summary_aggregated.rds")