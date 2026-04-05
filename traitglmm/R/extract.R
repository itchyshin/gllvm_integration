# Internal extraction helpers for glmmTMB model objects.
# None of these are exported; they are called by summaries.R and bootstrap.R.

# Extract the list of factor-loading matrices from the TMB report.
# The official route: fit$obj$env$report(fit$fit$parfull)$fact_load
.extract_fact_load_list <- function(fit) {
  rep_obj <- try(fit$obj$env$report(fit$fit$parfull), silent = TRUE)
  if (inherits(rep_obj, "try-error") || is.null(rep_obj)) return(NULL)
  fact_load <- rep_obj$fact_load
  if (is.null(fact_load)) return(NULL)
  if (is.matrix(fact_load)) fact_load <- list(fact_load)
  fact_load
}

# Map fact_load entries to between- and within-level loading matrices.
#
# glmmTMB stores one fact_load entry per random effect term in the formula.
# diag() terms produce 0x0 entries; rr() terms produce n_traits x d entries.
# We skip the 0x0 entries and assign the remaining non-trivial matrices
# in formula order: B (rr for individual) then W (rr for observation).
.extract_rr_loadings_by_group <- function(fit, d_B, d_W, trait_names) {
  fact_load <- .extract_fact_load_list(fit)

  # Keep only entries with at least one column (i.e. actual rr() terms)
  rr_entries <- if (!is.null(fact_load)) {
    Filter(function(m) is.matrix(m) && ncol(m) > 0, fact_load)
  } else {
    list()
  }

  mk_zero <- function() {
    L <- matrix(0, nrow = length(trait_names), ncol = 0)
    rownames(L) <- trait_names
    L
  }

  assign_Lambda <- function(idx, d) {
    if (d == 0) return(mk_zero())
    if (length(rr_entries) < idx) return(NULL)
    L <- as.matrix(rr_entries[[idx]])
    rownames(L) <- trait_names   # rows match trait order in data
    L
  }

  rr_idx_B <- if (d_B > 0) 1L else 0L
  rr_idx_W <- if (d_W > 0) rr_idx_B + 1L else 0L

  Lambda_B_hat <- assign_Lambda(rr_idx_B, d_B)
  Lambda_W_hat <- assign_Lambda(rr_idx_W, d_W)

  list(Lambda_B_hat = Lambda_B_hat, Lambda_W_hat = Lambda_W_hat)
}

# Extract the diagonal uniqueness matrix S for one grouping factor from VarCorr.
#
# glmmTMB stores the diag() random effect in a VarCorr entry named:
#   - group_name      when d = 0 (no rr() term for this group)
#   - group_name.1    when d > 0 (rr() occupies group_name, diag() gets .1 suffix)
#
# Trait names in VarCorr have glmmTMB's "traittrait" prefix; we normalise them.
.extract_diag_S_from_VarCorr <- function(fit, group_name, trait_names, d) {
  vc <- try(glmmTMB::VarCorr(fit), silent = TRUE)
  if (inherits(vc, "try-error") || is.null(vc)) return(NULL)

  cond_part <- vc$cond
  if (is.null(cond_part)) return(NULL)

  # When d > 0 the diag() term gets a ".1" suffix; when d == 0 it is the primary.
  target_name <- if (d > 0) paste0(group_name, ".1") else group_name
  vc_entry    <- cond_part[[target_name]]
  if (is.null(vc_entry)) {
    # Fall back to primary name as a last resort
    vc_entry <- cond_part[[group_name]]
  }
  if (is.null(vc_entry)) return(NULL)

  n_traits <- length(trait_names)
  mats     <- .collect_matrices_recursive(vc_entry)

  # Normalise "traittrait1" -> "trait1" in dimension names
  mats <- lapply(mats, function(M) {
    if (!is.null(rownames(M))) rownames(M) <- .normalize_trait_names(rownames(M))
    if (!is.null(colnames(M))) colnames(M) <- .normalize_trait_names(colnames(M))
    M
  })

  mats <- mats[vapply(
    mats,
    function(M) is.matrix(M) && nrow(M) == n_traits && ncol(M) == n_traits,
    logical(1)
  )]
  if (length(mats) == 0) return(NULL)

  diag_candidates <- mats[vapply(mats, .is_diagonal_matrix, logical(1))]
  if (length(diag_candidates) == 0) return(NULL)

  score_candidate <- function(M) {
    score <- 0L
    if (!is.null(rownames(M)) && all(trait_names %in% rownames(M))) score <- score + 1L
    if (!is.null(colnames(M)) && all(trait_names %in% colnames(M))) score <- score + 1L
    score
  }

  scores <- vapply(diag_candidates, score_candidate, integer(1))
  S_hat  <- diag_candidates[[which.max(scores)]]
  S_hat  <- .reorder_matrix_to_traits(S_hat, trait_names)

  if (is.null(rownames(S_hat))) rownames(S_hat) <- trait_names
  if (is.null(colnames(S_hat))) colnames(S_hat) <- trait_names

  S_hat
}

# Normalise trait names that may carry glmmTMB's "traittrait" prefix.
.normalize_trait_names <- function(names_vec, prefix = "trait") {
  double_prefix <- paste0(prefix, prefix)
  sub(paste0("^", double_prefix), prefix, names_vec)
}

# Reconstruct model-implied covariance matrices from a fitted traitglmm object.
# This is the central extraction step called by summary.traitglmm() and
# .parametric_bootstrap().
#
# Returns a list with:
#   Lambda_B_hat, Lambda_W_hat  — loading matrices
#   S_B_hat, S_W_hat            — diagonal uniqueness matrices
#   Sigma_B_hat, Sigma_W_hat    — reconstructed covariance matrices
#   R_B_hat, R_W_hat            — implied correlation matrices
.extract_covariance <- function(
    fit_obj,
    d_B,
    d_W,
    individual_var,
    observation_var,
    trait_names
) {
  load_obj <- .extract_rr_loadings_by_group(
    fit    = fit_obj,
    d_B    = d_B,
    d_W    = d_W,
    trait_names = trait_names
  )

  Lambda_B_hat <- load_obj$Lambda_B_hat
  Lambda_W_hat <- load_obj$Lambda_W_hat

  S_B_hat <- .extract_diag_S_from_VarCorr(
    fit         = fit_obj,
    group_name  = individual_var,
    trait_names = trait_names,
    d           = d_B
  )

  S_W_hat <- .extract_diag_S_from_VarCorr(
    fit         = fit_obj,
    group_name  = observation_var,
    trait_names = trait_names,
    d           = d_W
  )

  # Ensure zero-column Lambda for d = 0 even if extraction returned NULL.
  if (is.null(Lambda_B_hat) && d_B == 0) {
    Lambda_B_hat <- matrix(0, nrow = length(trait_names), ncol = 0)
    rownames(Lambda_B_hat) <- trait_names
  }
  if (is.null(Lambda_W_hat) && d_W == 0) {
    Lambda_W_hat <- matrix(0, nrow = length(trait_names), ncol = 0)
    rownames(Lambda_W_hat) <- trait_names
  }

  # Reconstruct Sigma = Lambda Lambda' + S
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

  if (!is.null(Sigma_B_hat) && !.is_finite_square_matrix(Sigma_B_hat)) Sigma_B_hat <- NULL
  if (!is.null(Sigma_W_hat) && !.is_finite_square_matrix(Sigma_W_hat)) Sigma_W_hat <- NULL

  list(
    Lambda_B_hat = Lambda_B_hat,
    Lambda_W_hat = Lambda_W_hat,
    S_B_hat      = S_B_hat,
    S_W_hat      = S_W_hat,
    Sigma_B_hat  = Sigma_B_hat,
    Sigma_W_hat  = Sigma_W_hat,
    R_B_hat      = .cov2cor_safe(Sigma_B_hat),
    R_W_hat      = .cov2cor_safe(Sigma_W_hat)
  )
}
