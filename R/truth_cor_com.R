# ============================================================
# From Lambda and S, compute:
#   Sigma        = Lambda %*% t(Lambda) + S
#   R            = correlation matrix implied by Sigma
#   communality  = proportion of each trait variance explained
#                  by the shared latent part Lambda %*% t(Lambda)
#   uniqueness   = proportion of each trait variance explained
#                  by the unique part S
#
# Notes:
# - Lambda should be a T x d loading matrix
# - S can be:
#     * a length-T vector of unique variances, or
#     * a T x T diagonal matrix
# - This is for the usual factor-analytic decomposition
# ============================================================

# helper function to convert covariance to correlation, with checks for positive diagonal
cov2cor_safe <- function(Sigma) {
  if (!is.matrix(Sigma)) Sigma <- as.matrix(Sigma)
  sd_vec <- sqrt(diag(Sigma))
  if (any(sd_vec <= 0) || any(!is.finite(sd_vec))) {
    stop("Cannot convert covariance matrix to correlation matrix: non-positive diagonal.")
  }
  D_inv <- diag(1 / sd_vec, nrow = length(sd_vec))
  D_inv %*% Sigma %*% D_inv
}

# the main function
get_true_corr_comm <- function(Lambda, S) {
  # ------------------------------
  # checks
  # ------------------------------
  if (is.null(dim(Lambda))) {
    stop("Lambda must be a matrix.")
  }
  Lambda <- as.matrix(Lambda)
  
  T_traits <- nrow(Lambda)
  
  # ------------------------------
  # convert S to diagonal matrix
  # ------------------------------
  if (is.vector(S) || (is.matrix(S) && any(dim(S) == 1))) {
    S <- as.numeric(S)
    if (length(S) != T_traits) {
      stop("If S is a vector, its length must equal nrow(Lambda).")
    }
    if (any(S < 0)) {
      stop("Unique variances in S must be non-negative.")
    }
    S_mat <- diag(S, nrow = T_traits)
  } else {
    S_mat <- as.matrix(S)
    if (!all(dim(S_mat) == c(T_traits, T_traits))) {
      stop("If S is a matrix, it must be nrow(Lambda) x nrow(Lambda).")
    }
    if (!isTRUE(all.equal(S_mat, diag(diag(S_mat)), tolerance = 1e-10))) {
      warning("S is not diagonal; using it as supplied.")
    }
    if (any(diag(S_mat) < 0)) {
      stop("Diagonal elements of S must be non-negative.")
    }
  }
  
  # ------------------------------
  # shared and total covariance
  # ------------------------------
  shared_cov <- Lambda %*% t(Lambda)
  Sigma <- shared_cov + S_mat
  
  # ------------------------------
  # implied correlations
  # ------------------------------
  R <- cov2cor_safe(Sigma)
  R_shared <- cov2cor_safe(shared_cov + diag(1e-12, T_traits))  # optional
  
  # ------------------------------
  # trait-level variance decomposition
  # ------------------------------
  shared_var <- diag(shared_cov)
  unique_var <- diag(S_mat)
  total_var  <- diag(Sigma)
  
  communality <- shared_var / total_var
  uniqueness  <- unique_var / total_var
  
  names(communality) <- rownames(Lambda)
  names(uniqueness)  <- rownames(Lambda)
  
  # ------------------------------
  # output
  # ------------------------------
  out <- list(
    Lambda = Lambda,
    S = S_mat,
    shared_cov = shared_cov,
    Sigma = Sigma,
    R = R,
    R_shared = R_shared,
    shared_var = shared_var,
    unique_var = unique_var,
    total_var = total_var,
    communality = communality,
    uniqueness = uniqueness
  )
  
  return(out)
}

# ------------------------------
#  example test
# ------------------------------

Lambda <- matrix(
  c(0.8, 0.0,
    0.6, 0.3,
    0.0, 0.7),
  nrow = 3, byrow = TRUE
)

rownames(Lambda) <- c("trait1", "trait2", "trait3")

S <- c(0.36, 0.40, 0.51)

res <- get_true_corr_comm(Lambda, S)

res$Sigma
res$R
res$communality
res$uniqueness