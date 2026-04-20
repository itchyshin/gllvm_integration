# Internal utility functions for gllvm2lev
# These are not exported.

#' @importFrom rlang .data
utils::globalVariables(".data")

# Safe covariance -> correlation conversion.
# Returns NULL rather than erroring on malformed input.
.cov2cor_safe <- function(Sigma) {
  if (is.null(Sigma)) return(NULL)
  if (!is.matrix(Sigma)) return(NULL)
  if (nrow(Sigma) != ncol(Sigma)) return(NULL)

  sd_vec <- sqrt(diag(Sigma))
  if (any(!is.finite(sd_vec)) || any(sd_vec <= 0)) return(NULL)

  Dinv <- diag(1 / sd_vec, nrow = length(sd_vec))
  R <- Dinv %*% Sigma %*% Dinv
  diag(R) <- 1
  dimnames(R) <- dimnames(Sigma)
  R
}

# Check positive definiteness via Cholesky.
.is_pos_def <- function(M) {
  out <- try(chol(M), silent = TRUE)
  !inherits(out, "try-error")
}

# Check that a matrix is square and all-finite.
.is_finite_square_matrix <- function(M) {
  is.matrix(M) && nrow(M) == ncol(M) && all(is.finite(M))
}

# Safe correlation between two vectors (returns NA rather than warning).
.safe_cor <- function(x, y) {
  out <- suppressWarnings(stats::cor(x, y))
  if (!is.finite(out)) NA_real_ else out
}

# Safe covariance matrix of columns of X.
.safe_cov <- function(X) {
  X <- as.matrix(X)
  if (nrow(X) < 2) return(matrix(NA_real_, ncol(X), ncol(X)))
  out <- try(stats::cov(X), silent = TRUE)
  if (inherits(out, "try-error")) matrix(NA_real_, ncol(X), ncol(X)) else out
}

# Lower triangle of a symmetric matrix as a vector.
.vec_lower_tri <- function(M, diag = FALSE) {
  M[lower.tri(M, diag = diag)]
}

# Check whether a matrix is effectively diagonal.
.is_diagonal_matrix <- function(M, tol = 1e-10) {
  if (!is.matrix(M)) return(FALSE)
  if (nrow(M) != ncol(M)) return(FALSE)
  all(abs(M[row(M) != col(M)]) < tol)
}

# Extract pdHess from a glmmTMB fit.
.extract_pdHess <- function(fit) {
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

# Per-axis loading standard deviations for truth generation.
# signal: "weak" / "moderate" / "strong"
# profile: "flat" / "moderate" / "steep"
.get_loading_sds <- function(
    d,
    signal    = c("weak", "moderate", "strong"),
    level_variance = 0.5,
    profile   = c("flat", "moderate", "steep")
) {
  signal  <- match.arg(signal)
  profile <- match.arg(profile)

  if (d == 0) return(numeric(0))

  target_comm <- switch(signal,
    weak     = 0.15,
    moderate = 0.40,
    strong   = 0.65
    weak     = 0.10,
    moderate = 0.30,
    strong   = 0.60
  )

  total_shared_var <- level_variance * target_comm

  weights <- switch(profile,
    flat     = rep(1, d),
    moderate = seq(from = d, to = 1, length.out = d),
    steep    = exp(seq(from = 0, to = -2, length.out = d))
  )

  weights <- weights / sum(weights)
  sqrt(total_shared_var * weights)
}

# Reorder rows/columns of a square matrix to trait_names order.
.reorder_matrix_to_traits <- function(M, trait_names) {
  if (is.null(M) || !is.matrix(M) || nrow(M) != ncol(M)) return(M)
  rn <- rownames(M)
  cn <- colnames(M)
  if (!is.null(rn) && !is.null(cn) &&
      all(trait_names %in% rn) && all(trait_names %in% cn)) {
    M <- M[trait_names, trait_names, drop = FALSE]
  }
  M
}

# Reorder rows of a loading matrix to trait_names order.
.reorder_loadings_to_traits <- function(Lambda, trait_names) {
  if (is.null(Lambda) || !is.matrix(Lambda)) return(Lambda)
  rn <- rownames(Lambda)
  if (!is.null(rn) && all(trait_names %in% rn)) {
    Lambda <- Lambda[trait_names, , drop = FALSE]
  } else if (nrow(Lambda) == length(trait_names)) {
    rownames(Lambda) <- trait_names
  }
  Lambda
}

# Recursively collect all matrices nested inside an object.
.collect_matrices_recursive <- function(x, path = character(0)) {
  out <- list()
  if (is.matrix(x)) {
    out[[paste(path, collapse = "/")]] <- x
    return(out)
  }
  if (is.list(x)) {
    nms <- names(x)
    if (is.null(nms)) nms <- seq_along(x)
    for (i in seq_along(x)) {
      out <- c(out, .collect_matrices_recursive(x[[i]], path = c(path, nms[i])))
    }
  }
  out
}
