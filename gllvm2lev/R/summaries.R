#' Extract trait-level repeatability from a fitted model
#'
#' Repeatability for trait `t` is:
#' \deqn{r_t = \sigma^2_{B,t} / (\sigma^2_{B,t} + \sigma^2_{W,t})}
#' where \eqn{\sigma^2_{B,t}} and \eqn{\sigma^2_{W,t}} are the diagonal
#' entries of the reconstructed between- and within-individual covariance
#' matrices.
#'
#' @param fit A `gllvm2lev` object.
#'
#' @return A named numeric vector of repeatabilities, one per trait.
#'   Returns `NULL` if covariance extraction fails.
#'
#' @examples
#' \donttest{
#' sim <- simulate_twolevel(50, 4, 4, d_B = 1, d_W = 1, seed = 1)
#' fit <- fit_twolevel(sim$dat_long, "value", "trait", "ID", "obs_ID",
#'                     d_B = 1, d_W = 1)
#' extract_repeatability(fit)
#' }
#'
#' @export
extract_repeatability <- function(fit) {
  stopifnot(inherits(fit, "gllvm2lev"))
  cov_obj <- .extract_covariance(
    fit_obj         = fit$fit,
    d_B             = fit$d_B,
    d_W             = fit$d_W,
    individual_var  = fit$individual_var,
    observation_var = fit$observation_var,
    trait_names     = fit$trait_names
  )
  .compute_repeatability(cov_obj$Sigma_B_hat, cov_obj$Sigma_W_hat)
}

# Internal computation of repeatability from two covariance matrices.
.compute_repeatability <- function(Sigma_B, Sigma_W) {
  if (is.null(Sigma_B) || is.null(Sigma_W)) return(NULL)
  if (!all(dim(Sigma_B) == dim(Sigma_W))) return(NULL)

  vb    <- diag(Sigma_B)
  vw    <- diag(Sigma_W)
  denom <- vb + vw
  out   <- vb / denom
  out[!is.finite(out)] <- NA_real_
  out
}

#' Extract trait-level communality from a fitted model
#'
#' Communality for trait `t` at one level is the proportion of that trait's
#' variance explained by the shared latent structure:
#' \deqn{h^2_t = \sum_k \lambda_{tk}^2 / \sigma^2_t}
#'
#' @param fit A `gllvm2lev` object.
#' @param level `"B"` for between-individual communality, `"W"` for
#'   within-individual communality.
#'
#' @return A named numeric vector of communalities. Returns `NULL` if
#'   extraction fails.
#'
#' @examples
#' \donttest{
#' sim <- simulate_twolevel(50, 4, 4, d_B = 1, d_W = 1, seed = 1)
#' fit <- fit_twolevel(sim$dat_long, "value", "trait", "ID", "obs_ID",
#'                     d_B = 1, d_W = 1)
#' extract_communality(fit, "B")
#' extract_communality(fit, "W")
#' }
#'
#' @export
extract_communality <- function(fit, level = c("B", "W")) {
  level <- match.arg(level)
  stopifnot(inherits(fit, "gllvm2lev"))

  cov_obj <- .extract_covariance(
    fit_obj         = fit$fit,
    d_B             = fit$d_B,
    d_W             = fit$d_W,
    individual_var  = fit$individual_var,
    observation_var = fit$observation_var,
    trait_names     = fit$trait_names
  )

  if (level == "B") {
    .compute_communality(cov_obj$Lambda_B_hat, cov_obj$Sigma_B_hat)
  } else {
    .compute_communality(cov_obj$Lambda_W_hat, cov_obj$Sigma_W_hat)
  }
}

# Internal computation of communality from Lambda and Sigma.
.compute_communality <- function(Lambda, Sigma) {
  if (is.null(Lambda) || is.null(Sigma)) return(NULL)
  if (!is.matrix(Lambda) || !is.matrix(Sigma)) return(NULL)
  if (nrow(Lambda) != nrow(Sigma)) return(NULL)
  if (nrow(Sigma) != ncol(Sigma)) return(NULL)
  if (any(diag(Sigma) <= 0)) return(NULL)

  if (ncol(Lambda) == 0) return(rep(0, nrow(Sigma)))

  shared <- rowSums(Lambda^2)
  out    <- shared / diag(Sigma)
  out[!is.finite(out)] <- NA_real_
  out
}
