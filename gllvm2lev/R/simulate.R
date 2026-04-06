#' Simulate two-level multivariate trait data
#'
#' Generates data from a known two-level factor-analytic covariance structure.
#' Useful for power analysis, testing, and vignette demonstrations.
#'
#' The data-generating model is:
#' \deqn{Y_{ijt} = \mu_t + U_{it} + E_{ijt}}
#' where \eqn{U_i \sim \text{MVN}(0, \Sigma_B)} (between-individual) and
#' \eqn{E_{ij} \sim \text{MVN}(0, \Sigma_W)} (within-individual), with
#' \eqn{\Sigma = \Lambda\Lambda' + S}.
#'
#' @param n_individuals Number of individuals.
#' @param n_repeats Number of repeated observations per individual.
#' @param n_traits Number of traits.
#' @param d_B Between-individual latent rank. Use 0 for diagonal-only.
#' @param d_W Within-individual latent rank. Use 0 for diagonal-only.
#' @param repeatability Target repeatability (proportion of between-individual
#'   variance). Applied uniformly across traits. Default 0.5.
#' @param signal_B Signal strength at the between level: `"weak"`,
#'   `"moderate"` (default), or `"strong"`.
#' @param signal_W Signal strength at the within level.
#' @param profile_B Eigenvalue profile at the between level: `"flat"`
#'   (default), `"moderate"`, or `"steep"`.
#' @param profile_W Eigenvalue profile at the within level.
#' @param seed Optional integer seed.
#'
#' @return A list with three elements:
#' \describe{
#'   \item{`dat_long`}{Long-format data frame ready for [fit_twolevel()],
#'     with columns `ID`, `obs_ID`, `trait`, and `value`.}
#'   \item{`dat_wide`}{Wide-format data frame with one column per trait.}
#'   \item{`truth`}{The generating parameters: `Lambda_B`, `Lambda_W`,
#'     `S_B`, `S_W`, `Sigma_B`, `Sigma_W`, `R_B`, `R_W`,
#'     `repeatability`, `communality_B`, `communality_W`.}
#' }
#'
#' @examples
#' sim <- simulate_twolevel(
#'   n_individuals = 50, n_repeats = 4, n_traits = 5,
#'   d_B = 1, d_W = 1, repeatability = 0.5, seed = 42
#' )
#' head(sim$dat_long)
#' sim$truth$repeatability
#'
#' @export
simulate_twolevel <- function(
    n_individuals,
    n_repeats,
    n_traits,
    d_B          = 1,
    d_W          = 1,
    repeatability = 0.5,
    signal_B     = c("moderate", "weak", "strong"),
    signal_W     = c("moderate", "weak", "strong"),
    profile_B    = c("flat", "moderate", "steep"),
    profile_W    = c("flat", "moderate", "steep"),
    seed         = NULL
) {
  if (!is.null(seed)) set.seed(seed)

  signal_B  <- match.arg(signal_B)
  signal_W  <- match.arg(signal_W)
  profile_B <- match.arg(profile_B)
  profile_W <- match.arg(profile_W)

  stopifnot(repeatability > 0, repeatability < 1)

  trait_names <- paste0("trait", seq_len(n_traits))

  truth <- .generate_truth(
    n_traits      = n_traits,
    d_B_true      = d_B,
    d_W_true      = d_W,
    repeatability = repeatability,
    signal_B      = if (d_B == 0) "moderate" else signal_B,
    signal_W      = if (d_W == 0) "moderate" else signal_W,
    profile_B     = if (d_B == 0) "flat" else profile_B,
    profile_W     = if (d_W == 0) "flat" else profile_W,
    trait_names   = trait_names
  )

  N     <- n_individuals
  J     <- n_repeats
  n_obs <- N * J

  U <- MASS::mvrnorm(n = N, mu = rep(0, n_traits), Sigma = truth$Sigma_B)
  E <- MASS::mvrnorm(n = n_obs, mu = rep(0, n_traits), Sigma = truth$Sigma_W)
  colnames(U) <- trait_names
  colnames(E) <- trait_names

  id_vec     <- rep(seq_len(N), each = J)
  repeat_vec <- rep(seq_len(J), times = N)
  obs_id_vec <- seq_len(n_obs)

  Y <- U[id_vec, , drop = FALSE] + E
  colnames(Y) <- trait_names

  dat_wide <- data.frame(
    ID      = factor(id_vec),
    repeats = repeat_vec,
    obs_ID  = factor(obs_id_vec),
    Y,
    check.names = FALSE
  )

  dat_long <- dat_wide |>
    tidyr::pivot_longer(
      cols      = dplyr::all_of(trait_names),
      names_to  = "trait",
      values_to = "value"
    ) |>
    dplyr::mutate(
      trait  = factor(.data$trait, levels = trait_names),
      ID     = factor(.data$ID),
      obs_ID = factor(.data$obs_ID)
    )

  list(
    dat_wide = dat_wide,
    dat_long = dat_long,
    truth    = truth
  )
}

# Internal truth generation (used by simulate_twolevel).
.generate_truth <- function(
    n_traits,
    d_B_true,
    d_W_true,
    repeatability,
    signal_B,
    signal_W,
    profile_B,
    profile_W,
    trait_names = paste0("trait", seq_len(n_traits))
) {
  var_total  <- rep(1, n_traits)
  varB_target <- repeatability * var_total
  varW_target <- (1 - repeatability) * var_total

  loading_sds_B <- .get_loading_sds(d_B_true, signal_B, repeatability, profile_B)
  loading_sds_W <- .get_loading_sds(d_W_true, signal_W, 1 - repeatability, profile_W)

  make_Lambda <- function(d, sds) {
    if (d == 0) {
      L <- matrix(0, nrow = n_traits, ncol = 0)
      rownames(L) <- trait_names
      return(list(Lambda = L, shared_var = rep(0, n_traits)))
    }
    L <- matrix(stats::rnorm(n_traits * d), nrow = n_traits, ncol = d)
    L <- sweep(L, 2, sds, `*`)
    rownames(L) <- trait_names
    list(Lambda = L, shared_var = rowSums(L^2))
  }

  B_obj <- make_Lambda(d_B_true, loading_sds_B)
  W_obj <- make_Lambda(d_W_true, loading_sds_W)

  uniq_B <- pmax(varB_target - B_obj$shared_var, 0.05)
  uniq_W <- pmax(varW_target - W_obj$shared_var, 0.05)

  S_B <- diag(uniq_B, nrow = n_traits)
  S_W <- diag(uniq_W, nrow = n_traits)
  rownames(S_B) <- colnames(S_B) <- trait_names
  rownames(S_W) <- colnames(S_W) <- trait_names

  Sigma_B <- B_obj$Lambda %*% t(B_obj$Lambda) + S_B
  Sigma_W <- W_obj$Lambda %*% t(W_obj$Lambda) + S_W
  rownames(Sigma_B) <- colnames(Sigma_B) <- trait_names
  rownames(Sigma_W) <- colnames(Sigma_W) <- trait_names

  if (!.is_pos_def(Sigma_B)) stop("Generated Sigma_B is not positive definite.")
  if (!.is_pos_def(Sigma_W)) stop("Generated Sigma_W is not positive definite.")

  rep_vec <- diag(Sigma_B) / (diag(Sigma_B) + diag(Sigma_W))
  names(rep_vec) <- trait_names

  comm_B <- if (d_B_true == 0) rep(0, n_traits) else
    rowSums(B_obj$Lambda^2) / diag(Sigma_B)
  comm_W <- if (d_W_true == 0) rep(0, n_traits) else
    rowSums(W_obj$Lambda^2) / diag(Sigma_W)
  names(comm_B) <- names(comm_W) <- trait_names

  list(
    n_traits      = n_traits,
    trait_names   = trait_names,
    d_B_true      = d_B_true,
    d_W_true      = d_W_true,
    Lambda_B      = B_obj$Lambda,
    Lambda_W      = W_obj$Lambda,
    S_B           = S_B,
    S_W           = S_W,
    Sigma_B       = Sigma_B,
    Sigma_W       = Sigma_W,
    R_B           = .cov2cor_safe(Sigma_B),
    R_W           = .cov2cor_safe(Sigma_W),
    repeatability = rep_vec,
    communality_B = comm_B,
    communality_W = comm_W
  )
}
