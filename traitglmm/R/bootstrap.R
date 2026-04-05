# Internal parametric bootstrap for confidence intervals.
# Called by summary.traitglmm() when ci = TRUE.
#
# Algorithm:
#   1. Simulate n_boot new response vectors from the fitted model using
#      glmmTMB's simulate() method.
#   2. For each simulated dataset, refit at the same (d_B, d_W).
#   3. Extract the same quantities as summary.traitglmm().
#   4. Return level/2 and 1 - level/2 quantiles as CI bounds.
#
# Failed refits are silently skipped; a warning is issued if > 10% fail.

.parametric_bootstrap <- function(
    object,
    n_boot   = 500,
    level    = 0.95,
    seed     = NULL,
    parallel = FALSE,
    n_cores  = NULL
) {
  if (!is.null(seed)) set.seed(seed)

  alpha <- 1 - level
  probs <- c(alpha / 2, 1 - alpha / 2)

  sim_responses <- tryCatch(
    simulate(object$fit, nsim = n_boot),
    error = function(e) {
      stop("simulate() failed on the fitted model: ", conditionMessage(e),
           call. = FALSE)
    }
  )

  orig_data <- object$fit$frame

  run_one_boot <- function(b) {
    boot_data <- orig_data
    boot_data[[object$response_var]] <- sim_responses[[b]]

    fml <- .make_formula(
      response_col    = object$response_var,
      trait_col       = object$trait_var,
      individual_col  = object$individual_var,
      observation_col = object$observation_var,
      d_B             = object$d_B,
      d_W             = object$d_W
    )

    fit_b <- try(
      glmmTMB::glmmTMB(
        formula     = fml,
        data        = boot_data,
        REML        = TRUE,
        dispformula = ~ 0,
        control     = glmmTMB::glmmTMBControl(
          optCtrl = list(iter.max = 1e4, eval.max = 1e4)
        )
      ),
      silent = TRUE
    )

    if (inherits(fit_b, "try-error")) return(NULL)
    if (!isTRUE(.extract_pdHess(fit_b))) return(NULL)

    cov_b <- .extract_covariance(
      fit_obj         = fit_b,
      d_B             = object$d_B,
      d_W             = object$d_W,
      individual_var  = object$individual_var,
      observation_var = object$observation_var,
      trait_names     = object$trait_names
    )

    list(
      repeatability = .compute_repeatability(cov_b$Sigma_B_hat, cov_b$Sigma_W_hat),
      communality_B = .compute_communality(cov_b$Lambda_B_hat, cov_b$Sigma_B_hat),
      communality_W = .compute_communality(cov_b$Lambda_W_hat, cov_b$Sigma_W_hat),
      R_B           = cov_b$R_B_hat,
      R_W           = cov_b$R_W_hat,
      Sigma_B       = cov_b$Sigma_B_hat,
      Sigma_W       = cov_b$Sigma_W_hat
    )
  }

  if (parallel) {
    n_cores <- n_cores %||% max(1L, parallel::detectCores() %/% 2L)
    if (.Platform$OS.type == "windows") {
      cl <- parallel::makeCluster(n_cores)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      boot_results <- parallel::parLapply(cl, seq_len(n_boot), run_one_boot)
    } else {
      boot_results <- parallel::mclapply(seq_len(n_boot), run_one_boot,
                                         mc.cores = n_cores)
    }
  } else {
    boot_results <- lapply(seq_len(n_boot), run_one_boot)
  }

  ok   <- !vapply(boot_results, is.null, logical(1))
  n_ok <- sum(ok)

  if (n_ok == 0) stop("All bootstrap refits failed.", call. = FALSE)
  if (n_ok < 0.9 * n_boot) {
    warning(
      round(100 * (1 - n_ok / n_boot)), "% of bootstrap refits failed. ",
      "CIs based on ", n_ok, " replicates.", call. = FALSE
    )
  }

  boot_ok <- boot_results[ok]

  ci_vec <- function(name) {
    mat <- do.call(rbind, lapply(boot_ok, `[[`, name))
    if (is.null(mat)) return(NULL)
    list(
      estimate = colMeans(mat, na.rm = TRUE),
      lower    = apply(mat, 2, stats::quantile, probs[1], na.rm = TRUE),
      upper    = apply(mat, 2, stats::quantile, probs[2], na.rm = TRUE)
    )
  }

  ci_mat <- function(name) {
    mats <- Filter(Negate(is.null), lapply(boot_ok, `[[`, name))
    if (length(mats) == 0) return(NULL)
    flat <- do.call(rbind, lapply(mats, as.vector))
    nr   <- nrow(mats[[1]])
    dn   <- dimnames(mats[[1]])
    mk   <- function(v) { m <- matrix(v, nrow = nr); dimnames(m) <- dn; m }
    list(
      estimate = mk(colMeans(flat, na.rm = TRUE)),
      lower    = mk(apply(flat, 2, stats::quantile, probs[1], na.rm = TRUE)),
      upper    = mk(apply(flat, 2, stats::quantile, probs[2], na.rm = TRUE))
    )
  }

  list(
    repeatability = ci_vec("repeatability"),
    communality_B = ci_vec("communality_B"),
    communality_W = ci_vec("communality_W"),
    R_B           = ci_mat("R_B"),
    R_W           = ci_mat("R_W"),
    Sigma_B       = ci_mat("Sigma_B"),
    Sigma_W       = ci_mat("Sigma_W"),
    n_boot_ok     = n_ok,
    level         = level
  )
}
