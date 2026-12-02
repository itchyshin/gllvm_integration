normal_matrix <- function(x, traits) {
  x <- as.matrix(x)
  if (!identical(dim(x), c(length(traits), length(traits)))) {
    stop("Covariance dimension does not match the trait list.")
  }
  rn <- rownames(x)
  cn <- colnames(x)
  strip <- function(z) sub("^trait", "", z)
  if (!is.null(rn) && !is.null(cn)) {
    if (!setequal(strip(rn), traits) || !setequal(strip(cn), traits)) {
      stop("Covariance labels do not match the prepared trait order.")
    }
    x <- x[match(traits, strip(rn)), match(traits, strip(cn)), drop = FALSE]
  }
  dimnames(x) <- list(traits, traits)
  x
}

extract_glmm <- function(fit, traits) {
  vc <- glmmTMB::VarCorr(fit)$cond
  out <- list()
  for (tier in c("B", "W")) {
    group <- if (tier == "B") "individual" else "occasion"
    keys <- names(vc)[sub("\\.[0-9]+$", "", names(vc)) == group]
    codes <- vapply(vc[keys], function(x) {
      names(attr(x, "blockCode"))[1L]
    }, character(1))
    rr <- keys[codes == "rr"]
    diagkeys <- keys[codes == "diag"]
    if (length(rr) != 1L) stop("Expected one shared covariance block at ", tier)
    shared <- normal_matrix(vc[[rr]], traits)
    if (tier == "B") {
      if (length(diagkeys) != 1L) stop("Expected one between-dog unique block.")
      unique <- normal_matrix(vc[[diagkeys]], traits)
    } else {
      if (length(diagkeys) != 0L) stop("Unexpected within-dog diagonal block.")
      beta <- glmmTMB::fixef(fit)$disp
      wanted <- paste0("trait", traits)
      if (length(beta) != length(traits) || !setequal(names(beta), wanted)) {
        stop("Expected one Gaussian dispersion parameter per trait.")
      }
      unique <- diag(exp(2 * beta[match(wanted, names(beta))]),
                     nrow = length(traits))
      dimnames(unique) <- list(traits, traits)
    }
    out[[paste0(tier, "_shared")]] <- shared
    out[[paste0(tier, "_unique")]] <- unique
    out[[paste0(tier, "_total")]] <- shared + unique
  }
  out
}

extract_gllvm <- function(fit, traits) {
  out <- list()
  for (tier in c("B", "W")) {
    level <- if (tier == "B") "unit" else "unit_obs"
    total <- normal_matrix(gllvmTMB::extract_Sigma(
      fit, level = level, part = "total", link_residual = "none")$Sigma,
      traits)
    shared <- normal_matrix(gllvmTMB::extract_Sigma(
      fit, level = level, part = "shared", link_residual = "none")$Sigma,
      traits)
    unique_result <- gllvmTMB::extract_Sigma(
      fit, level = level, part = "unique", link_residual = "none")
    unique <- if (is.null(unique_result$Sigma)) {
      diag(as.numeric(unique_result$s), nrow = length(traits))
    } else {
      normal_matrix(unique_result$Sigma, traits)
    }
    if (is.null(dimnames(unique))) dimnames(unique) <- list(traits, traits)
    if (tier == "W") {
      # gllvmTMB includes this small fixed Gaussian observation variance in
      # marginal within-dog variance. Add it once to the extracted components.
      observation_variance <- as.numeric(fit$report$sigma_eps)^2
      unique <- unique + diag(observation_variance, length(traits))
      total <- total + diag(observation_variance, length(traits))
    }
    out[[paste0(tier, "_shared")]] <- shared
    out[[paste0(tier, "_unique")]] <- unique
    out[[paste0(tier, "_total")]] <- total
  }
  out
}

validate_matrices <- function(matrices, rank = 3L, tolerance = 1e-8) {
  expected <- c("B_shared", "B_unique", "B_total",
                "W_shared", "W_unique", "W_total")
  if (!setequal(names(matrices), expected)) return(FALSE)
  for (tier in c("B", "W")) {
    shared <- matrices[[paste0(tier, "_shared")]]
    unique <- matrices[[paste0(tier, "_unique")]]
    total <- matrices[[paste0(tier, "_total")]]
    if (any(!is.finite(c(shared, unique, total))) ||
        max(abs(total - shared - unique)) > tolerance ||
        max(abs(unique - diag(diag(unique)))) > tolerance) return(FALSE)
    for (matrix in list(shared, unique, total)) {
      symmetric <- (matrix + t(matrix)) / 2
      if (max(abs(matrix - t(matrix))) > tolerance ||
          min(eigen(symmetric, symmetric = TRUE,
                    only.values = TRUE)$values) < -tolerance) return(FALSE)
    }
    shared_eigenvalues <- eigen((shared + t(shared)) / 2, symmetric = TRUE,
                                only.values = TRUE)$values
    if (sum(shared_eigenvalues > tolerance) > rank) return(FALSE)
  }
  TRUE
}

screen_fit <- function(fit, engine, label, matrices) {
  if (engine == "glmmTMB") {
    convergence <- fit$fit$convergence
    pd_hessian <- isTRUE(fit$sdr$pdHess)
    max_gradient <- max(abs(fit$obj$gr(fit$fit$par)))
    parameters <- fit$fit$par
  } else {
    convergence <- fit$fit_health$convergence
    pd_hessian <- isTRUE(fit$fit_health$pd_hessian)
    max_gradient <- fit$fit_health$max_gradient
    parameters <- fit$opt$par
  }
  ll <- as.numeric(stats::logLik(fit))
  finite_parameters <- all(is.finite(parameters))
  finite_log_likelihood <- is.finite(ll)
  covariance_valid <- validate_matrices(matrices)
  data.frame(
    fit = label, engine = engine, AIC = stats::AIC(fit),
    convergence = convergence, positive_hessian = pd_hessian,
    max_abs_gradient = max_gradient,
    finite_parameters = finite_parameters,
    finite_log_likelihood = finite_log_likelihood,
    covariance_valid = covariance_valid,
    passes_teaching_screen = identical(as.integer(convergence), 0L) &&
      pd_hessian && is.finite(max_gradient) && max_gradient <= 0.01 &&
      finite_parameters && finite_log_likelihood && covariance_valid,
    row.names = NULL
  )
}
