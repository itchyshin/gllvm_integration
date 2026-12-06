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

dog_fresh_pair_rows <- function(matrices, engine, traits, key, run_id) {
  stopifnot(length(traits) == 10L, !anyDuplicated(key$trait),
            !anyDuplicated(key$trait_label), setequal(key$trait, traits))
  pairs <- t(utils::combn(traits, 2))
  between_matrix <- stats::cov2cor(normal_matrix(matrices$B_total, traits))
  within_matrix <- stats::cov2cor(normal_matrix(matrices$W_total, traits))
  between <- between_matrix[pairs]
  within <- within_matrix[pairs]
  stopifnot(all(is.finite(c(between, within))), all(abs(c(between, within)) <= 1 + 1e-8))
  labels <- setNames(key$trait_label, key$trait)
  data.frame(run_id = run_id, engine = engine,
             model_trait1 = pairs[, 1], model_trait2 = pairs[, 2],
             trait1 = unname(labels[pairs[, 1]]), trait2 = unname(labels[pairs[, 2]]),
             between = between, within = within, between_minus_within = between - within)
}

read_dog_fresh_pair <- function(trait_pair, engine = c("glmmTMB", "gllvmTMB"),
                                directory = "analysis/cache/tutorial-data") {
  engine <- match.arg(engine)
  restart <- "Run the Dogs fit script to completion and check its diagnostics."
  files <- file.path(directory, c("dogs-main-ten-fresh-pairs.csv",
                                  "dogs-main-ten-fit-checks.csv"))
  if (!all(file.exists(files))) stop(restart, call. = FALSE)
  pairs <- utils::read.csv(files[1], stringsAsFactors = FALSE)
  checks <- utils::read.csv(files[2], stringsAsFactors = FALSE)
  if (!all(c("run_id", "engine", "trait1", "trait2", "between", "within",
             "between_minus_within") %in% names(pairs)) ||
      !all(c("engine", "fit", "passes_teaching_screen", "fresh_pair_run") %in% names(checks))) {
    stop(restart, call. = FALSE)
  }
  fit <- if (engine == "glmmTMB") "gllvmTMB-mapped start" else "independent start"
  check <- checks[which(checks$engine == engine & checks$fit == fit), , drop = FALSE]
  if (nrow(check) != 1L || !isTRUE(check$passes_teaching_screen)) {
    stop("The selected Dogs fit did not pass its numerical screen. ", restart, call. = FALSE)
  }
  results <- pairs[which(pairs$engine == engine), , drop = FALSE]
  if (nrow(results) != 45L || !identical(unique(results$run_id), check$fresh_pair_run) ||
      anyNA(results[c("trait1", "trait2", "between", "within", "between_minus_within")]) ||
      any(results$trait1 == results$trait2) ||
      anyDuplicated(paste(pmin(results$trait1, results$trait2),
                          pmax(results$trait1, results$trait2)))) {
    stop("The fresh pairs and fit checks do not identify the same completed fit. ",
         restart, call. = FALSE)
  }
  labels <- unique(c(results$trait1, results$trait2))
  if (length(trait_pair) != 2L || anyDuplicated(trait_pair) ||
      !all(trait_pair %in% labels)) {
    stop("Supply two distinct trait labels from the Dogs trait key.", call. = FALSE)
  }
  hit <- results$trait1 %in% trait_pair & results$trait2 %in% trait_pair
  stopifnot(sum(hit) == 1L)
  results[hit, c("engine", "trait1", "trait2", "between", "within", "between_minus_within")]
}
