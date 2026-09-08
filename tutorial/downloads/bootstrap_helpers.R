#!/usr/bin/env Rscript

# Shared structural extraction and bootstrap helpers.  The rr()/diag()
# components are identified from glmmTMB's declared block metadata, never from
# the numerical size of their off-diagonal elements.

`%||%` <- function(x, y) if (is.null(x)) y else x

unwrap_glmm_fit <- function(x) {
  if (is.list(x) && !inherits(x, "glmmTMB") && "fit" %in% names(x)) x$fit else x
}

block_code <- function(x) {
  code <- attr(x, "blockCode")
  label <- names(code)[1L] %||% ""
  if (!label %in% c("rr", "diag")) stop("Unrecognised glmmTMB covariance block metadata.", call. = FALSE)
  label
}

normalise_trait_matrix <- function(x, traits) {
  x <- as.matrix(x)
  labels <- sub("^trait", "", rownames(x))
  if (is.null(labels) || !setequal(labels, traits)) {
    stop("Covariance block trait labels do not match the frozen trait set.", call. = FALSE)
  }
  x <- x[match(traits, labels), match(traits, labels), drop = FALSE]
  dimnames(x) <- list(traits, traits)
  x
}

# The source of the declared W diagonal is part of the frozen specification,
# not something inferred from an estimated covariance.  Red knots use an
# explicit diag() W block; the dogs and charr formulations use trait-specific
# Gaussian dispersion, which must enter exactly once.
declared_w_unique_source <- function(dataset) {
  source <- c(red_knots = "diag", dogs = "dispersion", charr = "dispersion")[[dataset]]
  if (is.null(source)) stop("No declared W unique-variance source for dataset: ", dataset, call. = FALSE)
  source
}

declared_glmm_matrices <- function(fit, dataset, traits) {
  if (!inherits(fit, "glmmTMB")) stop("Expected a glmmTMB fit.", call. = FALSE)
  vc <- glmmTMB::VarCorr(fit)$cond
  ans <- list()
  for (tier in c("individual", "occasion")) {
    block_names <- names(vc)[sub("\\.[0-9]+$", "", names(vc)) == tier]
    if (!length(block_names)) stop("Missing declared covariance tier: ", tier, call. = FALSE)
    codes <- vapply(vc[block_names], block_code, character(1))
    rr_names <- block_names[codes == "rr"]
    diag_names <- block_names[codes == "diag"]
    short <- if (identical(tier, "individual")) "B" else "W"
    if (length(rr_names) != 1L) stop("Expected exactly one declared rr() block for ", tier, call. = FALSE)
    shared <- normalise_trait_matrix(vc[[rr_names]], traits)
    use_dispersion_w <- identical(tier, "occasion") && identical(declared_w_unique_source(dataset), "dispersion")
    if (use_dispersion_w) {
      if (length(diag_names) != 0L) {
        stop(dataset, " W target must use dispersion once, without a diag() W block.", call. = FALSE)
      }
      log_sd <- glmmTMB::fixef(fit)$disp
      wanted <- paste0("trait", traits)
      if (length(log_sd) != length(traits) || anyDuplicated(names(log_sd)) || !setequal(names(log_sd), wanted)) {
        stop(dataset, " dispersion coefficients do not identify every frozen trait exactly once.", call. = FALSE)
      }
      unique <- diag(exp(log_sd[match(wanted, names(log_sd))])^2, nrow = length(traits))
      dimnames(unique) <- list(traits, traits)
    } else {
      if (length(diag_names) != 1L) stop("Expected exactly one declared diag() block for ", tier, call. = FALSE)
      unique <- normalise_trait_matrix(vc[[diag_names]], traits)
    }
    ans[[paste0(short, "__shared")]] <- shared
    ans[[paste0(short, "__unique")]] <- unique
    ans[[paste0(short, "__total")]] <- shared + unique
  }
  ans
}

matrix_validation <- function(mats, declared_rank = 1L, tolerance = 1e-8) {
  required <- c("B__shared", "B__unique", "B__total", "W__shared", "W__unique", "W__total")
  if (!setequal(names(mats), required)) stop("Unexpected covariance matrix set.", call. = FALSE)
  rows <- lapply(required, function(name) {
    x <- mats[[name]]
    sym <- max(abs(x - t(x)))
    eig <- suppressWarnings(min(eigen((x + t(x)) / 2, symmetric = TRUE, only.values = TRUE)$values))
    tier <- sub("__.*$", "", name); part <- sub("^.*__", "", name)
    shared <- mats[[paste0(tier, "__shared")]]
    shared_eigen <- eigen((shared + t(shared)) / 2, symmetric = TRUE)
    retained <- which(shared_eigen$values > tolerance)
    lambda <- if (length(retained)) shared_eigen$vectors[, retained, drop = FALSE] %*% diag(sqrt(shared_eigen$values[retained]), nrow = length(retained)) else matrix(0, nrow(shared), 0L)
    loading_reconstruction <- if (length(retained)) max(abs(shared - lambda %*% t(lambda))) else max(abs(shared))
    unique <- mats[[paste0(tier, "__unique")]]
    data.frame(matrix = name, tier = tier, part = part, finite = all(is.finite(x)), max_asymmetry = sym, min_eigenvalue = eig,
      declared_rank = declared_rank, shared_effective_rank = length(retained), shared_loading_reconstruction_max_abs = loading_reconstruction,
      unique_min_diagonal = min(diag(unique)), near_zero_unique_component = min(diag(unique)) < 1e-6,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rec <- vapply(c("B", "W"), function(tier) {
    max(abs(mats[[paste0(tier, "__total")]] - mats[[paste0(tier, "__shared")]] - mats[[paste0(tier, "__unique")]]))
  }, numeric(1))
  out$reconstruction_max_abs <- c(rec[["B"]], rec[["B"]], rec[["B"]], rec[["W"]], rec[["W"]], rec[["W"]])
  out$ok <- out$finite & out$max_asymmetry <= tolerance & out$min_eigenvalue >= -tolerance & out$reconstruction_max_abs <= tolerance &
    out$shared_effective_rank <= out$declared_rank & out$shared_loading_reconstruction_max_abs <= tolerance
  list(ok = all(out$ok), rows = out)
}

glmm_health <- function(fit, mats = NULL) {
  gradient <- tryCatch(max(abs(fit$obj$gr(fit$fit$par))), error = function(e) NA_real_)
  objective <- fit$fit$objective %||% NA_real_
  hessian_computed <- !is.null(fit$sdr) && !is.null(fit$sdr$pdHess)
  pd_hessian <- isTRUE(fit$sdr$pdHess)
  min_variance <- if (is.null(mats)) NA_real_ else min(vapply(mats[c("B__total", "W__total")], function(x) min(diag(x)), numeric(1)))
  list(
    optimizer = fit$fit$method %||% "glmmTMB-default", convergence = fit$fit$convergence %||% NA_integer_,
    convergence_message = fit$fit$message %||% "", objective = objective,
    objective_finite = is.finite(objective), max_gradient = gradient, gradient_finite = is.finite(gradient),
    hessian_computed = hessian_computed, pd_hessian = pd_hessian, min_total_variance = min_variance,
    boundary_status = if (is.finite(min_variance) && min_variance < 1e-6) "near_zero_total_variance" else "none"
  )
}

draw_mvn <- function(n, sigma) {
  sigma <- (sigma + t(sigma)) / 2
  ev <- eigen(sigma, symmetric = TRUE)
  if (min(ev$values) < -1e-8) stop("Explicit generator received non-PSD covariance.", call. = FALSE)
  z <- matrix(stats::rnorm(n * ncol(sigma)), nrow = n, ncol = ncol(sigma))
  # Rows are observations, so cov(Z A) = A' A.  A must be sqrt(D) V',
  # rather than V sqrt(D), to recover V D V'.
  z %*% diag(sqrt(pmax(ev$values, 0)), nrow = length(ev$values)) %*% t(ev$vectors)
}

covariance_recovery_check <- function(draws, target, multiplier = 8, tolerance = 1e-10) {
  if (!is.matrix(draws) || nrow(draws) < 3L) stop("Need at least three draws for covariance recovery.", call. = FALSE)
  target <- (target + t(target)) / 2
  empirical <- stats::cov(draws)
  n <- nrow(draws)
  # Normal-theory standard error for a sample covariance, used as a
  # size-aware guard for a finite generated set of groups/occasions.
  se <- sqrt((outer(diag(target), diag(target)) + target^2) / (n - 1L))
  allowed <- multiplier * se + tolerance
  delta <- abs(empirical - target)
  list(
    match = all(is.finite(empirical)) && all(delta <= allowed),
    empirical = empirical, max_abs_error = max(delta),
    max_standardized_error = max(delta / allowed), max_allowed_error = max(allowed)
  )
}

simulate_explicit_gaussian <- function(reference_fit, mats, traits) {
  frame <- reference_fit$frame
  x <- stats::model.matrix(reference_fit, component = "cond")
  beta <- glmmTMB::fixef(reference_fit)$cond
  if (!identical(colnames(x), names(beta))) stop("Frozen fixed-effect design no longer aligns with coefficients.", call. = FALSE)
  trait <- as.character(frame$trait)
  if (!all(trait %in% traits)) stop("Frozen response rows do not identify the requested traits.", call. = FALSE)
  individuals <- unique(as.character(frame$individual)); occasions <- unique(as.character(frame$occasion))
  b <- draw_mvn(length(individuals), mats$B__total); w <- draw_mvn(length(occasions), mats$W__total)
  i <- match(as.character(frame$individual), individuals); s <- match(as.character(frame$occasion), occasions); t <- match(trait, traits)
  out <- frame
  out$value <- as.numeric(x %*% beta) + b[cbind(i, t)] + w[cbind(s, t)]
  b_signal <- min(apply(b, 2L, stats::var)); w_signal <- min(apply(w, 2L, stats::var))
  if (!is.finite(b_signal) || !is.finite(w_signal) || b_signal <= 1e-12 || w_signal <= 1e-12)
    stop("Explicit simulation lacks fresh B/W variation.", call. = FALSE)
  b_recovery <- covariance_recovery_check(b, mats$B__total)
  w_recovery <- covariance_recovery_check(w, mats$W__total)
  # Finite groups/occasions are an ordinary random draw from the Gaussian
  # bootstrap target. Recovery is retained as a diagnostic, never used to
  # reject or redraw a dataset (which would truncate the generator).
  list(data = out, b_signal = b_signal, w_signal = w_signal, b_recovery = b_recovery, w_recovery = w_recovery,
       generator = "explicit_gaussian_B_plus_W")
}

seed_text <- function(seed) paste(seed, collapse = ";")

lecyuer_seeds <- function(n, master_seed = 20260907L) {
  RNGkind("L'Ecuyer-CMRG")
  set.seed(master_seed)
  state <- .Random.seed
  out <- vector("list", n)
  for (i in seq_len(n)) {
    out[[i]] <- state
    state <- parallel::nextRNGStream(state)
  }
  out
}

frozen_dataset_seed_table <- function(datasets, replicates_per_dataset = 2000L, master_seed = 20260907L) {
  RNGkind("L'Ecuyer-CMRG")
  set.seed(master_seed)
  state <- .Random.seed; rows <- vector("list", length(datasets) * replicates_per_dataset); k <- 1L
  for (dataset in datasets) for (replicate in seq_len(replicates_per_dataset)) {
    rows[[k]] <- data.frame(dataset = dataset, replicate = replicate, seed = seed_text(state), rng_kind = "L'Ecuyer-CMRG", stringsAsFactors = FALSE)
    state <- parallel::nextRNGStream(state); k <- k + 1L
  }
  do.call(rbind, rows)
}

target_rows <- function(mats, dataset, replicate, attempt_id, seed) {
  rows <- list(); k <- 1L
  append_matrix <- function(metric, tier, x) {
    z <- as.data.frame(as.table(x), stringsAsFactors = FALSE)
    names(z) <- c("trait_row", "trait_col", "estimate")
    z$dataset <- dataset; z$replicate <- replicate; z$attempt_id <- attempt_id; z$seed <- seed
    z$metric <- metric; z$tier <- tier
    z[, c("dataset", "replicate", "attempt_id", "seed", "metric", "tier", "trait_row", "trait_col", "estimate")]
  }
  for (tier in c("B", "W")) {
    total <- mats[[paste0(tier, "__total")]]
    rows[[k]] <- append_matrix("covariance", tier, total); k <- k + 1L
    rows[[k]] <- append_matrix("correlation", tier, stats::cov2cor(total)); k <- k + 1L
    c2 <- diag(mats[[paste0(tier, "__shared")]]) / diag(total)
    rows[[k]] <- data.frame(dataset = dataset, replicate = replicate, attempt_id = attempt_id, seed = seed,
      metric = paste0("c2", tier), tier = tier, trait_row = names(c2), trait_col = names(c2), estimate = as.numeric(c2), stringsAsFactors = FALSE); k <- k + 1L
  }
  repeatability <- diag(mats$B__total) / (diag(mats$B__total) + diag(mats$W__total))
  rows[[k]] <- data.frame(dataset = dataset, replicate = replicate, attempt_id = attempt_id, seed = seed,
    metric = "repeatability", tier = "B_over_B_plus_W", trait_row = names(repeatability), trait_col = names(repeatability), estimate = as.numeric(repeatability), stringsAsFactors = FALSE); k <- k + 1L
  contrast <- stats::cov2cor(mats$B__total) - stats::cov2cor(mats$W__total)
  rows[[k]] <- append_matrix("correlation_contrast_B_minus_W", "B_minus_W", contrast)
  do.call(rbind, rows)
}

check_target_ranges <- function(targets, tolerance = 1e-8) {
  correlations <- targets$estimate[targets$metric == "correlation"]
  contrasts <- targets$estimate[targets$metric == "correlation_contrast_B_minus_W"]
  repeatability <- targets$estimate[targets$metric == "repeatability"]
  c2 <- targets$estimate[grepl("^c2[BW]$", targets$metric)]
  all(is.finite(targets$estimate)) && all(abs(correlations) <= ifelse(length(correlations), 1 + tolerance, Inf)) &&
    all(abs(contrasts) <= ifelse(length(contrasts), 2 + tolerance, Inf)) &&
    all(repeatability >= -tolerance & repeatability <= 1 + tolerance) && all(c2 >= -tolerance & c2 <= 1 + tolerance)
}
