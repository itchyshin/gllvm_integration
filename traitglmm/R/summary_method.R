#' Summarise a fitted traitglmm model
#'
#' Extracts and presents key model parameters: fixed-effect coefficients
#' (trait intercepts), covariance and correlation matrices at both
#' between-individual and within-individual levels, repeatability per trait,
#' and communality per trait at each level.
#'
#' @param object A `traitglmm` object from [fit_twolevel()].
#' @param ci Logical; compute parametric bootstrap 95% confidence intervals?
#'   Default `FALSE`.
#' @param n_boot Number of bootstrap replicates when `ci = TRUE`. Default 500.
#' @param level Confidence level. Default 0.95.
#' @param seed Optional integer seed for reproducibility.
#' @param parallel Logical; use parallel processing for bootstrap? Default
#'   `FALSE`.
#' @param n_cores Number of cores for parallel bootstrap. Default uses half
#'   of available cores.
#' @param ... Ignored.
#'
#' @return An object of class `"summary.traitglmm"` containing:
#' \describe{
#'   \item{`coefficients`}{Named vector of fixed-effect estimates.}
#'   \item{`Sigma_B`, `Sigma_W`}{Between- and within-level covariance matrices.}
#'   \item{`R_B`, `R_W`}{Between- and within-level correlation matrices.}
#'   \item{`Lambda_B`, `Lambda_W`}{Loading matrices.}
#'   \item{`repeatability`}{Named vector of trait-level repeatabilities.}
#'   \item{`communality_B`, `communality_W`}{Named vectors of communalities.}
#'   \item{`d_B`, `d_W`}{Latent ranks.}
#'   \item{`n_traits`}{Number of traits.}
#'   \item{`AIC`, `BIC`, `logLik`}{Fit statistics.}
#'   \item{`pdHess`}{Convergence indicator.}
#'   \item{`ci`}{If `ci = TRUE`, a list with `estimate`, `lower`, `upper`
#'     sub-lists for each quantity above.}
#' }
#'
#' @export
summary.traitglmm <- function(
    object,
    ci       = FALSE,
    n_boot   = 500,
    level    = 0.95,
    seed     = NULL,
    parallel = FALSE,
    n_cores  = NULL,
    ...
) {
  cov_obj <- .extract_covariance(
    fit_obj         = object$fit,
    d_B             = object$d_B,
    d_W             = object$d_W,
    individual_var  = object$individual_var,
    observation_var = object$observation_var,
    trait_names     = object$trait_names
  )

  coefficients   <- glmmTMB::fixef(object$fit)$cond
  repeatability  <- .compute_repeatability(cov_obj$Sigma_B_hat, cov_obj$Sigma_W_hat)
  communality_B  <- .compute_communality(cov_obj$Lambda_B_hat, cov_obj$Sigma_B_hat)
  communality_W  <- .compute_communality(cov_obj$Lambda_W_hat, cov_obj$Sigma_W_hat)

  out <- list(
    coefficients  = coefficients,
    Sigma_B       = cov_obj$Sigma_B_hat,
    Sigma_W       = cov_obj$Sigma_W_hat,
    R_B           = cov_obj$R_B_hat,
    R_W           = cov_obj$R_W_hat,
    Lambda_B      = cov_obj$Lambda_B_hat,
    Lambda_W      = cov_obj$Lambda_W_hat,
    repeatability = repeatability,
    communality_B = communality_B,
    communality_W = communality_W,
    d_B           = object$d_B,
    d_W           = object$d_W,
    n_traits      = length(object$trait_names),
    trait_names   = object$trait_names,
    AIC           = stats::AIC(object$fit),
    BIC           = stats::BIC(object$fit),
    logLik        = as.numeric(stats::logLik(object$fit)),
    pdHess        = .extract_pdHess(object$fit),
    ci            = NULL
  )

  if (ci) {
    out$ci <- .parametric_bootstrap(
      object   = object,
      n_boot   = n_boot,
      level    = level,
      seed     = seed,
      parallel = parallel,
      n_cores  = n_cores
    )
  }

  structure(out, class = "summary.traitglmm")
}

#' @export
print.summary.traitglmm <- function(x, digits = 3, ...) {
  cat("== traitglmm model summary ==\n")
  cat("Traits:", x$n_traits, " | d_B:", x$d_B, " | d_W:", x$d_W, "\n")
  cat("AIC:", round(x$AIC, 2), " BIC:", round(x$BIC, 2),
      " logLik:", round(x$logLik, 2), "\n")
  cat("pdHess:", if (is.na(x$pdHess)) "NA" else x$pdHess, "\n\n")

  cat("-- Fixed effects (trait intercepts) --\n")
  print(round(x$coefficients, digits))

  cat("\n-- Repeatability --\n")
  if (!is.null(x$repeatability)) {
    print(round(x$repeatability, digits))
  } else {
    cat("  (not available)\n")
  }

  cat("\n-- Communality (between level) --\n")
  if (!is.null(x$communality_B)) {
    print(round(x$communality_B, digits))
  } else {
    cat("  (not available)\n")
  }

  cat("\n-- Communality (within level) --\n")
  if (!is.null(x$communality_W)) {
    print(round(x$communality_W, digits))
  } else {
    cat("  (not available)\n")
  }

  cat("\n-- Correlation matrix (between level) --\n")
  if (!is.null(x$R_B)) {
    print(round(x$R_B, digits))
  } else {
    cat("  (not available)\n")
  }

  cat("\n-- Correlation matrix (within level) --\n")
  if (!is.null(x$R_W)) {
    print(round(x$R_W, digits))
  } else {
    cat("  (not available)\n")
  }

  if (!is.null(x$ci)) {
    cat("\n-- Bootstrap CI summary --\n")
    cat("  Repeatability 95% CI:\n")
    ci_rep <- x$ci$repeatability
    if (!is.null(ci_rep)) {
      tbl <- data.frame(
        estimate = round(ci_rep$estimate, digits),
        lower    = round(ci_rep$lower, digits),
        upper    = round(ci_rep$upper, digits)
      )
      print(tbl)
    }
  }

  invisible(x)
}

#' Convert a summary.traitglmm object to a tidy data frame
#'
#' Returns a long-format tibble suitable for publication tables.
#'
#' @param x A `summary.traitglmm` object.
#' @param ... Ignored.
#'
#' @return A tibble with columns: `trait`, `level` (`"B"` or `"W"`),
#'   `quantity` (`"repeatability"`, `"communality"`, or `"covariance"`),
#'   `estimate`, and optionally `lower` and `upper` when CIs were computed.
#' @export
as.data.frame.summary.traitglmm <- function(x, ...) {
  rows <- list()

  trait_names <- x$trait_names

  # Repeatability (level-free; attributed to B for tidiness)
  if (!is.null(x$repeatability)) {
    rows[[length(rows) + 1]] <- tibble::tibble(
      trait    = trait_names,
      level    = "B",
      quantity = "repeatability",
      estimate = as.numeric(x$repeatability)
    )
  }

  # Communality at each level
  for (lv in c("B", "W")) {
    comm <- if (lv == "B") x$communality_B else x$communality_W
    if (!is.null(comm)) {
      rows[[length(rows) + 1]] <- tibble::tibble(
        trait    = trait_names,
        level    = lv,
        quantity = "communality",
        estimate = as.numeric(comm)
      )
    }
  }

  out <- dplyr::bind_rows(rows)

  # Attach CI columns if available
  if (!is.null(x$ci)) {
    ci_rep <- x$ci$repeatability
    if (!is.null(ci_rep)) {
      rep_idx <- out$quantity == "repeatability"
      out$lower[rep_idx] <- ci_rep$lower
      out$upper[rep_idx] <- ci_rep$upper
    }
  }

  out
}

#' Plot a summary.traitglmm object
#'
#' Produces a multi-panel figure showing correlation heatmaps and a
#' dot-and-whisker plot of repeatability and communality (with CI if available).
#'
#' @param x A `summary.traitglmm` object.
#' @param ... Ignored.
#'
#' @return Invisibly returns `x`.
#' @export
plot.summary.traitglmm <- function(x, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install ggplot2 for plotting: install.packages('ggplot2')", call. = FALSE)
  }

  trait_names <- x$trait_names
  n           <- length(trait_names)

  # Helper: melt a correlation matrix to long format
  melt_cor <- function(R, level_label) {
    if (is.null(R)) return(NULL)
    idx  <- which(lower.tri(R, diag = TRUE), arr.ind = TRUE)
    tibble::tibble(
      row   = trait_names[idx[, 1]],
      col   = trait_names[idx[, 2]],
      value = R[idx],
      level = level_label
    )
  }

  cor_dat <- dplyr::bind_rows(
    melt_cor(x$R_B, "Between"),
    melt_cor(x$R_W, "Within")
  )

  if (nrow(cor_dat) == 0) {
    message("No correlation matrices available to plot.")
    return(invisible(x))
  }

  p_heat <- ggplot2::ggplot(
    cor_dat,
    ggplot2::aes(x = .data$col, y = .data$row, fill = .data$value)
  ) +
    ggplot2::geom_tile() +
    ggplot2::geom_text(ggplot2::aes(label = round(.data$value, 2)), size = 3) +
    ggplot2::scale_fill_gradient2(
      low = "steelblue", mid = "white", high = "firebrick",
      midpoint = 0, limits = c(-1, 1), name = "r"
    ) +
    ggplot2::facet_wrap(~level) +
    ggplot2::labs(x = NULL, y = NULL, title = "Correlation matrices") +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

  print(p_heat)
  invisible(x)
}
