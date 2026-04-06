#' Summarise a fitted gllvm2lev model
#'
#' Extracts and presents key model parameters: fixed-effect coefficients
#' (trait intercepts) with standard errors, covariance and correlation matrices
#' at both between-individual and within-individual levels, repeatability per
#' trait, and communality per trait at each level.
#'
#' @param object A `gllvm2lev` object from [fit_twolevel()].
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
#' @return An object of class `"summary.gllvm2lev"` containing:
#' \describe{
#'   \item{`coef_table`}{Fixed-effect coefficient table with Estimate, Std.Error,
#'     z value, and Pr(>|z|).}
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
#'     sub-lists for each derived quantity.}
#' }
#'
#' @export
summary.gllvm2lev <- function(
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

  # Full coefficient table with SE
  coef_table <- tryCatch({
    smry <- summary(object$fit)
    smry$coefficients$cond
  }, error = function(e) NULL)

  coefficients   <- glmmTMB::fixef(object$fit)$cond
  repeatability  <- .compute_repeatability(cov_obj$Sigma_B_hat, cov_obj$Sigma_W_hat)
  communality_B  <- .compute_communality(cov_obj$Lambda_B_hat, cov_obj$Sigma_B_hat)
  communality_W  <- .compute_communality(cov_obj$Lambda_W_hat, cov_obj$Sigma_W_hat)

  out <- list(
    coef_table    = coef_table,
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

  structure(out, class = "summary.gllvm2lev")
}

# Helper to print a quantity with optional CI columns
.print_quantity_table <- function(vals, ci_obj, trait_names, digits, label) {
  if (is.null(vals)) {
    cat("  (not available)\n")
    return(invisible(NULL))
  }
  if (!is.null(ci_obj)) {
    tbl <- data.frame(
      estimate = round(vals, digits),
      lower    = round(ci_obj$lower, digits),
      upper    = round(ci_obj$upper, digits),
      row.names = trait_names
    )
    print(tbl)
  } else {
    print(round(vals, digits))
  }
}

# Helper to print correlation matrix with CI for off-diagonal elements
.print_cor_with_ci <- function(R, ci_obj, digits) {
  if (is.null(R)) {
    cat("  (not available)\n")
    return(invisible(NULL))
  }
  print(round(R, digits))
  if (!is.null(ci_obj)) {
    cat("  Off-diagonal CIs:\n")
    idx <- which(lower.tri(R), arr.ind = TRUE)
    if (nrow(idx) > 0) {
      tbl <- data.frame(
        row      = rownames(R)[idx[, 1]],
        col      = colnames(R)[idx[, 2]],
        estimate = round(ci_obj$estimate[idx], digits),
        lower    = round(ci_obj$lower[idx], digits),
        upper    = round(ci_obj$upper[idx], digits)
      )
      rownames(tbl) <- NULL
      print(tbl)
    }
  }
}

#' @export
print.summary.gllvm2lev <- function(x, digits = 3, ...) {
  cat("== gllvm2lev model summary ==\n")
  cat("Traits:", x$n_traits, " | d_B:", x$d_B, " | d_W:", x$d_W, "\n")
  cat("AIC:", round(x$AIC, 2), " BIC:", round(x$BIC, 2),
      " logLik:", round(x$logLik, 2), "\n")
  cat("pdHess:", if (is.na(x$pdHess)) "NA" else x$pdHess, "\n\n")

  cat("-- Fixed effects (trait intercepts) --\n")
  if (!is.null(x$coef_table)) {
    printCoefmat(x$coef_table, digits = digits, signif.stars = TRUE,
                 na.print = "NA", cs.ind = 1:2, tst.ind = 3, has.Pvalue = TRUE)
  } else {
    print(round(x$coefficients, digits))
  }

  ci <- x$ci

  cat("\n-- Repeatability --\n")
  .print_quantity_table(
    x$repeatability,
    if (!is.null(ci)) ci$repeatability else NULL,
    x$trait_names, digits, "repeatability"
  )

  cat("\n-- Communality (between level) --\n")
  .print_quantity_table(
    x$communality_B,
    if (!is.null(ci)) ci$communality_B else NULL,
    x$trait_names, digits, "communality_B"
  )

  cat("\n-- Communality (within level) --\n")
  .print_quantity_table(
    x$communality_W,
    if (!is.null(ci)) ci$communality_W else NULL,
    x$trait_names, digits, "communality_W"
  )

  cat("\n-- Correlation matrix (between level) --\n")
  .print_cor_with_ci(x$R_B, if (!is.null(ci)) ci$R_B else NULL, digits)

  cat("\n-- Correlation matrix (within level) --\n")
  .print_cor_with_ci(x$R_W, if (!is.null(ci)) ci$R_W else NULL, digits)

  if (!is.null(ci)) {
    cat("\n-- Bootstrap info --\n")
    cat("  Successful replicates:", ci$n_boot_ok,
        " | Confidence level:", ci$level, "\n")
  }

  invisible(x)
}

#' Convert a summary.gllvm2lev object to a tidy data frame
#'
#' Returns a long-format tibble suitable for publication tables.
#'
#' @param x A `summary.gllvm2lev` object.
#' @param ... Ignored.
#'
#' @return A tibble with columns: `trait`, `level`, `quantity`, `estimate`,
#'   and optionally `std_error`, `z_value`, `p_value`, `lower`, `upper`.
#' @export
as.data.frame.summary.gllvm2lev <- function(x, ...) {
  rows <- list()
  trait_names <- x$trait_names
  ci <- x$ci

  # Fixed effects
  if (!is.null(x$coef_table)) {
    ct <- x$coef_table
    n_fe <- nrow(ct)
    rows[[length(rows) + 1]] <- tibble::tibble(
      trait     = rownames(ct),
      level     = rep(NA_character_, n_fe),
      quantity  = "fixed_effect",
      estimate  = ct[, "Estimate"],
      std_error = ct[, "Std. Error"],
      z_value   = ct[, "z value"],
      p_value   = ct[, "Pr(>|z|)"],
      lower     = rep(NA_real_, n_fe),
      upper     = rep(NA_real_, n_fe)
    )
  }

  # Repeatability
  if (!is.null(x$repeatability)) {
    ci_rep <- if (!is.null(ci)) ci$repeatability else NULL
    n_t <- length(trait_names)
    rows[[length(rows) + 1]] <- tibble::tibble(
      trait     = trait_names,
      level     = rep(NA_character_, n_t),
      quantity  = "repeatability",
      estimate  = as.numeric(x$repeatability),
      std_error = rep(NA_real_, n_t),
      z_value   = rep(NA_real_, n_t),
      p_value   = rep(NA_real_, n_t),
      lower     = if (!is.null(ci_rep)) ci_rep$lower else rep(NA_real_, n_t),
      upper     = if (!is.null(ci_rep)) ci_rep$upper else rep(NA_real_, n_t)
    )
  }

  # Communality at each level
  for (lv in c("B", "W")) {
    comm <- if (lv == "B") x$communality_B else x$communality_W
    ci_comm <- if (!is.null(ci)) ci[[paste0("communality_", lv)]] else NULL
    if (!is.null(comm)) {
      n_t <- length(trait_names)
      rows[[length(rows) + 1]] <- tibble::tibble(
        trait     = trait_names,
        level     = lv,
        quantity  = "communality",
        estimate  = as.numeric(comm),
        std_error = rep(NA_real_, n_t),
        z_value   = rep(NA_real_, n_t),
        p_value   = rep(NA_real_, n_t),
        lower     = if (!is.null(ci_comm)) ci_comm$lower else rep(NA_real_, n_t),
        upper     = if (!is.null(ci_comm)) ci_comm$upper else rep(NA_real_, n_t)
      )
    }
  }

  # Correlations (off-diagonal pairs)
  for (lv in c("B", "W")) {
    R <- if (lv == "B") x$R_B else x$R_W
    ci_R <- if (!is.null(ci)) ci[[paste0("R_", lv)]] else NULL
    if (!is.null(R)) {
      idx <- which(lower.tri(R), arr.ind = TRUE)
      n_pairs <- nrow(idx)
      rn <- if (!is.null(rownames(R))) rownames(R) else trait_names
      cn <- if (!is.null(colnames(R))) colnames(R) else trait_names
      if (n_pairs > 0) {
        rows[[length(rows) + 1]] <- tibble::tibble(
          trait     = paste(rn[idx[, 1]], cn[idx[, 2]], sep = " x "),
          level     = lv,
          quantity  = "correlation",
          estimate  = R[idx],
          std_error = rep(NA_real_, n_pairs),
          z_value   = rep(NA_real_, n_pairs),
          p_value   = rep(NA_real_, n_pairs),
          lower     = if (!is.null(ci_R)) ci_R$lower[idx] else rep(NA_real_, n_pairs),
          upper     = if (!is.null(ci_R)) ci_R$upper[idx] else rep(NA_real_, n_pairs)
        )
      }
    }
  }

  dplyr::bind_rows(rows)
}

#' Confidence intervals for a gllvm2lev model
#'
#' Computes parametric bootstrap confidence intervals for derived quantities.
#'
#' @param object A `gllvm2lev` object from [fit_twolevel()].
#' @param parm Which quantity: `"repeatability"`, `"communality_B"`,
#'   `"communality_W"`, `"R_B"`, `"R_W"`, `"Sigma_B"`, `"Sigma_W"`, or
#'   `"all"` (default).
#' @param level Confidence level. Default 0.95.
#' @param n_boot Number of bootstrap replicates. Default 500.
#' @param seed Optional integer seed.
#' @param parallel Logical; use parallel processing? Default `FALSE`.
#' @param n_cores Number of cores for parallel bootstrap.
#' @param ... Ignored.
#'
#' @return A list with `estimate`, `lower`, `upper` for the requested quantity.
#'   For vector quantities, each is a named numeric vector. For matrix
#'   quantities, each is a matrix.
#' @export
confint.gllvm2lev <- function(
    object,
    parm     = "all",
    level    = 0.95,
    n_boot   = 500,
    seed     = NULL,
    parallel = FALSE,
    n_cores  = NULL,
    ...
) {
  parm <- match.arg(parm, c("all", "repeatability", "communality_B",
                             "communality_W", "R_B", "R_W", "Sigma_B", "Sigma_W"))

  ci <- .parametric_bootstrap(
    object   = object,
    n_boot   = n_boot,
    level    = level,
    seed     = seed,
    parallel = parallel,
    n_cores  = n_cores
  )

  if (parm == "all") return(ci)
  ci[[parm]]
}

#' Plot a summary.gllvm2lev object
#'
#' Produces correlation heatmaps for both levels.
#' For richer plots, use `plot()` on the fitted `gllvm2lev` object directly.
#'
#' @param x A `summary.gllvm2lev` object.
#' @param ... Ignored.
#'
#' @return Invisibly returns `x`.
#' @export
plot.summary.gllvm2lev <- function(x, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install ggplot2 for plotting: install.packages('ggplot2')", call. = FALSE)
  }

  trait_names <- x$trait_names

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
