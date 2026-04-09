#' Fit a two-level factor-analytic mixed model
#'
#' Fits a hierarchical model with between-individual and within-individual
#' covariance structures using glmmTMB as the backend. Each covariance matrix
#' is decomposed as `Sigma = Lambda Lambda' + S`, where `Lambda` is a
#' `T x d` loading matrix (capturing shared latent structure) and `S` is a
#' diagonal uniqueness matrix.
#'
#' @param data A data frame in long format: one row per trait-observation
#'   combination.
#' @param response Name of the response column (character scalar).
#' @param trait Name of the trait factor column (character scalar). This column
#'   must be a factor or coercible to one.
#' @param individual Name of the between-individual grouping column.
#' @param observation Name of the within-individual grouping column (i.e., the
#'   unique observation ID, not the repeat index).
#' @param fixed Optional one-sided formula for additional fixed effects, e.g.
#'   `~ temperature + sex`. Default `NULL` (trait intercepts only).
#' @param d_B Between-individual latent rank. Use `0` for a diagonal-only
#'   covariance at the between level.
#' @param d_W Within-individual latent rank. Use `0` for a diagonal-only
#'   covariance at the within level.
#' @param REML Logical; use REML estimation (default `TRUE`). Set to `FALSE`
#'   when comparing models with different fixed effects or when passing the
#'   result to `select_rank()`.
#' @param control A `glmmTMBControl` object. Defaults to generous iteration
#'   limits.
#' @param ... Additional arguments passed to [glmmTMB::glmmTMB()].
#'
#' @return An object of class `"gllvm2lev"`, which is a list containing:
#'   \describe{
#'     \item{`fit`}{The raw `glmmTMB` model object.}
#'     \item{`d_B`, `d_W`}{Latent ranks used.}
#'     \item{`trait_names`}{Ordered trait names.}
#'     \item{`individual_var`}{Name of the between-individual grouping column.}
#'     \item{`observation_var`}{Name of the within-individual grouping column.}
#'     \item{`response_var`}{Name of the response column.}
#'     \item{`trait_var`}{Name of the trait column.}
#'     \item{`call`}{The matched call.}
#'   }
#'
#' @seealso [summary.gllvm2lev()], [select_rank()], [check_convergence()]
#'
#' @importFrom stats AIC BIC logLik simulate printCoefmat
#' @importFrom graphics plot
#' @importFrom glmmTMB glmmTMB glmmTMBControl fixef VarCorr
#' @importFrom dplyr bind_rows arrange filter mutate select all_of
#' @importFrom tibble tibble
#' @importFrom MASS mvrnorm
#'
#' @examples
#' \dontrun{
#' dat <- simulate_twolevel(n_individuals = 50, n_repeats = 4, n_traits = 4,
#'                          d_B = 1, d_W = 1, seed = 1)
#' fit <- fit_twolevel(dat$dat_long, response = "value", trait = "trait",
#'                     individual = "ID", observation = "obs_ID",
#'                     d_B = 1, d_W = 1)
#' summary(fit)
#' }
#' @export
fit_twolevel <- function(
    data,
    response,
    trait,
    individual,
    observation,
    fixed    = NULL,
    d_B      = 1,
    d_W      = 1,
    REML     = TRUE,
    control  = glmmTMB::glmmTMBControl(
      optCtrl = list(iter.max = 1e4, eval.max = 1e4)
    ),
    ...
) {
  cl <- match.call()

  # Input checks
  stopifnot(is.data.frame(data))
  for (col in c(response, trait, individual, observation)) {
    if (!col %in% names(data)) {
      stop("Column '", col, "' not found in data.", call. = FALSE)
    }
  }
  stopifnot(is.numeric(d_B), length(d_B) == 1, d_B >= 0)
  stopifnot(is.numeric(d_W), length(d_W) == 1, d_W >= 0)
  d_B <- as.integer(d_B)
  d_W <- as.integer(d_W)

  # Ensure trait is a factor so glmmTMB builds the correct contrasts
  if (!is.factor(data[[trait]])) {
    data[[trait]] <- factor(data[[trait]])
  }
  trait_names <- levels(data[[trait]])

  fml <- .make_formula(
    response_col    = response,
    trait_col       = trait,
    individual_col  = individual,
    observation_col = observation,
    d_B             = d_B,
    d_W             = d_W,
    fixed_extra     = fixed
  )

  fit <- try(
    glmmTMB::glmmTMB(
      formula     = fml,
      data        = data,
      REML        = REML,
      dispformula = ~ 0,
      control     = control,
      ...
    ),
    silent = TRUE
  )

  if (inherits(fit, "try-error")) {
    stop("glmmTMB failed: ", as.character(fit), call. = FALSE)
  }

  structure(
    list(
      fit             = fit,
      d_B             = d_B,
      d_W             = d_W,
      trait_names     = trait_names,
      individual_var  = individual,
      observation_var = observation,
      response_var    = response,
      trait_var       = trait,
      call            = cl
    ),
    class = "gllvm2lev"
  )
}

#' @export
print.gllvm2lev <- function(x, ...) {
  cat("A gllvm2lev model\n")
  cat("  Traits    :", length(x$trait_names), "(", paste(x$trait_names, collapse = ", "), ")\n")
  cat("  d_B       :", x$d_B, "\n")
  cat("  d_W       :", x$d_W, "\n")
  pdh <- .extract_pdHess(x$fit)
  cat("  pdHess    :", if (is.na(pdh)) "unknown" else pdh, "\n")
  invisible(x)
}

#' @export
logLik.gllvm2lev <- function(object, ...) stats::logLik(object$fit, ...)

#' @export
AIC.gllvm2lev <- function(object, ...) stats::AIC(object$fit, ...)

#' @export
BIC.gllvm2lev <- function(object, ...) stats::BIC(object$fit, ...)

#' @export
coef.gllvm2lev <- function(object, ...) {
  fe <- glmmTMB::fixef(object$fit)$cond
  fe
}

#' Check convergence of a gllvm2lev fit
#'
#' Summarises pdHess and maximum absolute gradient as simple diagnostics.
#'
#' @param fit A `gllvm2lev` object.
#'
#' @return Invisibly returns a list with `pdHess` (logical), `max_grad`
#'   (numeric), and `converged` (logical). Prints a human-readable summary.
#' @export
check_convergence <- function(fit) {
  stopifnot(inherits(fit, "gllvm2lev"))

  pdh <- .extract_pdHess(fit$fit)

  grads <- tryCatch(
    fit$fit$sdr$gradient.fixed,
    error = function(e) NULL
  )
  max_grad <- if (!is.null(grads)) max(abs(grads)) else NA_real_

  converged <- isTRUE(pdh) && (is.na(max_grad) || max_grad < 0.01)

  status <- if (converged) {
    "CONVERGED"
  } else if (isTRUE(pdh)) {
    "BORDERLINE (pdHess TRUE but large gradient)"
  } else {
    "FAILED (pdHess FALSE or missing)"
  }

  cat("Convergence status:", status, "\n")
  cat("  pdHess  :", if (is.na(pdh)) "NA" else pdh, "\n")
  cat("  max|grad|:", if (is.na(max_grad)) "NA" else round(max_grad, 6), "\n")

  invisible(list(pdHess = pdh, max_grad = max_grad, converged = converged))
}

#' Compare multiple gllvm2lev fits by information criteria
#'
#' @param fits A named list of `gllvm2lev` objects.
#' @param criterion `"BIC"` (default) or `"AIC"`.
#'
#' @return A tibble with one row per model, sorted by the chosen criterion.
#' @export
compare_models <- function(fits, criterion = c("BIC", "AIC")) {
  criterion <- match.arg(criterion)
  stopifnot(is.list(fits), length(fits) > 0)
  if (is.null(names(fits))) names(fits) <- paste0("model", seq_along(fits))

  rows <- lapply(seq_along(fits), function(i) {
    f <- fits[[i]]
    stopifnot(inherits(f, "gllvm2lev"))
    tibble::tibble(
      model  = names(fits)[i],
      d_B    = f$d_B,
      d_W    = f$d_W,
      logLik = as.numeric(stats::logLik(f$fit)),
      AIC    = stats::AIC(f$fit),
      BIC    = stats::BIC(f$fit),
      pdHess = .extract_pdHess(f$fit)
    )
  })

  out <- dplyr::bind_rows(rows)
  out <- dplyr::arrange(out, .data[[criterion]])
  out
}
