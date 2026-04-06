#' Select latent ranks by fitting a grid of candidate models
#'
#' Fits the full Cartesian product of between- and within-individual latent
#' ranks (`0:d_B_max x 0:d_W_max`) and selects the best model by AIC or BIC.
#' Models with `REML = FALSE` are used for comparison.
#'
#' @param data A data frame in long format (same structure as for
#'   [fit_twolevel()]).
#' @param response Name of the response column.
#' @param trait Name of the trait factor column.
#' @param individual Name of the between-individual grouping column.
#' @param observation Name of the within-individual grouping column.
#' @param fixed Optional one-sided formula for additional fixed effects.
#' @param d_B_max Maximum between-individual rank to search. Default 3.
#' @param d_W_max Maximum within-individual rank to search. Default 3.
#' @param criterion Information criterion for selection: `"BIC"` (default)
#'   or `"AIC"`.
#' @param require_pdHess If `TRUE` (default), restrict selection to models with
#'   positive-definite Hessians. If no such models exist, falls back to all
#'   successful fits.
#' @param REML Logical; should be `FALSE` (default) for model comparison.
#' @param parallel Logical; use parallel model fitting? Default `FALSE`.
#' @param n_cores Number of cores for parallel fitting. Default uses half of
#'   available cores.
#' @param verbose Print progress? Default `TRUE`.
#' @param control A `glmmTMBControl` object.
#'
#' @return An object of class `"gllvm2lev_rank_select"` containing:
#' \describe{
#'   \item{`summary`}{A tibble with one row per `(d_B, d_W)` combination.}
#'   \item{`best`}{A one-row tibble for the selected model.}
#'   \item{`d_B_best`, `d_W_best`}{Selected ranks (integer scalars).}
#'   \item{`criterion`}{Criterion used.}
#' }
#'
#' @examples
#' \donttest{
#' sim <- simulate_twolevel(50, 4, 4, d_B = 1, d_W = 1, seed = 1)
#' rs <- select_rank(
#'   sim$dat_long, response = "value", trait = "trait",
#'   individual = "ID", observation = "obs_ID",
#'   d_B_max = 1, d_W_max = 1, verbose = FALSE
#' )
#' rs
#' }
#'
#' @seealso [fit_twolevel()]
#' @export
select_rank <- function(
    data,
    response,
    trait,
    individual,
    observation,
    fixed          = NULL,
    d_B_max        = 3,
    d_W_max        = 3,
    criterion      = c("BIC", "AIC"),
    require_pdHess = TRUE,
    REML           = FALSE,
    parallel       = FALSE,
    n_cores        = NULL,
    verbose        = TRUE,
    control        = glmmTMB::glmmTMBControl(
      optCtrl = list(iter.max = 1e4, eval.max = 1e4)
    )
) {
  criterion <- match.arg(criterion)

  stopifnot(is.data.frame(data))
  for (col in c(response, trait, individual, observation)) {
    if (!col %in% names(data)) stop("Column '", col, "' not found.", call. = FALSE)
  }
  d_B_max <- as.integer(d_B_max)
  d_W_max <- as.integer(d_W_max)

  if (!is.factor(data[[trait]])) data[[trait]] <- factor(data[[trait]])

  rank_grid <- expand.grid(
    d_B = 0:d_B_max,
    d_W = 0:d_W_max,
    KEEP.OUT.ATTRS = FALSE
  )

  if (verbose) {
    message("Fitting ", nrow(rank_grid), " candidate models...")
  }

  # Fit one candidate model; captures errors gracefully.
  fit_one <- function(i) {
    d_B_i <- rank_grid$d_B[i]
    d_W_i <- rank_grid$d_W[i]

    if (verbose) message("  Fitting d_B=", d_B_i, " d_W=", d_W_i, "...")

    fml <- .make_formula(
      response_col    = response,
      trait_col       = trait,
      individual_col  = individual,
      observation_col = observation,
      d_B             = d_B_i,
      d_W             = d_W_i,
      fixed_extra     = fixed
    )

    t0  <- proc.time()[["elapsed"]]
    fit <- try(
      glmmTMB::glmmTMB(
        formula     = fml,
        data        = data,
        REML        = REML,
        dispformula = ~ 0,
        control     = control
      ),
      silent = TRUE
    )
    elapsed <- proc.time()[["elapsed"]] - t0

    if (inherits(fit, "try-error")) {
      return(list(
        d_B = d_B_i, d_W = d_W_i, ok = FALSE,
        elapsed_sec = elapsed,
        AIC = NA_real_, BIC = NA_real_, logLik = NA_real_,
        pdHess = NA, fit = NULL
      ))
    }

    list(
      d_B = d_B_i, d_W = d_W_i, ok = TRUE,
      elapsed_sec = elapsed,
      AIC    = stats::AIC(fit),
      BIC    = stats::BIC(fit),
      logLik = as.numeric(stats::logLik(fit)),
      pdHess = .extract_pdHess(fit),
      fit    = fit
    )
  }

  if (parallel) {
    n_cores <- n_cores %||% max(1L, parallel::detectCores() %/% 2L)
    if (.Platform$OS.type == "windows") {
      cl  <- parallel::makeCluster(n_cores)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      results <- parallel::parLapply(cl, seq_len(nrow(rank_grid)), fit_one)
    } else {
      results <- parallel::mclapply(seq_len(nrow(rank_grid)), fit_one,
                                    mc.cores = n_cores)
    }
  } else {
    results <- lapply(seq_len(nrow(rank_grid)), fit_one)
  }

  fits_tbl <- tibble::tibble(
    d_B         = vapply(results, `[[`, integer(1), "d_B"),
    d_W         = vapply(results, `[[`, integer(1), "d_W"),
    ok          = vapply(results, `[[`, logical(1), "ok"),
    elapsed_sec = vapply(results, `[[`, double(1),  "elapsed_sec"),
    AIC         = vapply(results, `[[`, double(1),  "AIC"),
    BIC         = vapply(results, `[[`, double(1),  "BIC"),
    logLik      = vapply(results, `[[`, double(1),  "logLik"),
    pdHess      = vapply(results, function(r) isTRUE(r$pdHess), logical(1))
  )
  fits_tbl <- dplyr::arrange(fits_tbl, .data[[criterion]])

  best <- .select_best_candidate(fits_tbl, criterion, require_pdHess)

  structure(
    list(
      summary  = fits_tbl,
      best     = best,
      d_B_best = best$d_B,
      d_W_best = best$d_W,
      criterion = criterion
    ),
    class = "gllvm2lev_rank_select"
  )
}

# Pick the best row from a rank-selection summary tibble.
.select_best_candidate <- function(tab, criterion, require_pdHess) {
  cand <- dplyr::filter(tab, .data$ok)
  if (nrow(cand) == 0) stop("No models fitted successfully.", call. = FALSE)

  if (require_pdHess) {
    cand_pd <- dplyr::filter(cand, .data$pdHess)
    if (nrow(cand_pd) > 0) cand <- cand_pd
  }

  cand <- dplyr::arrange(cand, .data[[criterion]])
  cand[1, ]
}

# NULL-coalescing operator (available from R 4.4 but we need R >= 4.1)
`%||%` <- function(x, y) if (is.null(x)) y else x

#' @export
print.gllvm2lev_rank_select <- function(x, ...) {
  cat("Rank selection result\n")
  cat("  Criterion :", x$criterion, "\n")
  cat("  Best d_B  :", x$d_B_best, "\n")
  cat("  Best d_W  :", x$d_W_best, "\n\n")
  cat("Candidate model summary (sorted by", x$criterion, "):\n")
  print(x$summary)
  invisible(x)
}
