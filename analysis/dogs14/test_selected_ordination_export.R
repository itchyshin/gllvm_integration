#!/usr/bin/env Rscript

# Read-only checks of selected-fit provenance and aggregate loading exports.
root <- normalizePath(getwd(), mustWork = TRUE)
res <- file.path(root, "analysis", "dogs14", "results")
loadings <- utils::read.csv(file.path(res, "model_canonical_loadings.csv"), stringsAsFactors = FALSE)
shared <- utils::read.csv(file.path(res, "ordination_shared_covariance_matrices.csv"), stringsAsFactors = FALSE)
source <- utils::read.csv(file.path(res, "ordination_source_manifest.csv"), stringsAsFactors = FALSE)
ranks <- utils::read.csv(file.path(res, "rank_grid_refined.csv"), stringsAsFactors = FALSE)
attempts <- utils::read.csv(file.path(res, "refinement_attempts.csv"), stringsAsFactors = FALSE)

stopifnot(all(c("B1_W1", "B3_W3") %in% loadings$model))
stopifnot(identical(sort(unique(loadings$tier)), c("B", "W")))
stopifnot(all(c("model", "tier", "axis", "trait", "loading", "shared_eigenvalue") %in% names(loadings)))
stopifnot(!any(grepl("dog_id|individual_id|occasion_id|score_coordinate|fitted_score", names(loadings), ignore.case = TRUE)))

resolve_path <- function(model, route) {
  grid <- list.files(file.path(root, "analysis", "cache", "dogs14"),
                     pattern = "^grid-", full.names = TRUE)
  grid <- grid[dir.exists(grid)]
  stopifnot(length(grid) == 1L)
  if (route == "first_pass") return(file.path(grid, paste0(model, ".fit.rds")))
  ref <- attempts[attempts$candidate == model & attempts$fit_healthy, , drop = FALSE]
  declared_route <- paste0(ref$route, "_seed", ref$seed, "_jitter",
                           format(ref$jitter_sd, scientific = FALSE, trim = TRUE))
  ref <- ref[declared_route == route, , drop = FALSE]
  stopifnot(nrow(ref) == 1L,
            identical(ref$input_fit_md5,
                      unname(tools::md5sum(file.path(grid, paste0(model, ".fit.rds"))))))
  label <- paste0(model, "-", gsub("_", "-", route))
  paths <- list.files(dirname(grid), pattern = paste0("^", label, "[.]fit[.]rds$"),
                      recursive = TRUE, full.names = TRUE)
  stopifnot(length(paths) == 1L)
  paths[[1L]]
}

for (model in c("B1_W1", "B3_W3")) {
  row <- source[source$model == model, , drop = FALSE]
  rank <- ranks[ranks$candidate == model, , drop = FALSE]
  stopifnot(nrow(row) == 1L, nrow(rank) == 1L, isTRUE(rank$fit_healthy))
  stopifnot(identical(row$selected_route, rank$selected_route))
  path <- resolve_path(model, row$selected_route)
  stopifnot(file.exists(path), identical(unname(tools::md5sum(path)), row$fit_file_md5))
  for (tier in c("B", "W")) {
    d <- if (tier == "B") rank$d_B else rank$d_W
    l <- loadings[loadings$model == model & loadings$tier == tier, , drop = FALSE]
    m <- shared[shared$model == model & shared$tier == tier, , drop = FALSE]
    stopifnot(length(unique(l$axis)) == d, length(unique(l$trait)) == 14L)
    traits <- unique(l$trait)
    L <- matrix(NA_real_, nrow = length(traits), ncol = d,
                dimnames = list(traits, as.character(seq_len(d))))
    for (j in seq_len(d)) {
      z <- l[l$axis == j, , drop = FALSE]
      L[match(z$trait, traits), j] <- z$loading
    }
    S <- matrix(NA_real_, nrow = length(traits), ncol = length(traits),
                dimnames = list(traits, traits))
    S[cbind(match(m$trait_row, traits), match(m$trait_col, traits))] <- m$estimate
    stopifnot(all(is.finite(L)), all(is.finite(S)),
              max(abs(L %*% t(L) - S)) < 1e-8)
  }
}

cat("ORDINATION EXPORT CHECKS PASSED\n")
