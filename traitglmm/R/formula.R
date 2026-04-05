# Internal formula builder for glmmTMB.

# Build the glmmTMB formula for a two-level model with generalised column names.
#
# Fixed part:   response ~ 0 + trait_col
# Random part:  rr() + diag() at each level when d > 0,
#               diag() only when d = 0.
#
# @param response_col  Name of the response column.
# @param trait_col     Name of the trait factor column.
# @param individual_col Name of the between-individual grouping column.
# @param observation_col Name of the within-individual grouping column.
# @param d_B           Between-individual latent rank.
# @param d_W           Within-individual latent rank.
# @param fixed_extra   Optional one-sided formula for additional fixed effects.
.make_formula <- function(
    response_col,
    trait_col,
    individual_col,
    observation_col,
    d_B,
    d_W,
    fixed_extra = NULL
) {
  fixed_part <- paste0(response_col, " ~ 0 + ", trait_col)

  if (!is.null(fixed_extra)) {
    extra_rhs <- deparse(fixed_extra[[2]])
    fixed_part <- paste(fixed_part, "+", extra_rhs)
  }

  re_B <- if (d_B == 0) {
    paste0("diag(0 + ", trait_col, " | ", individual_col, ")")
  } else {
    paste0(
      "rr(0 + ", trait_col, " | ", individual_col, ", d = ", d_B, ") + ",
      "diag(0 + ", trait_col, " | ", individual_col, ")"
    )
  }

  re_W <- if (d_W == 0) {
    paste0("diag(0 + ", trait_col, " | ", observation_col, ")")
  } else {
    paste0(
      "rr(0 + ", trait_col, " | ", observation_col, ", d = ", d_W, ") + ",
      "diag(0 + ", trait_col, " | ", observation_col, ")"
    )
  }

  stats::as.formula(paste(fixed_part, "+", re_B, "+", re_W))
}
