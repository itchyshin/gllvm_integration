#' Plot a fitted gllvm2lev model
#'
#' Produces a variety of visualisations for a two-level factor-analytic model.
#'
#' @param x A `gllvm2lev` object from [fit_twolevel()].
#' @param type Character; which plot:
#'   \describe{
#'     \item{`"correlation"`}{Combined heatmap with upper triangle = between,
#'       lower triangle = within. Use `level` to show one level only.}
#'     \item{`"ordination"`}{Static trait loading biplot from Lambda matrices.
#'       Adapts to d: 1D = points along axis, 2D = biplot with arrows.
#'       Use `dims` when d >= 3.}
#'     \item{`"integration"`}{Dot-and-whisker of repeatability, communality_B,
#'       communality_W per trait. Includes bootstrap CIs when available.}
#'     \item{`"variance"`}{Stacked bars decomposing total variance into
#'       shared-B, unique-B, shared-W, unique-W per trait.}
#'     \item{`"loadings"`}{Heatmap of Lambda_B and/or Lambda_W.}
#'     \item{`"diagnostics"`}{Residual diagnostic plots via DHARMa.}
#'     \item{`"ordination_interactive"`}{Interactive plotly ordination.
#'       Supports 2D and 3D.}
#'   }
#' @param level `"both"` (default), `"B"`, or `"W"`. Controls which level(s)
#'   to display.
#' @param ci Logical; overlay bootstrap CIs where applicable? Default `TRUE`
#'   if CIs were computed.
#' @param dims Integer vector selecting which latent dimensions to plot for
#'   ordination types. Default `c(1, 2)` for 2D, `c(1, 2, 3)` for 3D.
#' @param summary_obj Optional pre-computed `summary.gllvm2lev` object
#'   (avoids recomputation).
#' @param ... Additional arguments passed to plotting functions.
#'
#' @return A ggplot or plotly object (invisibly for diagnostics).
#' @export
plot.gllvm2lev <- function(
    x,
    type        = c("correlation", "ordination", "integration", "variance",
                     "loadings", "diagnostics", "ordination_interactive"),
    level       = c("both", "B", "W"),
    ci          = TRUE,
    dims        = NULL,
    summary_obj = NULL,
    ...
) {
  type  <- match.arg(type)
  level <- match.arg(level)

  if (is.null(summary_obj)) {
    summary_obj <- summary(x)
  }

  switch(type,
    correlation            = .plot_correlation(summary_obj, level),
    ordination             = .plot_ordination(summary_obj, level, dims),
    integration            = .plot_integration(summary_obj, ci),
    variance               = .plot_variance(summary_obj),
    loadings               = .plot_loadings(summary_obj, level),
    diagnostics            = .plot_diagnostics(x),
    ordination_interactive = .plot_ordination_interactive(summary_obj, level, dims)
  )
}


# ---- Correlation heatmap ----

.plot_correlation <- function(s, level) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install ggplot2: install.packages('ggplot2')", call. = FALSE)
  }

  tn <- s$trait_names
  n  <- length(tn)

  if (level == "both" && !is.null(s$R_B) && !is.null(s$R_W)) {
    # Combined: upper tri = between, lower tri = within, diagonal = 1
    combined <- matrix(NA_real_, n, n, dimnames = list(tn, tn))
    combined[upper.tri(combined)] <- s$R_B[upper.tri(s$R_B)]
    combined[lower.tri(combined)] <- s$R_W[lower.tri(s$R_W)]
    diag(combined) <- 1

    idx <- which(!is.na(combined), arr.ind = TRUE)
    dat <- data.frame(
      row   = factor(tn[idx[, 1]], levels = rev(tn)),
      col   = factor(tn[idx[, 2]], levels = tn),
      value = combined[idx],
      stringsAsFactors = FALSE
    )

    p <- ggplot2::ggplot(dat, ggplot2::aes(x = .data$col, y = .data$row, fill = .data$value)) +
      ggplot2::geom_tile(colour = "grey90") +
      ggplot2::geom_text(ggplot2::aes(label = round(.data$value, 2)), size = 3) +
      ggplot2::scale_fill_gradient2(
        low = "steelblue", mid = "white", high = "firebrick",
        midpoint = 0, limits = c(-1, 1), name = "r"
      ) +
      ggplot2::labs(
        x = NULL, y = NULL,
        title = "Correlation matrix",
        subtitle = "Upper triangle = between | Lower triangle = within"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
    return(p)
  }

  # Single level
  R <- if (level == "B") s$R_B else s$R_W
  if (is.null(R)) {
    message("No correlation matrix at level ", level)
    return(invisible(NULL))
  }
  lbl <- if (level == "B") "Between" else "Within"

  idx <- which(lower.tri(R, diag = TRUE), arr.ind = TRUE)
  dat <- data.frame(
    row   = factor(tn[idx[, 1]], levels = rev(tn)),
    col   = factor(tn[idx[, 2]], levels = tn),
    value = R[idx]
  )

  ggplot2::ggplot(dat, ggplot2::aes(x = .data$col, y = .data$row, fill = .data$value)) +
    ggplot2::geom_tile(colour = "grey90") +
    ggplot2::geom_text(ggplot2::aes(label = round(.data$value, 2)), size = 3) +
    ggplot2::scale_fill_gradient2(
      low = "steelblue", mid = "white", high = "firebrick",
      midpoint = 0, limits = c(-1, 1), name = "r"
    ) +
    ggplot2::labs(x = NULL, y = NULL, title = paste(lbl, "correlation matrix")) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}


# ---- Ordination (static) ----

.plot_ordination <- function(s, level, dims) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install ggplot2: install.packages('ggplot2')", call. = FALSE)
  }

  levels_to_plot <- if (level == "both") c("B", "W") else level
  plots <- list()

  for (lv in levels_to_plot) {
    Lambda <- if (lv == "B") s$Lambda_B else s$Lambda_W
    d      <- if (lv == "B") s$d_B else s$d_W
    lbl    <- if (lv == "B") "Between" else "Within"

    if (d == 0 || is.null(Lambda) || ncol(Lambda) == 0) {
      message("d_", lv, " = 0: no ordination at ", tolower(lbl), " level.")
      next
    }

    if (is.null(dims)) {
      dims_use <- seq_len(min(d, 2))
    } else {
      dims_use <- dims[dims <= d]
      if (length(dims_use) == 0) {
        message("Requested dims exceed d_", lv, " = ", d)
        next
      }
    }

    if (length(dims_use) == 1) {
      # 1D ordination
      dat <- data.frame(
        trait = rownames(Lambda),
        loading = Lambda[, dims_use[1]],
        y = 0,
        stringsAsFactors = FALSE
      )

      p <- ggplot2::ggplot(dat, ggplot2::aes(x = .data$loading, y = .data$y)) +
        ggplot2::geom_segment(
          ggplot2::aes(xend = .data$loading, yend = 0),
          x = 0, y = 0, arrow = ggplot2::arrow(length = ggplot2::unit(0.15, "cm")),
          colour = "grey30"
        ) +
        ggplot2::geom_hline(yintercept = 0, colour = "grey70") +
        ggplot2::geom_vline(xintercept = 0, colour = "grey70", linetype = "dashed") +
        ggplot2::labs(
          x = paste0("Latent dimension ", dims_use[1]),
          y = NULL,
          title = paste(lbl, "level: 1D ordination")
        ) +
        ggplot2::theme_minimal() +
        ggplot2::theme(
          axis.text.y = ggplot2::element_blank(),
          axis.ticks.y = ggplot2::element_blank()
        )

      if (requireNamespace("ggrepel", quietly = TRUE)) {
        p <- p + ggrepel::geom_text_repel(
          ggplot2::aes(label = .data$trait),
          direction = "y", nudge_y = 0.05, size = 3.5
        )
      } else {
        p <- p + ggplot2::geom_text(
          ggplot2::aes(label = .data$trait),
          vjust = -0.5, size = 3.5
        )
      }

      plots[[lv]] <- p

    } else {
      # 2D ordination (biplot)
      d1 <- dims_use[1]
      d2 <- dims_use[2]
      dat <- data.frame(
        trait = rownames(Lambda),
        x = Lambda[, d1],
        y = Lambda[, d2],
        stringsAsFactors = FALSE
      )

      p <- ggplot2::ggplot(dat, ggplot2::aes(x = .data$x, y = .data$y)) +
        ggplot2::geom_segment(
          ggplot2::aes(xend = .data$x, yend = .data$y),
          x = 0, y = 0,
          arrow = ggplot2::arrow(length = ggplot2::unit(0.2, "cm")),
          colour = "grey30", linewidth = 0.6
        ) +
        ggplot2::geom_hline(yintercept = 0, colour = "grey80", linetype = "dashed") +
        ggplot2::geom_vline(xintercept = 0, colour = "grey80", linetype = "dashed") +
        ggplot2::coord_equal() +
        ggplot2::labs(
          x = paste0("Latent dimension ", d1),
          y = paste0("Latent dimension ", d2),
          title = paste(lbl, "level: trait loading biplot")
        ) +
        ggplot2::theme_minimal()

      if (requireNamespace("ggrepel", quietly = TRUE)) {
        p <- p + ggrepel::geom_text_repel(
          ggplot2::aes(label = .data$trait), size = 3.5,
          point.padding = ggplot2::unit(0.3, "lines")
        )
      } else {
        p <- p + ggplot2::geom_text(
          ggplot2::aes(label = .data$trait), vjust = -0.5, size = 3.5
        )
      }

      plots[[lv]] <- p
    }
  }

  if (length(plots) == 0) return(invisible(NULL))
  if (length(plots) == 1) return(plots[[1]])

  # Print both panels
  for (nm in names(plots)) print(plots[[nm]])
  invisible(plots)
}


# ---- Integration indices (dot-and-whisker) ----

.plot_integration <- function(s, show_ci) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install ggplot2: install.packages('ggplot2')", call. = FALSE)
  }

  tn <- s$trait_names
  ci <- s$ci

  rows <- list()

  if (!is.null(s$repeatability)) {
    ci_rep <- if (show_ci && !is.null(ci)) ci$repeatability else NULL
    rows[[length(rows) + 1]] <- data.frame(
      trait    = tn,
      index    = "Repeatability",
      estimate = as.numeric(s$repeatability),
      lower    = if (!is.null(ci_rep)) ci_rep$lower else NA_real_,
      upper    = if (!is.null(ci_rep)) ci_rep$upper else NA_real_,
      stringsAsFactors = FALSE
    )
  }

  if (!is.null(s$communality_B)) {
    ci_cB <- if (show_ci && !is.null(ci)) ci$communality_B else NULL
    rows[[length(rows) + 1]] <- data.frame(
      trait    = tn,
      index    = "Communality (B)",
      estimate = as.numeric(s$communality_B),
      lower    = if (!is.null(ci_cB)) ci_cB$lower else NA_real_,
      upper    = if (!is.null(ci_cB)) ci_cB$upper else NA_real_,
      stringsAsFactors = FALSE
    )
  }

  if (!is.null(s$communality_W)) {
    ci_cW <- if (show_ci && !is.null(ci)) ci$communality_W else NULL
    rows[[length(rows) + 1]] <- data.frame(
      trait    = tn,
      index    = "Communality (W)",
      estimate = as.numeric(s$communality_W),
      lower    = if (!is.null(ci_cW)) ci_cW$lower else NA_real_,
      upper    = if (!is.null(ci_cW)) ci_cW$upper else NA_real_,
      stringsAsFactors = FALSE
    )
  }

  dat <- do.call(rbind, rows)
  # Sort traits by repeatability
  if (!is.null(s$repeatability)) {
    trait_order <- names(sort(s$repeatability, decreasing = TRUE))
    dat$trait <- factor(dat$trait, levels = rev(trait_order))
  } else {
    dat$trait <- factor(dat$trait, levels = rev(tn))
  }
  dat$index <- factor(dat$index, levels = c("Repeatability", "Communality (B)", "Communality (W)"))

  p <- ggplot2::ggplot(dat, ggplot2::aes(
    x = .data$estimate, y = .data$trait,
    colour = .data$index, shape = .data$index
  )) +
    ggplot2::geom_point(size = 3, position = ggplot2::position_dodge(width = 0.5))

  has_ci <- any(!is.na(dat$lower))
  if (has_ci) {
    p <- p + ggplot2::geom_errorbarh(
      ggplot2::aes(xmin = .data$lower, xmax = .data$upper),
      height = 0.2, position = ggplot2::position_dodge(width = 0.5)
    )
  }

  p <- p +
    ggplot2::scale_x_continuous(limits = c(0, 1)) +
    ggplot2::labs(
      x = "Estimate", y = NULL, colour = NULL, shape = NULL,
      title = "Integration indices by trait"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")

  p
}


# ---- Variance decomposition ----

.plot_variance <- function(s) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install ggplot2: install.packages('ggplot2')", call. = FALSE)
  }

  tn <- s$trait_names

  var_B <- if (!is.null(s$Sigma_B)) diag(s$Sigma_B) else rep(0, length(tn))
  var_W <- if (!is.null(s$Sigma_W)) diag(s$Sigma_W) else rep(0, length(tn))
  names(var_B) <- names(var_W) <- tn

  shared_B <- if (!is.null(s$communality_B)) as.numeric(s$communality_B) * var_B else rep(0, length(tn))
  unique_B <- var_B - shared_B
  shared_W <- if (!is.null(s$communality_W)) as.numeric(s$communality_W) * var_W else rep(0, length(tn))
  unique_W <- var_W - shared_W

  dat <- data.frame(
    trait     = rep(tn, 4),
    component = rep(c("Shared (B)", "Unique (B)", "Shared (W)", "Unique (W)"), each = length(tn)),
    variance  = c(shared_B, unique_B, shared_W, unique_W),
    stringsAsFactors = FALSE
  )

  dat$component <- factor(dat$component,
                          levels = c("Shared (B)", "Unique (B)", "Shared (W)", "Unique (W)"))
  dat$trait <- factor(dat$trait, levels = tn)

  ggplot2::ggplot(dat, ggplot2::aes(x = .data$trait, y = .data$variance, fill = .data$component)) +
    ggplot2::geom_col(position = "stack") +
    ggplot2::scale_fill_manual(values = c(
      "Shared (B)" = "#2166AC",
      "Unique (B)" = "#92C5DE",
      "Shared (W)" = "#B2182B",
      "Unique (W)" = "#F4A582"
    )) +
    ggplot2::labs(
      x = NULL, y = "Variance", fill = NULL,
      title = "Variance decomposition by trait"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      legend.position = "bottom"
    )
}


# ---- Loadings heatmap ----

.plot_loadings <- function(s, level) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install ggplot2: install.packages('ggplot2')", call. = FALSE)
  }

  levels_to_plot <- if (level == "both") c("B", "W") else level
  rows <- list()

  for (lv in levels_to_plot) {
    Lambda <- if (lv == "B") s$Lambda_B else s$Lambda_W
    d <- if (lv == "B") s$d_B else s$d_W
    lbl <- if (lv == "B") "Between" else "Within"

    if (d == 0 || is.null(Lambda) || ncol(Lambda) == 0) next

    for (j in seq_len(ncol(Lambda))) {
      rows[[length(rows) + 1]] <- data.frame(
        trait   = rownames(Lambda),
        factor  = paste0("LV", j),
        loading = Lambda[, j],
        level   = lbl,
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(rows) == 0) {
    message("No loadings to plot (d = 0 at selected level).")
    return(invisible(NULL))
  }

  dat <- do.call(rbind, rows)
  dat$trait <- factor(dat$trait, levels = rev(s$trait_names))

  ggplot2::ggplot(dat, ggplot2::aes(x = .data$factor, y = .data$trait, fill = .data$loading)) +
    ggplot2::geom_tile(colour = "grey90") +
    ggplot2::geom_text(ggplot2::aes(label = round(.data$loading, 2)), size = 3) +
    ggplot2::scale_fill_gradient2(
      low = "steelblue", mid = "white", high = "firebrick",
      midpoint = 0, name = "Loading"
    ) +
    ggplot2::facet_wrap(~level) +
    ggplot2::labs(x = "Latent factor", y = NULL, title = "Factor loadings") +
    ggplot2::theme_minimal()
}


# ---- Diagnostics (DHARMa) ----

.plot_diagnostics <- function(x) {
  if (!requireNamespace("DHARMa", quietly = TRUE)) {
    stop("Install DHARMa for diagnostics: install.packages('DHARMa')", call. = FALSE)
  }

  sim_res <- DHARMa::simulateResiduals(x$fit, plot = FALSE)
  graphics::plot(sim_res)
  invisible(sim_res)
}


# ---- Interactive ordination (plotly) ----

.plot_ordination_interactive <- function(s, level, dims) {
  if (!requireNamespace("plotly", quietly = TRUE)) {
    stop("Install plotly: install.packages('plotly')", call. = FALSE)
  }

  levels_to_plot <- if (level == "both") c("B", "W") else level
  plots <- list()

  for (lv in levels_to_plot) {
    Lambda <- if (lv == "B") s$Lambda_B else s$Lambda_W
    d      <- if (lv == "B") s$d_B else s$d_W
    lbl    <- if (lv == "B") "Between" else "Within"

    if (d == 0 || is.null(Lambda) || ncol(Lambda) == 0) {
      message("d_", lv, " = 0: no ordination at ", tolower(lbl), " level.")
      next
    }

    if (is.null(dims)) {
      dims_use <- seq_len(min(d, 3))
    } else {
      dims_use <- dims[dims <= d]
    }

    tn <- rownames(Lambda)

    if (length(dims_use) <= 2) {
      # 2D interactive
      d1 <- dims_use[1]
      d2 <- if (length(dims_use) >= 2) dims_use[2] else 1
      if (length(dims_use) == 1) {
        # 1D: use x-axis only, jitter y
        p <- plotly::plot_ly() |>
          plotly::add_segments(
            x = 0, y = seq_along(tn) * 0,
            xend = Lambda[, d1], yend = rep(0, length(tn)),
            line = list(color = "grey50"),
            showlegend = FALSE
          ) |>
          plotly::add_text(
            x = Lambda[, d1], y = rep(0, length(tn)),
            text = tn, textposition = "top center"
          ) |>
          plotly::layout(
            title = paste(lbl, "level: 1D ordination"),
            xaxis = list(title = paste0("LV", d1)),
            yaxis = list(title = "", showticklabels = FALSE, zeroline = TRUE)
          )
      } else {
        # 2D interactive with arrows
        shapes <- lapply(seq_along(tn), function(i) {
          list(
            type = "line",
            x0 = 0, y0 = 0,
            x1 = Lambda[i, d1], y1 = Lambda[i, d2],
            line = list(color = "grey50", width = 1.5)
          )
        })

        p <- plotly::plot_ly(
          x = Lambda[, d1], y = Lambda[, d2],
          text = tn, type = "scatter", mode = "text+markers",
          textposition = "top center",
          marker = list(size = 6, color = "firebrick"),
          hoverinfo = "text"
        ) |>
          plotly::layout(
            title = paste(lbl, "level: 2D ordination"),
            xaxis = list(title = paste0("LV", d1), zeroline = TRUE),
            yaxis = list(title = paste0("LV", d2), zeroline = TRUE,
                         scaleanchor = "x"),
            shapes = shapes
          )
      }

      plots[[lv]] <- p

    } else {
      # 3D interactive
      d1 <- dims_use[1]; d2 <- dims_use[2]; d3 <- dims_use[3]

      # Trait labels at arrow tips
      p <- plotly::plot_ly(
        x = Lambda[, d1], y = Lambda[, d2], z = Lambda[, d3],
        text = tn, type = "scatter3d", mode = "text+markers",
        textposition = "top center",
        marker = list(size = 4, color = "firebrick"),
        hoverinfo = "text"
      )

      # Add arrows as lines from origin
      for (i in seq_along(tn)) {
        p <- plotly::add_trace(p,
          x = c(0, Lambda[i, d1]),
          y = c(0, Lambda[i, d2]),
          z = c(0, Lambda[i, d3]),
          type = "scatter3d", mode = "lines",
          line = list(color = "grey50", width = 3),
          showlegend = FALSE, hoverinfo = "none"
        )
      }

      p <- plotly::layout(p,
        title = paste(lbl, "level: 3D ordination"),
        scene = list(
          xaxis = list(title = paste0("LV", d1)),
          yaxis = list(title = paste0("LV", d2)),
          zaxis = list(title = paste0("LV", d3))
        )
      )

      plots[[lv]] <- p
    }
  }

  if (length(plots) == 0) return(invisible(NULL))
  if (length(plots) == 1) return(plots[[1]])
  plots
}
