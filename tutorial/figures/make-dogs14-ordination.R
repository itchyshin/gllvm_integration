#!/usr/bin/env Rscript

# Build aggregate trait-loading ordinations only. No dog or occasion scores
# are read, reconstructed, or written by this script.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: Rscript tutorial/figures/make-dogs14-ordination.R model_canonical_loadings.csv output-directory")
}
suppressPackageStartupMessages({
  library(ggplot2)
  library(ggrepel)
  library(plotly)
  library(htmlwidgets)
})

x <- utils::read.csv(args[[1L]], stringsAsFactors = FALSE)
required <- c("model", "tier", "axis", "trait", "loading", "shared_eigenvalue")
if (!all(required %in% names(x)) || anyNA(x[required]) ||
    !all(c("B1_W1", "B3_W3") %in% x$model)) {
  stop("Expected complete aggregate loading exports for B1_W1 and B3_W3.")
}
if (any(grepl("dog_id|individual_id|occasion_id|score_coordinate|fitted_score",
              names(x), ignore.case = TRUE))) {
  stop("Input must not contain dog or occasion score coordinates.")
}
out <- args[[2L]]
dir.create(out, recursive = TRUE, showWarnings = FALSE)

pretty_trait <- function(z) {
  z <- sub("^score_", "", z)
  z <- gsub("_", " ", z)
  tools::toTitleCase(z)
}
short_trait <- function(z) {
  labels <- c(
    "Stranger Directed Aggression" = "Stranger aggression",
    "Owner Directed Aggression" = "Owner aggression",
    "Dog Directed Aggression" = "Dog aggression",
    "Stranger Directed Fear" = "Stranger fear",
    "Dog Directed Fear" = "Dog fear",
    "Nonsocial Fear" = "Nonsocial fear",
    "Touch Sensitivity" = "Touch sensitivity",
    "Attachment Attention Seeking" = "Attachment seeking",
    "Separation Related Problems" = "Separation problems"
  )
  out <- pretty_trait(z)
  hit <- match(out, names(labels))
  out[!is.na(hit)] <- unname(labels[hit[!is.na(hit)]])
  out
}
theme_ordination <- function() {
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#e4e9ed", linewidth = .35),
          axis.title = element_text(face = "bold", colour = "#273746"),
          strip.text = element_text(face = "bold", colour = "#173f5f"),
          plot.title = element_text(face = "bold", colour = "#173f5f"),
          plot.subtitle = element_text(colour = "#455a64"),
          plot.margin = margin(12, 18, 10, 10))
}
save_static <- function(p, stem, width, height) {
  ggsave(file.path(out, paste0(stem, ".pdf")), p,
         width = width, height = height, units = "in", device = cairo_pdf)
  ggsave(file.path(out, paste0(stem, ".png")), p,
         width = width, height = height, units = "in", dpi = 240)
}

# Rank one: one signed loading per score at each level; no invented second axis.
one <- x[x$model == "B1_W1" & x$axis == 1L, ]
one$trait_label <- pretty_trait(one$trait)
one$trait_label <- factor(one$trait_label,
                          levels = unique(one$trait_label[order(one$loading)]))
p1 <- ggplot(one, aes(x = loading, y = trait_label)) +
  geom_vline(xintercept = 0, colour = "#647782", linewidth = .45) +
  geom_segment(aes(x = 0, xend = loading, yend = trait_label),
               colour = "#2d7891", linewidth = .65) +
  geom_point(size = 2.4, colour = "#173f5f") +
  facet_wrap(~tier, ncol = 2, scales = "free_x",
             labeller = as_labeller(c(B = "Between dogs", W = "Within dogs"))) +
  labs(title = "Fourteen-score model: rank one at both levels",
       subtitle = "Trait loading on the single shared axis; signs are display conventions",
       x = "Loading on shared axis 1", y = NULL) +
  theme_ordination() +
  theme(axis.text.y = element_text(size = 9.5), strip.text = element_text(size = 12))
save_static(p1, "dogs14-ordination-11", 9.2, 6.4)

# Rank three: show all three 2-D projections for each level so no fitted axis
# disappears behind a single chosen plane.
three <- x[x$model == "B3_W3" & x$tier %in% c("B", "W"), ]
make_projection <- function(tier, axes) {
  z <- three[three$tier == tier, ]
  a1 <- z[z$axis == axes[[1L]], c("trait", "loading")]
  a2 <- z[z$axis == axes[[2L]], c("trait", "loading")]
  names(a1)[[2L]] <- "x"
  names(a2)[[2L]] <- "y"
  d <- merge(a1, a2, by = "trait", sort = FALSE)
  d$trait_label <- short_trait(d$trait)
  lim <- max(abs(c(d$x, d$y))) * 1.18
  ggplot(d, aes(x = x, y = y)) +
    geom_hline(yintercept = 0, colour = "#88969d", linewidth = .35) +
    geom_vline(xintercept = 0, colour = "#88969d", linewidth = .35) +
    geom_segment(aes(x = 0, y = 0, xend = x, yend = y),
                 colour = "#2d7891", linewidth = .45, alpha = .8) +
    geom_point(size = 1.7, colour = "#173f5f") +
    ggrepel::geom_text_repel(aes(label = trait_label),
      size = 2.6, colour = "#263238", min.segment.length = 0,
      box.padding = .62, point.padding = .32, force = 12,
      force_pull = .2, max.time = 8, max.iter = 100000,
      max.overlaps = Inf, seed = 1403, show.legend = FALSE) +
    coord_equal(xlim = c(-lim, lim), ylim = c(-lim, lim), clip = "off") +
    labs(title = paste0("Fourteen-score model: rank three, ",
                        if (tier == "B") "between dogs" else "within dogs"),
         subtitle = paste("Trait loading coordinates on displayed axes",
                          paste(axes, collapse = " and ")),
         x = paste("Loading on shared axis", axes[[1L]]),
         y = paste("Loading on shared axis", axes[[2L]])) +
    theme_ordination() +
    theme(axis.text = element_text(size = 9.5))
}
for (tier in c("B", "W")) {
  for (axes in list(c(1L, 2L), c(1L, 3L), c(2L, 3L))) {
    p <- make_projection(tier, axes)
    pair <- paste(axes, collapse = "")
    save_static(p, paste0("dogs14-ordination-r3-", tier, "-", pair), 9.2, 8.0)
  }
}

# Optional interactive view: only 14 aggregate trait-loading endpoints per
# level. The dog and occasion score coordinates are deliberately absent.
interactive_view <- function(tier) {
  z <- three[three$tier == tier, ]
  wide <- reshape(z[, c("axis", "trait", "loading")],
                  idvar = "trait", timevar = "axis", direction = "wide")
  names(wide) <- sub("^loading[.]", "axis", names(wide))
  wide$trait_label <- pretty_trait(wide$trait)
  line_data <- do.call(rbind, lapply(seq_len(nrow(wide)), function(i) {
    data.frame(x = c(0, wide$axis1[[i]], NA),
               y = c(0, wide$axis2[[i]], NA),
               z = c(0, wide$axis3[[i]], NA))
  }))
  plotly::plot_ly() |>
    plotly::add_trace(data = line_data, x = ~x, y = ~y, z = ~z,
      type = "scatter3d", mode = "lines", hoverinfo = "skip",
      line = list(color = "#77a9b8", width = 3), showlegend = FALSE) |>
    plotly::add_trace(data = wide, x = ~axis1, y = ~axis2, z = ~axis3,
      type = "scatter3d", mode = "markers+text", text = ~trait_label,
      textposition = "top center", hovertemplate =
        paste0("%{text}<br>Axis 1: %{x:.3f}<br>Axis 2: %{y:.3f}",
               "<br>Axis 3: %{z:.3f}<extra></extra>"),
      marker = list(size = 4, color = "#173f5f"), showlegend = FALSE) |>
    plotly::layout(
      title = list(text = paste("Rank-three", if (tier == "B") "between-dog" else "within-dog",
                                "trait loadings (exploratory)")),
      scene = list(aspectmode = "cube",
        xaxis = list(title = "Shared display axis 1"),
        yaxis = list(title = "Shared display axis 2"),
        zaxis = list(title = "Shared display axis 3")),
      margin = list(l = 0, r = 0, b = 0, t = 60),
      annotations = list(list(text = "Trait loading endpoints only; no dog or occasion scores",
        x = 0.5, y = 0, xref = "paper", yref = "paper", showarrow = FALSE,
        font = list(size = 12))))
}
for (tier in c("B", "W")) {
  widget <- interactive_view(tier)
  htmlwidgets::saveWidget(widget,
    file.path(out, paste0("dogs14-ordination-", tier, "-interactive.html")),
    selfcontained = TRUE, title = paste("Dog trait loading ordination", tier))
}

cat("DOGS14_ORDINATION_FIGURES_PASS\n")
