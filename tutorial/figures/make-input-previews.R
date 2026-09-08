trait_labels <- c(
  mass = "body mass",
  gizzard = "gizzard mass",
  BMR_W = "basal metabolic rate",
  exploration = "exploration",
  log1p_Velocity = "velocity (log1p)",
  Exit.time = "exit time",
  log_Ang.vel = "angular velocity (log)"
)

make_preview <- function(input, traits, output, title) {
  dat <- readRDS(input)
  columns <- if (length(traits) == 3L) 3L else 2L
  figure_height <- if (length(traits) == 3L) 3.6 else 5.1
  histogram <- utils::stack(dat[traits])
  names(histogram) <- c("value", "trait")
  histogram$trait <- factor(
    unname(trait_labels[as.character(histogram$trait)]),
    levels = unname(trait_labels[traits])
  )
  p <- ggplot2::ggplot(histogram, ggplot2::aes(value)) +
    ggplot2::geom_histogram(bins = 30, fill = "#7db5b8", colour = "white") +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, colour = "#a95728",
                       linewidth = .7) +
    ggplot2::facet_wrap(ggplot2::vars(trait), scales = "free", ncol = columns) +
    ggplot2::labs(x = "Prepared, centred and scaled value", y = "Records",
                  title = title) +
    ggplot2::theme_minimal(base_size = 11)
  ggplot2::ggsave(output, p, width = 10, height = figure_height, dpi = 150)
  ggplot2::ggsave(sub("\\.png$", ".pdf", output), p, width = 10, height = figure_height)
}

make_preview("analysis/cache/red_knots_analysis.rds",
             c("mass", "gizzard", "BMR_W", "exploration"),
             "tutorial/figures/red-knot-input-preview.png",
             "Red-knot prepared response distributions")
make_preview("analysis/cache/charr_analysis.rds",
             c("log1p_Velocity", "Exit.time", "log_Ang.vel"),
             "tutorial/figures/charr-input-preview.png",
             "Arctic charr prepared response distributions")
