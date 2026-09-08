repeatability <- utils::read.csv("analysis/results/red_knots_repeatability.csv")
communality <- utils::read.csv("analysis/results/red_knots_communalities.csv")

# The accepted engines agree to the shown precision; use gllvmTMB labels without
# the `trait` prefix for a reader-facing plot.
r <- subset(repeatability, engine == "gllvmTMB")
c <- subset(communality, engine == "gllvmTMB" & tier == "B")
r <- r[match(c$trait, r$trait), ]
plot_data <- rbind(
  data.frame(trait = c$trait, quantity = "Repeatability", proportion = r$repeatability),
  data.frame(trait = c$trait, quantity = "B communality", proportion = c$communality)
)
trait_labels <- c(
  mass = "body mass",
  gizzard = "gizzard mass",
  BMR_W = "basal metabolic rate",
  exploration = "exploration"
)
plot_data$trait <- factor(
  unname(trait_labels[plot_data$trait]),
  levels = unname(trait_labels[c$trait])
)
plot_data$quantity <- factor(plot_data$quantity,
                             levels = c("Repeatability", "B communality"))
p <- ggplot2::ggplot(plot_data, ggplot2::aes(trait, proportion, fill = quantity)) +
  ggplot2::geom_hline(yintercept = seq(0, 1, .2), colour = "grey90") +
  ggplot2::geom_col(position = ggplot2::position_dodge(width = .8), width = .72) +
  ggplot2::scale_fill_manual(values = c("#3a8792", "#d88c32")) +
  ggplot2::scale_y_continuous(limits = c(0, 1), expand = ggplot2::expansion(mult = c(0, .03))) +
  ggplot2::labs(x = NULL, y = "Proportion", fill = NULL) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1),
                 legend.position = "top")
output <- "tutorial/figures/red-knot-repeatability-communality.png"
ggplot2::ggsave(output, p, width = 10, height = 5.1, dpi = 150)
ggplot2::ggsave(sub("\\.png$", ".pdf", output), p, width = 10, height = 5.1)
