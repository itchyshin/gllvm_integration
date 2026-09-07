input <- file.path("data", "Prospective Datasets", "House Sparrows 2023",
                   "1-s2.0-S0376635723000955-mmc1.xlsx")
output <- file.path("tutorial", "figures", "house-sparrow-latencies.png")

object <- readxl::read_excel(input, sheet = "Object")
spatial <- readxl::read_excel(input, sheet = "Spatial")
series <- data.frame(
  panel = rep(c("Object: approach", "Object: feeding", "Spatial: entrance"),
              c(nrow(object), nrow(object), nrow(spatial))),
  latency = c(object$Approach_Time, object$Feed_Time, spatial$Entrance_Latency)
)
series$panel <- factor(series$panel,
                       levels = c("Object: approach", "Object: feeding", "Spatial: entrance"))
annotations <- aggregate(latency ~ panel, series, function(x) sum(x == 3600, na.rm = TRUE))
annotations$label <- sprintf("%d records at 3600", annotations$latency)
p <- ggplot2::ggplot(series, ggplot2::aes(latency)) +
  ggplot2::geom_histogram(breaks = seq(0, 3600, by = 300),
                          fill = "#7db5b8", colour = "white") +
  ggplot2::geom_vline(xintercept = 3600, linewidth = .7, linetype = 2,
                      colour = "#a95728") +
  ggplot2::geom_text(data = annotations, ggplot2::aes(x = Inf, y = Inf, label = label),
                     inherit.aes = FALSE, hjust = 1.08, vjust = 1.5, colour = "#7a4218",
                     size = 3.3) +
  ggplot2::facet_wrap(ggplot2::vars(panel), nrow = 1) +
  ggplot2::scale_x_continuous(limits = c(0, 3600), breaks = seq(0, 3600, 1200)) +
  ggplot2::labs(x = "Recorded latency (seconds)", y = "Records") +
  ggplot2::theme_minimal(base_size = 11)
ggplot2::ggsave(output, p, width = 11.25, height = 3.9, dpi = 160)
ggplot2::ggsave(sub("\\.png$", ".pdf", output), p, width = 11.25, height = 3.9)
