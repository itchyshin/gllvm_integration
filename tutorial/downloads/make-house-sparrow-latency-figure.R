input <- file.path("data", "Prospective Datasets", "House Sparrows 2023",
                   "1-s2.0-S0376635723000955-mmc1.xlsx")
output <- file.path("tutorial", "figures", "house-sparrow-latencies.png")

object <- readxl::read_excel(input, sheet = "Object")
spatial <- readxl::read_excel(input, sheet = "Spatial")
series <- list(
  `Object: approach` = object$Approach_Time,
  `Object: feeding` = object$Feed_Time,
  `Spatial: entrance` = spatial$Entrance_Latency
)

grDevices::png(output, width = 1800, height = 620, res = 160)
old <- graphics::par(mfrow = c(1, 3), mar = c(4.6, 4.1, 3.1, 0.8),
                     family = "sans")
on.exit({ graphics::par(old); grDevices::dev.off() }, add = TRUE)
for (name in names(series)) {
  x <- series[[name]]
  graphics::hist(x, breaks = seq(0, 3600, by = 300), xlim = c(0, 3600),
                 col = "#7db5b8", border = "white", main = name,
                 xlab = "recorded latency (seconds)", ylab = "records")
  graphics::abline(v = 3600, lwd = 2, lty = 2, col = "#a95728")
  graphics::mtext(sprintf("%d records at 3600", sum(x == 3600, na.rm = TRUE)),
                  side = 3, line = 0.1, cex = 0.8, col = "#7a4218")
}
