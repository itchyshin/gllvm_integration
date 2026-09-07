make_preview <- function(input, traits, output, title) {
  dat <- readRDS(input)
  grDevices::png(output, width = 1500, height = 760, res = 150)
  old <- graphics::par(mfrow = c(2, 2), mar = c(4.0, 4.0, 2.8, 0.7),
                       family = "sans")
  on.exit({ graphics::par(old); grDevices::dev.off() }, add = TRUE)
  for (trait in traits) {
    graphics::hist(dat[[trait]], breaks = "FD", col = "#7db5b8", border = "white",
                   main = trait, xlab = "prepared, centred and scaled value",
                   ylab = "records")
    graphics::abline(v = 0, lty = 2, col = "#a95728", lwd = 2)
  }
  graphics::mtext(title, side = 3, outer = TRUE, line = -1.2, font = 2)
}

make_preview("analysis/cache/red_knots_analysis.rds",
             c("mass", "gizzard", "BMR_W", "exploration"),
             "tutorial/figures/red-knot-input-preview.png",
             "Red-knot prepared response distributions")
make_preview("analysis/cache/charr_analysis.rds",
             c("log1p_Velocity", "Exit.time", "log_Ang.vel"),
             "tutorial/figures/charr-input-preview.png",
             "Arctic charr prepared response distributions")
