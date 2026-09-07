repeatability <- utils::read.csv("analysis/results/red_knots_repeatability.csv")
communality <- utils::read.csv("analysis/results/red_knots_communalities.csv")

# The accepted engines agree to the shown precision; use gllvmTMB labels without
# the `trait` prefix for a reader-facing plot.
r <- subset(repeatability, engine == "gllvmTMB")
c <- subset(communality, engine == "gllvmTMB" & tier == "B")
r <- r[match(c$trait, r$trait), ]
values <- rbind(repeatability = r$repeatability, communality_B = c$communality)
colnames(values) <- c$trait

grDevices::png("tutorial/figures/red-knot-repeatability-communality.png",
               width = 1500, height = 760, res = 150)
old <- graphics::par(mar = c(7, 4.3, 2.4, 0.7), family = "sans")
on.exit({ graphics::par(old); grDevices::dev.off() }, add = TRUE)
bp <- graphics::barplot(values, beside = TRUE, ylim = c(0, 1),
  col = c("#3a8792", "#d88c32"), border = NA,
  ylab = "proportion")
graphics::abline(h = seq(0, 1, .2), col = "grey90", lwd = 1)
graphics::legend("topright", legend = c("repeatability", "B communality"),
  fill = c("#3a8792", "#d88c32"), bty = "n")
