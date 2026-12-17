# From the bundle root, select charr or dogs. With no argument, compare both.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L || (length(args) == 1L && !args %in% c("charr", "dogs"))) {
  stop("Usage: Rscript --vanilla tutorial/downloads/compare-fresh-points.R [charr|dogs]",
       call. = FALSE)
}
source("tutorial/downloads/read-fresh-fit.R")
gallery <- "tutorial/downloads/figure-gallery/data"

read_table <- function(file) {
  path <- file.path(gallery, file)
  if (!file.exists(path)) stop("Missing ", path, ". See Report and reproduce.")
  read.csv(path)
}

read_fresh <- function(example, command) {
  tryCatch(read_teaching_fit(example, engine = "glmmTMB")$point_results,
           error = function(error) {
             stop("Cannot compare the ", example, " fit. ", conditionMessage(error),
                  "\nPrepare that example's data, then run: ", command, call. = FALSE)
           })
}

compare_charr <- function(include_within) {
  path <- "analysis/cache/tutorial-data/charr-five-focal.csv"
  if (!file.exists(path))
    stop("Run tutorial/downloads/charr/fit-charr-five.R before comparing Charr results.")
  fresh <- read.csv(path)
  archived <- subset(read_table("charr-correlations.csv"),
                     trait_1 == "Distance" & trait_2 == "Exit time")
  levels <- c("Between fish", "Within fish")
  stopifnot(nrow(fresh) == 1L, nrow(archived) == 2L, setequal(archived$level, levels),
            all(archived$paired_refits == 383L))
  indices <- seq_len(if (include_within) 2L else 1L)
  data.frame(
    quantity = c("Between-fish distance-exit time correlation",
                 "Within-fish distance-exit time correlation")[indices],
    fresh = c(fresh$between, fresh$within)[indices],
    fresh_fit_passes = TRUE,
    archived = archived$correlation[match(levels, archived$level)][indices]
  )
}

compare_dogs <- function() {
  fresh <- read_fresh("dogs", "Rscript --vanilla tutorial/downloads/dogs-main-ten/fit-dogs-main-ten.R")
  fresh <- subset(fresh, level == "Between dogs" & engine == "glmmTMB")
  communality <- subset(read_table("dogs-figure4-communalities.csv"),
                        level == "Between dogs" & trait == "Energy")
  repeatability <- subset(read_table("dogs-figure4-repeatability.csv"), trait == "Energy")
  stopifnot(nrow(fresh) == 1L, nrow(communality) == 1L, nrow(repeatability) == 1L)
  data.frame(
    quantity = c("Between-dog energy communality", "Energy repeatability"),
    fresh = c(fresh$energy_communality, fresh$energy_repeatability),
    fresh_fit_passes = rep(fresh$fit_passes_teaching_screen, 2L),
    archived = c(communality$estimate, repeatability$estimate)
  )
}

result <- if (!length(args)) {
  rbind(compare_charr(include_within = FALSE), compare_dogs())
} else if (args == "charr") {
  compare_charr(include_within = TRUE)
} else {
  compare_dogs()
}
stopifnot(all(is.finite(result$fresh)), all(is.finite(result$archived)))
result$fresh_minus_archived <- result$fresh - result$archived
print(result, row.names = FALSE)
