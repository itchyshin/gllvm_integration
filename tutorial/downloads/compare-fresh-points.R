# Run after the charr and ten-score dog point-fit scripts, from the bundle root.
source("tutorial/downloads/charr/read-fresh-fit.R")
gallery <- "tutorial/downloads/figure-gallery/data"

read_table <- function(directory, file) {
  path <- file.path(directory, file)
  if (!file.exists(path)) stop("Missing ", path, ". See Report and reproduce.")
  read.csv(path)
}

charr <- read_teaching_fit("charr", engine = "glmmTMB")$point_results
dogs <- read_teaching_fit("dogs", engine = "glmmTMB")$point_results
charr_saved <- read_table(gallery, "charr-correlations.csv")
dog_comm <- read_table(gallery, "dogs-figure4-communalities.csv")
dog_rep <- read_table(gallery, "dogs-figure4-repeatability.csv")

charr <- subset(charr, level == "Between fish")
dogs <- subset(dogs, level == "Between dogs" & engine == "glmmTMB")
charr_saved <- subset(charr_saved, level == "Between fish" &
                        trait_1 == "Distance" & trait_2 == "Exit time")
dog_comm <- subset(dog_comm, level == "Between dogs" & trait == "Energy")
dog_rep <- subset(dog_rep, trait == "Energy")
stopifnot(all(vapply(list(charr, dogs, charr_saved, dog_comm, dog_rep),
                     nrow, integer(1)) == 1L))
result <- data.frame(
  quantity = c("Between-fish distance-exit time correlation",
               "Between-dog energy communality", "Energy repeatability"),
  fresh = c(charr$distance_exit_correlation, dogs$energy_communality,
            dogs$energy_repeatability),
  fresh_fit_passes = c(charr$fit_passes_numerical_screen,
                       rep(dogs$fit_passes_teaching_screen, 2L)),
  archived = c(charr_saved$correlation, dog_comm$estimate, dog_rep$estimate)
)
result$fresh_minus_archived <- result$fresh - result$archived
print(result, row.names = FALSE)
