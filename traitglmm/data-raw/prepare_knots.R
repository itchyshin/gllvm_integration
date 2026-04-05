## Prepare the red knot dataset for the traitglmm package.
## Run this script once to generate data/knots.rda.
## Requires: readr, dplyr, usethis

library(readr)
library(dplyr)

raw <- readr::read_csv(
  here::here("data/bird/knot_data.csv"),
  show_col_types = FALSE
)

# Drop spurious index column if present
if ("...1" %in% names(raw)) raw <- select(raw, -`...1`)

# Safe squeezing to avoid boundary logit values
squeeze01 <- function(x, eps = 0.001) pmin(pmax(x, eps), 1 - eps)

knots <- raw |>
  mutate(
    RNR       = factor(RNR),
    year      = factor(year),
    replicate = factor(replicate),
    sex       = factor(sex),
    age       = factor(age),
    diet      = factor(diet),
    obs_ID    = interaction(RNR, year, replicate, drop = TRUE, sep = "_")
  ) |>
  mutate(
    obs_ID = factor(obs_ID),
    activity_logit    = qlogis(squeeze01(activity)),
    feeding_logit     = qlogis(squeeze01(feeding)),
    exploration_logit = qlogis(squeeze01(exploration))
  )

redknots <- knots
usethis::use_data(redknots, overwrite = TRUE)
