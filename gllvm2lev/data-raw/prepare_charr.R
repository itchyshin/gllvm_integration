## Prepare the arctic charr dataset for the gllvm2lev package.
## Run this script once to generate data/charr.rda.
## Requires: readxl, dplyr, lubridate, usethis

library(readxl)
library(dplyr)
library(lubridate)

raw <- readxl::read_excel(
  here::here("data/fish/Data.xlsx")
)

safe_log  <- function(x) log(pmax(x, .Machine$double.eps))
safe_log1p <- function(x) log1p(pmax(x, 0))

charr <- raw |>
  mutate(
    ID        = factor(Indiv),
    obs_ID    = factor(seq_len(nrow(raw))),
    Treatment = factor(Treatment),
    Morph     = factor(Morph),
    Replicate = as.integer(Round),
    Tmean     = as.numeric(Tmean),
    logW            = safe_log(W),
    logDtot         = safe_log(Dtot),
    logVelocity     = safe_log(Velocity),
    logExit         = safe_log1p(Exit.time),
    Ang.vel         = as.numeric(Ang.vel),
    logCenter_dur   = safe_log1p(Center.duration),
    logShelter_dur  = safe_log1p(Shelter.duration)
  ) |>
  select(
    ID, obs_ID, Treatment, Morph, Replicate, Tmean,
    logW, TL, FL, logDtot, logVelocity, logExit, Ang.vel,
    logCenter_dur, logShelter_dur
  )

usethis::use_data(charr, overwrite = TRUE)
