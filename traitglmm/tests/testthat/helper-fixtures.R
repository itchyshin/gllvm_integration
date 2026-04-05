# Shared fixture for traitglmm tests.
# Generates a small deterministic dataset and fits a baseline model.

make_small_twolevel_data <- function(seed = 42) {
  simulate_twolevel(
    n_individuals = 30,
    n_repeats     = 4,
    n_traits      = 4,
    d_B           = 1,
    d_W           = 1,
    seed          = seed
  )
}
