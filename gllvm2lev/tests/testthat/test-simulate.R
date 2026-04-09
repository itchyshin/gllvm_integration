test_that("simulate_twolevel returns expected structure", {
  sim <- simulate_twolevel(
    n_individuals = 20, n_repeats = 3, n_traits = 4,
    d_B = 1, d_W = 1, seed = 1
  )

  expect_named(sim, c("dat_wide", "dat_long", "truth"))
  expect_s3_class(sim$dat_long, "data.frame")
  expect_named(sim$dat_long, c("ID", "repeats", "obs_ID", "trait", "value"),
               ignore.order = TRUE)
  expect_equal(nrow(sim$dat_long), 20 * 3 * 4)
})

test_that("simulate_twolevel truth Sigma_B is positive definite", {
  sim <- simulate_twolevel(20, 3, 4, d_B = 1, d_W = 1, seed = 2)
  expect_true(tryCatch(!inherits(chol(sim$truth$Sigma_B), "try-error"), error = function(e) FALSE))
  expect_true(tryCatch(!inherits(chol(sim$truth$Sigma_W), "try-error"), error = function(e) FALSE))
})

test_that("simulate_twolevel with d_B = 0 returns zero-column Lambda_B", {
  sim <- simulate_twolevel(20, 3, 4, d_B = 0, d_W = 1, seed = 3)
  expect_equal(ncol(sim$truth$Lambda_B), 0)
  expect_equal(sim$truth$communality_B, rep(0, 4), ignore_attr = TRUE)
})

test_that("simulate_twolevel repeatability is approximately correct", {
  sim <- simulate_twolevel(200, 10, 4, d_B = 1, d_W = 1,
                           repeatability = 0.5, seed = 99)
  rep_true <- sim$truth$repeatability
  expect_true(all(rep_true > 0.2 & rep_true < 0.8))
})
