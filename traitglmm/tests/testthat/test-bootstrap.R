test_that("parametric bootstrap with n_boot = 5 runs without error", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  s <- summary(fit, ci = TRUE, n_boot = 5, seed = 42)
  expect_false(is.null(s$ci))
  expect_true(s$ci$n_boot_ok > 0)
})

test_that("bootstrap CI lower < upper", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  s <- summary(fit, ci = TRUE, n_boot = 10, seed = 1)
  ci_rep <- s$ci$repeatability
  if (!is.null(ci_rep)) {
    expect_true(all(ci_rep$lower < ci_rep$upper))
  }
})
