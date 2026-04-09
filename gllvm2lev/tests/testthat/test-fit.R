test_that("fit_twolevel returns a gllvm2lev object", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  expect_s3_class(fit, "gllvm2lev")
  expect_true(inherits(fit$fit, "glmmTMB"))
  expect_equal(fit$d_B, 1L)
  expect_equal(fit$d_W, 1L)
  expect_length(fit$trait_names, 4)
})

test_that("fit_twolevel with d_B = 0 succeeds", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 0, d_W = 1
  )
  expect_s3_class(fit, "gllvm2lev")
  expect_equal(fit$d_B, 0L)
})

test_that("fit_twolevel errors on unknown column", {
  sim <- make_small_twolevel_data()
  expect_error(
    fit_twolevel(
      sim$dat_long, response = "NONEXISTENT", trait = "trait",
      individual = "ID", observation = "obs_ID"
    ),
    "not found"
  )
})

test_that("print.gllvm2lev runs without error", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  expect_output(print(fit), "gllvm2lev")
})

test_that("logLik, AIC, BIC delegate to glmmTMB", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  expect_true(is.numeric(as.numeric(logLik(fit))))
  expect_true(is.numeric(AIC(fit)))
  expect_true(is.numeric(BIC(fit)))
})
