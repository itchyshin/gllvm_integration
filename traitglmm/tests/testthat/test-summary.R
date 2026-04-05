test_that("summary.traitglmm returns expected components", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  s <- summary(fit)
  expect_s3_class(s, "summary.traitglmm")
  expect_true(!is.null(s$coefficients))
  expect_true(!is.null(s$repeatability))
  expect_true(!is.null(s$communality_B))
  expect_true(!is.null(s$communality_W))
  expect_true(is.numeric(s$AIC))
  expect_true(is.numeric(s$BIC))
  expect_null(s$ci)
})

test_that("summary with ci = TRUE produces CI components", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  s <- summary(fit, ci = TRUE, n_boot = 5, seed = 1)
  expect_false(is.null(s$ci))
  expect_named(s$ci$repeatability, c("estimate", "lower", "upper"))
  # lower <= estimate <= upper
  expect_true(all(s$ci$repeatability$lower <= s$ci$repeatability$estimate + 1e-10))
  expect_true(all(s$ci$repeatability$upper >= s$ci$repeatability$estimate - 1e-10))
})

test_that("print.summary.traitglmm produces output", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  expect_output(print(summary(fit)), "traitglmm")
})

test_that("as.data.frame.summary.traitglmm returns a tidy tibble", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  df <- as.data.frame(summary(fit))
  expect_s3_class(df, "data.frame")
  expect_true(all(c("trait", "level", "quantity", "estimate") %in% names(df)))
})
