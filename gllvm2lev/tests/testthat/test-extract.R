test_that("extracted Sigma matrices are symmetric square and finite", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  cov_obj <- gllvm2lev:::.extract_covariance(
    fit_obj = fit$fit, d_B = 1, d_W = 1,
    individual_var = "ID", observation_var = "obs_ID",
    trait_names = fit$trait_names
  )
  SB <- cov_obj$Sigma_B_hat
  SW <- cov_obj$Sigma_W_hat
  expect_true(!is.null(SB) && is.matrix(SB))
  expect_true(!is.null(SW) && is.matrix(SW))
  expect_equal(nrow(SB), 4)
  expect_equal(nrow(SW), 4)
  expect_true(all(is.finite(SB)))
  expect_true(isSymmetric(SB, tol = 1e-10))
})

test_that("correlation matrix R_B has unit diagonal", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  cov_obj <- gllvm2lev:::.extract_covariance(
    fit_obj = fit$fit, d_B = 1, d_W = 1,
    individual_var = "ID", observation_var = "obs_ID",
    trait_names = fit$trait_names
  )
  expect_equal(diag(cov_obj$R_B_hat), rep(1, 4), tolerance = 1e-10, ignore_attr = TRUE)
})

test_that("communalities lie in [0, 1]", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  commB <- extract_communality(fit, "B")
  commW <- extract_communality(fit, "W")
  expect_true(all(commB >= 0 & commB <= 1, na.rm = TRUE))
  expect_true(all(commW >= 0 & commW <= 1, na.rm = TRUE))
})

test_that("repeatabilities lie in (0, 1)", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 1, d_W = 1
  )
  rep_hat <- extract_repeatability(fit)
  expect_true(all(rep_hat > 0 & rep_hat < 1, na.rm = TRUE))
})

test_that("d_B = 0 gives zero-column Lambda_B and communality_B = 0", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  fit <- fit_twolevel(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B = 0, d_W = 1
  )
  comm_B <- extract_communality(fit, "B")
  expect_equal(unname(comm_B), rep(0, 4))
})
