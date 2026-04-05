test_that("select_rank returns a traitglmm_rank_select object", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  rs <- select_rank(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B_max = 1, d_W_max = 1, verbose = FALSE
  )
  expect_s3_class(rs, "traitglmm_rank_select")
  expect_true(is.data.frame(rs$summary))
  expect_equal(nrow(rs$summary), 4)   # (0,1) x (0,1) -> 4 combinations
})

test_that("select_rank d_B_best and d_W_best are in candidate grid", {
  skip_on_cran()
  sim <- make_small_twolevel_data()
  rs <- select_rank(
    sim$dat_long, response = "value", trait = "trait",
    individual = "ID", observation = "obs_ID",
    d_B_max = 2, d_W_max = 2, verbose = FALSE
  )
  expect_true(rs$d_B_best %in% 0:2)
  expect_true(rs$d_W_best %in% 0:2)
})
