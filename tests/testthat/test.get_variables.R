# Tests for get_variables
#
# Author: mjskay
###############################################################################

library(dplyr)




test_that("mcmc variable extraction works", {
  data(RankCorr, package = "ggdist")

  ref = dimnames(RankCorr[[1]])[[2]]

  tidy_draws_ref = RankCorr %>%
    tidy_draws() %>%
    names() %>%
    setdiff(c(".chain", ".iteration", ".draw"))

  expect_equal(get_variables(RankCorr), ref)
  expect_equal(get_variables(RankCorr[[1]]), ref)
  expect_equal(get_variables(RankCorr), tidy_draws_ref)
})

test_that("rstanarm variable extraction works", {
  skip_if_not_installed("rstanarm")

  m_hp_wt = readRDS("../models/models.rstanarm.m_hp_wt.rds")

  expect_equal(get_variables(m_hp_wt),
    c("(Intercept)", "hp", "wt", "hp:wt", "sigma", "accept_stat__",
      "stepsize__", "treedepth__", "n_leapfrog__", "divergent__", "energy__")
  )
})


test_that("Stan metadata produces the same variable names as converting the draws", {
  skip_if_not_installed("rstan")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("brms")

  paths = c(
    "models.rstan.m_ABC.rds",
    "models.rstan.m_gqs.rds",
    "models.rstanarm.m_ranef.rds",
    "models.brms.m_ranef.rds"
  )
  for (path in paths) {
    model = readRDS(test_path("../models", path))
    expected = setdiff(names(tidy_draws(model)), c(".chain", ".iteration", ".draw"))
    expect_identical(get_variables(model), expected)
  }
})


test_that("Stan model metadata can supply variable names without converting draws", {
  skip_if_not_installed("testthat", "3.1.7")
  skip_if_not_installed("rstan")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("brms")

  paths = c("models.rstan.m_ABC.rds", "models.rstanarm.m_ranef.rds", "models.brms.m_ranef.rds")
  models = lapply(test_path("../models", paths), readRDS)
  expected = lapply(models, get_variables.default)
  testthat::local_mocked_bindings(
    get_variables.default = function(model) stop("Unexpected draw conversion"),
    .package = "tidybayes"
  )

  expect_identical(lapply(models, get_variables), expected)
})


test_that("Stan models without posterior draws use the existing error", {
  skip_if_not_installed("rstan")

  model = readRDS(test_path("../models", "models.rstan.m_ABC.rds"))
  model@mode = 2L
  error = tryCatch(get_variables.default(model), error = identity)
  expect_s3_class(error, "error")
  expect_error(get_variables(model), conditionMessage(error), fixed = TRUE)
})


test_that("rstanarm names keep tidy draw name repair", {
  skip_if_not_installed("rstanarm")

  x = seq_len(30L)
  data = data.frame(y = sin(x / 2), energy__ = x / 10, feature...5 = cos(x / 3))
  model = suppressWarnings(rstanarm::stan_glm(
    y ~ energy__ + feature...5, data = data, chains = 2L, cores = 1L,
    iter = 150L, seed = 230L, refresh = 0
  ))

  expected = suppressMessages(get_variables.default(model))
  actual = suppressMessages(get_variables(model))
  expect_identical(actual, expected)
  expect_length(grep("^energy__[.][.][.][0-9]+$", actual), 2L)
  expect_true("feature" %in% actual)
})


test_that("rstanarm names still reject reserved draw-index columns", {
  skip_if_not_installed("rstanarm")

  x = seq_len(30L)
  data = data.frame(y = sin(x / 2), .chain = x / 10)
  model = suppressWarnings(rstanarm::stan_glm(
    y ~ .chain, data = data, chains = 2L, cores = 1L,
    iter = 150L, seed = 230L, refresh = 0
  ))

  expect_error(get_variables(model), "[.]chain")
})
