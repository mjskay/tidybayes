# Tests for gather_emmeans_draws
#
# Author: mjskay
###############################################################################

suppressWarnings(suppressMessages({
  library(dplyr)
  library(tidyr)
  library(magrittr)
}))




# data
mtcars_tbl = mtcars %>%
  set_rownames(seq_len(nrow(.))) %>%
  as_tibble()


test_that("gather_emmeans_draws works on a simple rstanarm model", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("rstanarm")

  m_hp_wt = readRDS(test_path("../models/models.rstanarm.m_hp_wt.rds"))

  estimate_grid = list(hp = c(100, 110), wt = 0)

  fits = rstanarm::posterior_linpred(m_hp_wt, newdata = as.data.frame(estimate_grid)) %>%
    as.data.frame() %>%
    mutate(
      .chain = NA_integer_,
      .iteration = NA_integer_,
      .draw = seq_len(n())
    ) %>%
    gather(.row, .value, -.chain, -.iteration, -.draw) %>%
    as_tibble()

  ref = as_tibble(estimate_grid) %>%
    mutate(.row = rownames(.)) %>%
    inner_join(fits, by = ".row", multiple = "all") %>%
    select(-.row) %>%
    group_by(hp, wt)

  # recover_data for stanreg objects seems to require the data to be in the same environment as in the
  # call that created the model (here, the global environment).
  # So we'll specify mtcars_tbl manually using `data =`
  grid = emmeans::ref_grid(m_hp_wt, estimate_grid, data = mtcars_tbl)

  expect_equal(gather_emmeans_draws(grid), ref)
  expect_equal(gather_emmeans_draws(grid, value = "v"), ref %>% rename(v = ".value"))
})


test_that("gather_emmeans_draws works on an emm_list", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("rstanarm")

  m_hp_wt = readRDS(test_path("../models/models.rstanarm.m_hp_wt.rds"))

  estimate_grid = list(hp = c(100, 110, 120), wt = 0)

  grid_list = emmeans::ref_grid(m_hp_wt, estimate_grid, data = mtcars_tbl) %>%
    emmeans::emmeans(pairwise ~ hp|wt)

  ref = bind_rows(
      lapply(unclass(grid_list), . %>%
        gather_emmeans_draws() %>%
        ungroup() %>%
        mutate_at(vars(matches("contrast")), as.character)
      ),
      .id = ".grid"
    ) %>%
    group_by(hp, wt, contrast, .grid)

  expect_equal(gather_emmeans_draws(grid_list), ref)
  expect_equal(gather_emmeans_draws(grid_list, value = "v", grid = "g"),
    ref %>% rename(g = .grid, v = .value) %>% group_by(hp, wt, contrast, g))
})

test_that("gather_emmeans_rvars preserves marginal and contrast draws", {
  skip_if_not_installed("emmeans")

  draws = matrix(c(2, 5, 3, 8, 4, 11), ncol = 2, byrow = TRUE)
  grid = emmeans::emmobj(
    bhat = colMeans(draws),
    V = diag(2),
    levels = list(condition = c("A", "B")),
    df = Inf,
    post.beta = draws
  )

  result = gather_emmeans_rvars(grid)
  expect_equal(as.character(result$condition), c("A", "B"))
  expect_identical(group_vars(result), "condition")
  expect_equal(unname(posterior::draws_of(result$.value)), draws)

  grids = emmeans::emmeans(grid, pairwise ~ condition)
  result = gather_emmeans_rvars(grids, value = "draws", grid = "source")
  contrast = result$source == "contrasts"
  expect_setequal(unique(result$source), names(unclass(grids)))
  expect_identical(group_vars(result), c("condition", "contrast", "source"))
  expect_equal(result$contrast[contrast], "A - B")
  expect_equal(as.numeric(posterior::draws_of(result$draws[contrast])), c(-3, -5, -7))
  expect_equal(unname(posterior::draws_of(result$draws[!contrast])), draws)
})
