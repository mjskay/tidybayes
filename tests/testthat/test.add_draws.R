# Tests for add_draws
#
# Author: mjskay
###############################################################################

suppressWarnings(suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(magrittr)
}))



# data
mtcars_tbl = mtcars %>%
  set_rownames(seq_len(nrow(.))) %>%
  as_tibble()


test_that("add_draws works on a simple example", {
  y = array(1:24/6, dim = c(6, 4))
  df = data.frame(x = 1:4L)

  ref = data.frame(
      x = rep(1:4L, each = 6),
      .row = rep(1:4L, each = 6),
      .draw = rep(1:6L, 4),
      .value = 1:24/6
    ) %>%
    group_by(x, .row)

  expect_equal(add_draws(df, y), ref)

  y2 = y
  dim(y2) = c(2,3,4)
  expect_error(add_draws(df, y2), "`draws` must have exactly two dimensions. It has 3")
})

test_that("add_draws works on fit from a simple rstanarm model", {
  skip_if_not_installed("rstanarm")
  m_hp_wt = readRDS(test_path("../models/models.rstanarm.m_hp_wt.rds"))

  fits_matrix = rstanarm::posterior_linpred(m_hp_wt, newdata = mtcars_tbl)

  fits = fits_matrix %>%
    as.data.frame() %>%
    mutate(.draw = seq_len(n())) %>%
    gather(.row, .value, -.draw) %>%
    as_tibble()

  ref = mtcars_tbl %>%
    mutate(.row = rownames(.)) %>%
    inner_join(fits, by = ".row", multiple = "all") %>%
    mutate(.row = as.integer(.row)) %>%
    group_by(mpg, cyl, disp, hp, drat, wt, qsec, vs, am, gear, carb, .row)

  expect_equal(add_draws(mtcars, fits_matrix), ref)
  expect_equal(add_draws(mtcars_tbl, fits_matrix), ref)
})

test_that("add_draws keeps matrix draws in input-row order", {
  data = tibble::tibble(label = factor(c("b", "a", "b")))
  draws = matrix(1:6, nrow = 2, dimnames = list(c("d1", "d2"), c("p3", "p1", "p2")))
  expected = tibble::tibble(
    label = rep(data$label, each = 2), .row = rep(1:3, each = 2),
    .draw = rep(1:2, times = 3), custom = setNames(1:6, rep(c("d1", "d2"), 3))
  ) %>% group_by(label, .row)

  expect_identical(add_draws(data, draws, value = "custom"), expected)
  expect_identical(add_draws(group_by(data, label), draws, value = "custom"), expected)

  one_draw = add_draws(data, draws[1, , drop = FALSE], value = "custom")
  expect_identical(one_draw$custom, c(1L, 3L, 5L))
  expect_identical(one_draw$.draw, rep(1L, 3))
})
