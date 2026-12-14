# Tests for combine_chains
#
# Author: mjskay
###############################################################################

library(dplyr)
library(tidyr)




test_that("combine_chains works on a simple example", {
  data(line, package = "coda")

  ref = line %>%
    tidy_draws() %>%
    mutate(
      .draw = as.integer(.iteration + (.chain - 1) * max(.iteration))
    )

  line %>%
    tidy_draws() %>%
    combine_chains() %>%
    expect_equal(ref)
})

test_that("combine_chains works with a named output column", {
  data(line, package = "coda")

  ref = line %>%
    tidy_draws() %>%
    mutate(d = as.integer(.iteration + (.chain - 1) * max(.iteration)))

  line %>%
    tidy_draws() %>%
    combine_chains(into = "d") %>%
    expect_equal(ref)
})

test_that("combine_chains assigns consecutive IDs using the observed draw pairs", {
  draws = tibble::tibble(
    chain = c(3L, 1L, 3L, 1L, 1L),
    iteration = c(4L, 3L, 2L, 1L, 3L),
    condition = c("a", "a", "b", "b", "b")
  ) %>% group_by(condition)

  result = combine_chains(draws, chain, iteration, into = "draw_id")
  expect_identical(result$draw_id, c(4L, 2L, 3L, 1L, 2L))
  expect_identical(select(result, -draw_id), draws)
})

test_that("combine_chains handles draws without a chain number and empty draws", {
  draws = tibble::tibble(.chain = NA_integer_, .iteration = c(2L, 4L))
  expect_identical(combine_chains(draws)$.draw, c(1L, 2L))
  expect_identical(combine_chains(draws[0, ])$.draw, integer())
})
