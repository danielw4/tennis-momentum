testthat::test_that("split boundaries match preregistered years", {
  source(here::here("R", "split.R"))

  points <- tibble::tibble(
    match_id = c("a", "b", "c", "d"),
    date = as.Date(c("2022-12-31", "2023-01-01", "2023-12-31", "2024-01-01"))
  )

  split <- assign_split(points)
  testthat::expect_equal(as.character(split$split), c("train", "valid", "valid", "test"))
})

testthat::test_that("no match id appears in more than one split", {
  source(here::here("R", "split.R"))

  points <- tibble::tibble(
    match_id = c("a", "a", "b", "b", "c"),
    date = as.Date(c("2021-01-01", "2021-01-01", "2023-06-01", "2023-06-01", "2024-02-01"))
  )

  split <- assign_split(points)
  split_counts <- split |>
    dplyr::distinct(.data$match_id, .data$split) |>
    dplyr::count(.data$match_id)
  testthat::expect_true(all(split_counts$n == 1L))
})
