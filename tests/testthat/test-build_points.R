testthat::test_that("fixture builds exact point table and drops incomplete match", {
  source(here::here("R", "build_points.R"))

  points <- build_points(here::here("tests", "fixtures"), report_dir = tempdir())

  testthat::expect_equal(names(points), point_columns)
  testthat::expect_equal(nrow(points), 131L)
  testthat::expect_equal(length(unique(points$match_id)), 2L)
  testthat::expect_false(any(grepl("Erin_Early", points$match_id)))
  testthat::expect_false(any(grepl("NextGen_Finals", points$match_id)))
})

testthat::test_that("state-before-point semantics and targets are correct", {
  source(here::here("R", "build_points.R"))

  points <- build_points(here::here("tests", "fixtures"), report_dir = tempdir())
  first <- points |> dplyr::filter(.data$match_id == "20110101-M-Mini_Open-F-Alice_Alpha-Betty_Beta") |> dplyr::slice(1)
  testthat::expect_equal(first$sets_p1, 0L)
  testthat::expect_equal(first$sets_p2, 0L)
  testthat::expect_equal(first$games_p1, 0L)
  testthat::expect_equal(first$games_p2, 0L)
  testthat::expect_equal(first$pts_p1, 0L)
  testthat::expect_equal(first$pts_p2, 0L)
  testthat::expect_equal(first$pt_winner, 1L)
  testthat::expect_equal(unique(points$p1_wins_match), 1L)
})

testthat::test_that("deuce and tiebreak rows parse correctly", {
  source(here::here("R", "build_points.R"))

  points <- build_points(here::here("tests", "fixtures"), report_dir = tempdir())
  deuce <- points |>
    dplyr::filter(.data$match_id == "20120101-M-Mini_Open-SF-Carla_Case-Diana_Duce", .data$pt == 7L)
  tb <- points |>
    dplyr::filter(.data$match_id == "20120101-M-Mini_Open-SF-Carla_Case-Diana_Duce", .data$pt == 56L)

  testthat::expect_equal(deuce$pts_p1, 3L)
  testthat::expect_equal(deuce$pts_p2, 3L)
  testthat::expect_true(tb$tiebreak)
  testthat::expect_equal(tb$pts_p1, 3L)
  testthat::expect_equal(tb$pts_p2, 0L)
})

testthat::test_that("TbSet is ignored, short-set formats drop, and duplicate matches do not multiply rows", {
  source(here::here("R", "build_points.R"))

  points <- build_points(here::here("tests", "fixtures"), report_dir = tempdir())
  report <- readLines(here::here("reports", "build_report.md"))

  testthat::expect_true(all(readr::read_csv(here::here("tests", "fixtures", "mini_points.csv"), show_col_types = FALSE)$TbSet))
  testthat::expect_equal(sum(points$match_id == "20110101-M-Mini_Open-F-Alice_Alpha-Betty_Beta"), 48L)
  testthat::expect_true(any(grepl("non-standard set format", report, fixed = TRUE)))
  testthat::expect_true(any(grepl("NextGen Finals", report, fixed = TRUE)))
})
