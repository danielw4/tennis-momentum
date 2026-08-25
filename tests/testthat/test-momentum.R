testthat::test_that("momentum features use only earlier points", {
  source(here::here("R", "momentum.R"))

  points <- tibble::tibble(
    match_id = "m1",
    pt = 1:30,
    sets_p1 = c(rep(0L, 20), rep(1L, 10)),
    sets_p2 = 0L,
    games_p1 = c(rep(0L, 4), rep(0L, 4), rep(1L, 4), rep(2L, 4), rep(3L, 4), rep(0L, 10)),
    games_p2 = c(rep(0L, 4), rep(1L, 4), rep(1L, 4), rep(1L, 4), rep(1L, 4), rep(0L, 10)),
    pts_p1 = rep(0:3, length.out = 30),
    pts_p2 = 0L,
    server = c(rep(1L, 4), rep(2L, 4), rep(1L, 4), rep(2L, 4), rep(1L, 4), rep(2L, 10)),
    tiebreak = FALSE,
    pt_winner = c(
      rep(2L, 4),
      rep(2L, 4),
      rep(1L, 4),
      rep(1L, 4),
      rep(1L, 4),
      2L, 1L, 1L, 2L, 1L, 2L, 2L, 1L, 1L, 2L
    )
  )

  features <- add_momentum_features(points)

  testthat::expect_equal(features$won_last_1[1], 0.5)
  testthat::expect_equal(features$won_last_3[1], 0.5)
  testthat::expect_equal(features$won_last_5[1], 0.5)
  testthat::expect_equal(features$momentum_na_1[1], 1L)
  testthat::expect_equal(features$momentum_na_3[1], 1L)
  testthat::expect_equal(features$momentum_na_5[1], 1L)
  testthat::expect_equal(features$momentum_na_1[2], 0L)
  testthat::expect_equal(features$momentum_na_3[2], 0L)
  testthat::expect_equal(features$momentum_na_5[2], 0L)

  testthat::expect_equal(features$won_last_1[2], 0)
  testthat::expect_equal(features$won_last_3[3], 0)
  testthat::expect_equal(features$won_last_5[6], 0)
  testthat::expect_equal(features$won_last_3[13], 1)
  testthat::expect_equal(features$won_last_5[18], 1)
  testthat::expect_equal(features$won_last_5[25], 3 / 5)

  testthat::expect_equal(features$just_broke[1], 0L)
  testthat::expect_equal(features$just_broke[5], -1L)
  testthat::expect_equal(features$just_broke[9], 0L)
  testthat::expect_equal(features$just_broke[17], 1L)

  testthat::expect_equal(features$won_prev_set[20], 0L)
  testthat::expect_equal(features$won_prev_set[21], 1L)
  testthat::expect_equal(features$won_prev_set[30], 1L)

  shifted <- points
  shifted$pt_winner[13] <- 2L
  shifted_features <- add_momentum_features(shifted)
  current_row_terms <- c(
    "won_last_1", "won_last_3", "won_last_5",
    "momentum_na_1", "momentum_na_3", "momentum_na_5",
    "just_broke", "won_prev_set"
  )
  testthat::expect_equal(
    features[13, current_row_terms],
    shifted_features[13, current_row_terms]
  )
})

testthat::test_that("bootstrap delta is centered at zero for identical predictions", {
  source(here::here("R", "fit_momentum.R"))

  predictions <- tibble::tibble(
    match_id = rep(paste0("m", 1:6), each = 4),
    p1_wins_match = rep(c(1L, 1L, 0L, 0L), 6),
    prob_baseline = rep(c(0.7, 0.6, 0.4, 0.3), 6),
    prob_momentum = prob_baseline,
    best_of = 3L,
    surface = "Hard"
  )

  boot <- predictions |>
    summarise_match_logloss() |>
    bootstrap_match_delta(n_resamples = 200L, seed = 20260825L)
  summary <- summarise_bootstrap_delta(boot)

  testthat::expect_true(summary$ci_lower <= 0)
  testthat::expect_true(summary$ci_upper >= 0)
  testthat::expect_lt(summary$ci_upper - summary$ci_lower, 1e-10)
})
