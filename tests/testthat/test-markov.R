testthat::test_that("game probability has expected symmetry and monotonicity", {
  source(here::here("R", "markov.R"))

  testthat::expect_equal(p_game(0.5), 0.5)
  ps <- seq(0.45, 0.75, by = 0.05)
  testthat::expect_true(all(diff(p_game(ps)) > 0))
})

testthat::test_that("match probability handles neutral and decisive states", {
  source(here::here("R", "markov.R"))

  testthat::expect_equal(p_match(0.5, 0.5), 0.5)
  testthat::expect_gt(
    p_match(
      0.65, 0.65,
      sets_p1 = 1, sets_p2 = 0, games_p1 = 5, games_p2 = 4,
      pts_p1 = 3, pts_p2 = 0, server = 1, best_of = 3
    ),
    0.95
  )
})

testthat::test_that("game from deuce matches closed form", {
  source(here::here("R", "markov.R"))

  p <- 0.63
  q <- 1 - p
  testthat::expect_equal(p_game_state(p, 3, 3), p^2 / (p^2 + q^2))
  testthat::expect_gt(p_game_state(p, 4, 3), p_game_state(p, 3, 3))
  testthat::expect_lt(p_game_state(p, 4, 3), 1)
})

testthat::test_that("extended tiebreak states terminate", {
  source(here::here("R", "markov.R"))

  testthat::expect_true(is.finite(p_tiebreak_state(0.65, 0.62, 7, 6, 1)))
  testthat::expect_true(is.finite(p_tiebreak_state(0.65, 0.62, 8, 8, 2)))
  testthat::expect_gt(p_tiebreak_state(0.65, 0.62, 7, 6, 1), p_tiebreak_state(0.65, 0.62, 8, 8, 1))
  testthat::expect_true(is.finite(p_tiebreak(0.65, 0.62)))
  testthat::expect_true(is.finite(p_set(0.65, 0.62)))
})
