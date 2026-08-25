tiny_tml <- function() {
  tibble::tibble(
    tourney_name = c("Past Open", "Past Open", "Current Open"),
    tourney_date = c(20220101, 20220101, 20220601),
    winner_name = c("Alpha One", "Beta Two", "Alpha One"),
    winner_rank = c(10, 50, 8),
    winner_rank_points = c(1000, 200, 1200),
    loser_name = c("Other A", "Other B", "Beta Two"),
    loser_rank = c(90, 95, 30),
    loser_rank_points = c(50, 40, 700),
    w_svpt = c(100, 100, 100),
    w_1stWon = c(50, 40, 100),
    w_2ndWon = c(20, 10, 0),
    l_svpt = c(100, 100, 100),
    l_1stWon = c(40, 30, 0),
    l_2ndWon = c(10, 10, 0)
  )
}

testthat::test_that("different players get different priors", {
  source(here::here("R", "priors.R"))

  long <- build_tml_player_matches(tiny_tml())
  by_player <- split(long, long$player_norm)
  match_row <- tibble::tibble(
    match_id = "m1",
    p1_norm = normalize_player_name("Alpha One"),
    p2_norm = normalize_player_name("Beta Two"),
    tournament_norm = normalize_tournament_name("Current Open"),
    date = as.Date("2022-06-05")
  )

  priors <- prior_for_match(match_row, by_player)
  testthat::expect_equal(priors$rank_p1, 8)
  testthat::expect_equal(priors$rank_p2, 30)
  testthat::expect_false(identical(priors$serve_pct_p1, priors$serve_pct_p2))
})

testthat::test_that("rolling priors exclude same tournament rows", {
  source(here::here("R", "priors.R"))

  long <- build_tml_player_matches(tiny_tml())
  by_player <- split(long, long$player_norm)
  alpha <- lookup_player_prior(
    normalize_player_name("Alpha One"),
    normalize_tournament_name("Current Open"),
    as.Date("2022-06-05"),
    by_player
  )

  testthat::expect_equal(alpha$serve_pct, 0.7)
  testthat::expect_lt(alpha$serve_pct, 0.99)
})
