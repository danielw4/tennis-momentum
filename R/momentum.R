suppressPackageStartupMessages({
  library(dplyr)
})

#' Add Momentum Features
#'
#' Computes point-history, previous-game, and previous-set momentum features.
#' Every feature is based only on points completed before the current row within
#' the same match.
#'
#' @param points Point-level tibble with score-state columns and `pt_winner`.
#' @return Input tibble with momentum features appended.
add_momentum_features <- function(points) {
  required <- c(
    "match_id", "pt", "sets_p1", "sets_p2", "games_p1", "games_p2",
    "server", "tiebreak", "pt_winner"
  )
  missing <- setdiff(required, names(points))
  if (length(missing) > 0L) {
    stop("points is missing required columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }

  ordered <- points |>
    mutate(.input_order = dplyr::row_number()) |>
    arrange(.data$match_id, .data$pt) |>
    group_by(.data$match_id) |>
    mutate(
      .p1_point_win = as.integer(.data$pt_winner == 1L),
      .n_prior = dplyr::row_number() - 1L,
      .cum_p1_wins = cumsum(.data$.p1_point_win),
      won_last_1 = rolling_prior_share(.data$.cum_p1_wins, .data$.n_prior, 1L),
      won_last_3 = rolling_prior_share(.data$.cum_p1_wins, .data$.n_prior, 3L),
      won_last_5 = rolling_prior_share(.data$.cum_p1_wins, .data$.n_prior, 5L),
      momentum_na_1 = as.integer(.data$.n_prior == 0L),
      momentum_na_3 = as.integer(.data$.n_prior == 0L),
      momentum_na_5 = as.integer(.data$.n_prior == 0L),
      .game_index = cumsum(
        dplyr::row_number() == 1L |
          .data$sets_p1 != dplyr::lag(.data$sets_p1) |
          .data$sets_p2 != dplyr::lag(.data$sets_p2) |
          .data$games_p1 != dplyr::lag(.data$games_p1) |
          .data$games_p2 != dplyr::lag(.data$games_p2) |
          .data$tiebreak != dplyr::lag(.data$tiebreak)
      ),
      .set_index = cumsum(
        dplyr::row_number() == 1L |
          .data$sets_p1 != dplyr::lag(.data$sets_p1) |
          .data$sets_p2 != dplyr::lag(.data$sets_p2)
      )
    ) |>
    ungroup()

  game_momentum <- ordered |>
    group_by(.data$match_id, .data$.game_index) |>
    summarise(
      .game_server = dplyr::first(.data$server),
      .game_tiebreak = dplyr::first(.data$tiebreak),
      .game_winner = dplyr::last(.data$pt_winner),
      .groups = "drop"
    ) |>
    arrange(.data$match_id, .data$.game_index) |>
    group_by(.data$match_id) |>
    mutate(
      just_broke = dplyr::case_when(
        is.na(dplyr::lag(.data$.game_winner)) ~ 0L,
        dplyr::lag(.data$.game_tiebreak) ~ 0L,
        dplyr::lag(.data$.game_winner) == 1L & dplyr::lag(.data$.game_server) == 2L ~ 1L,
        dplyr::lag(.data$.game_winner) == 2L & dplyr::lag(.data$.game_server) == 1L ~ -1L,
        TRUE ~ 0L
      )
    ) |>
    ungroup() |>
    select("match_id", ".game_index", "just_broke")

  set_momentum <- ordered |>
    group_by(.data$match_id, .data$.set_index) |>
    summarise(.set_winner = dplyr::last(.data$pt_winner), .groups = "drop") |>
    arrange(.data$match_id, .data$.set_index) |>
    group_by(.data$match_id) |>
    mutate(
      won_prev_set = dplyr::case_when(
        is.na(dplyr::lag(.data$.set_winner)) ~ 0L,
        dplyr::lag(.data$.set_winner) == 1L ~ 1L,
        dplyr::lag(.data$.set_winner) == 2L ~ -1L,
        TRUE ~ 0L
      )
    ) |>
    ungroup() |>
    select("match_id", ".set_index", "won_prev_set")

  ordered |>
    left_join(game_momentum, by = c("match_id", ".game_index"), relationship = "many-to-one") |>
    left_join(set_momentum, by = c("match_id", ".set_index"), relationship = "many-to-one") |>
    arrange(.data$.input_order) |>
    select(
      -all_of(c(
        ".input_order", ".p1_point_win", ".n_prior", ".cum_p1_wins",
        ".game_index", ".set_index"
      ))
    )
}

#' Rolling Prior Share Of P1 Point Wins
#'
#' @param cumulative_wins Cumulative sum including the current point.
#' @param n_prior Number of earlier points in the match.
#' @param k Window length.
#' @return Share of P1 wins among the last up-to-k earlier points.
rolling_prior_share <- function(cumulative_wins, n_prior, k) {
  prior_sum <- dplyr::lag(cumulative_wins, 1L, default = 0L) -
    dplyr::lag(cumulative_wins, k + 1L, default = 0L)
  denom <- pmin(k, n_prior)
  dplyr::if_else(n_prior == 0L, 0.5, prior_sum / denom)
}
