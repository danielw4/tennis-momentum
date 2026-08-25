suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tibble)
})

source(file.path(here::here(), "R", "name_aliases.R"))

#' Normalize Player Names
#'
#' Lowercases, strips accents and punctuation, collapses whitespace, and applies
#' manual player aliases from `R/name_aliases.R` when present.
#'
#' @param x Character vector.
#' @return Normalized character vector.
normalize_player_name <- function(x) {
  out <- normalize_plain_name(x)
  aliased <- unname(name_aliases[out])
  dplyr::if_else(!is.na(aliased), aliased, out)
}

#' Normalize Tournament Names
#'
#' Lowercases, strips accents and punctuation, and collapses whitespace. Player
#' aliases are deliberately not applied to tournaments.
#'
#' @param x Character vector.
#' @return Normalized character vector.
normalize_tournament_name <- function(x) {
  normalize_plain_name(x)
}

#' Normalize A Free-Text Name
#'
#' @param x Character vector.
#' @return Normalized character vector without aliases.
normalize_plain_name <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    tolower() |>
    stringr::str_replace_all("[^a-z0-9]+", " ") |>
    stringr::str_squish()
}

#' Add Pre-Match Strength Priors
#'
#' Adds rank differences, rank-point differences, and rolling 52-week serve and
#' return point-won shares from TML matches before the current tournament.
#' Rows are kept when priors fail to join and marked with `prior_missing`.
#'
#' @param points Phase A point-level tibble.
#' @param tml_dir Directory containing TML `2011.csv` through `2026.csv`.
#' @return The input tibble with prior columns appended.
add_priors <- function(points, tml_dir) {
  started_at <- Sys.time()
  message("[priors] reading TML files")

  tml <- read_tml(tml_dir)
  if (nrow(tml) == 0L) {
    stop("no TML rows found in ", tml_dir, call. = FALSE)
  }

  long <- build_tml_player_matches(tml)
  long_by_player <- split(long, long$player_norm)
  mcp_matches <- points |>
    distinct(.data$match_id, .data$date, .data$tournament, .data$p1, .data$p2) |>
    mutate(
      tournament_norm = normalize_tournament_name(.data$tournament),
      p1_norm = normalize_player_name(.data$p1),
      p2_norm = normalize_player_name(.data$p2)
    )

  message("[priors] computing match-level priors for ", nrow(mcp_matches), " matches")
  priors <- purrr::map_dfr(seq_len(nrow(mcp_matches)), \(i) prior_for_match(mcp_matches[i, ], long_by_player))

  joined <- points |>
    left_join(priors, by = "match_id", relationship = "many-to-one") |>
    mutate(
      rank_diff_log = log(.data$rank_p2) - log(.data$rank_p1),
      rankpts_diff = .data$rank_points_p1 - .data$rank_points_p2,
      prior_missing = as.integer(
        !is.finite(.data$rank_diff_log) | !is.finite(.data$rankpts_diff) |
          is.na(.data$serve_pct_p1) | is.na(.data$serve_pct_p2) |
          is.na(.data$return_pct_p1) | is.na(.data$return_pct_p2)
      )
    ) |>
    select(
      -any_of(c(
        "rank_p1", "rank_p2", "rank_points_p1", "rank_points_p2",
        "p1_norm", "p2_norm", "tournament_norm", "current_tournament_start"
      ))
    )

  write_join_report(mcp_matches, priors)
  matched <- sum(priors$matched_p1 & priors$matched_p2, na.rm = TRUE)
  message("[priors] matched both players: ", matched, " / ", nrow(priors))
  message("[priors] point rows with missing priors: ", sum(joined$prior_missing == 1L))
  elapsed <- difftime(Sys.time(), started_at, units = "secs")
  message("[priors] finished in ", round(as.numeric(elapsed), 1), " seconds")

  joined
}

#' Read TML Annual Files
#'
#' @param tml_dir Directory containing annual CSV files.
#' @return Combined TML tibble.
read_tml <- function(tml_dir) {
  paths <- list.files(tml_dir, pattern = "^(201[1-9]|202[0-6])\\.csv$", full.names = TRUE)
  if (length(paths) == 0L) {
    return(tibble())
  }
  purrr::map_dfr(paths, \(path) {
    out <- suppressWarnings(readr::read_csv(path, show_col_types = FALSE, progress = FALSE))
    issues <- readr::problems(out)
    if (nrow(issues) > 0L) {
      message("[priors] TML parse issues in ", basename(path), ": ", nrow(issues))
    }
    out
  })
}

#' Build Player-Match Long Table
#'
#' @param tml Raw TML match tibble.
#' @return One row per player per TML match with rank and point totals.
build_tml_player_matches <- function(tml) {
  needed <- c(
    "tourney_name", "tourney_date", "winner_name", "winner_rank", "winner_rank_points",
    "loser_name", "loser_rank", "loser_rank_points", "w_svpt", "w_1stWon",
    "w_2ndWon", "l_svpt", "l_1stWon", "l_2ndWon"
  )
  missing_cols <- setdiff(needed, names(tml))
  if (length(missing_cols) > 0L) {
    stop("TML files missing columns: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  tml <- tml |>
    mutate(
      tml_match_id = row_number(),
      tourney_date = as.Date(as.character(.data$tourney_date), format = "%Y%m%d"),
      tournament_norm = normalize_tournament_name(.data$tourney_name)
    )

  bind_rows(
    tml |>
      transmute(
        tml_match_id = .data$tml_match_id,
        player = .data$winner_name,
        player_norm = normalize_player_name(.data$winner_name),
        opponent_norm = normalize_player_name(.data$loser_name),
        tournament_norm = .data$tournament_norm,
        date = .data$tourney_date,
        rank = as.numeric(.data$winner_rank),
        rank_points = as.numeric(.data$winner_rank_points),
        serve_points_won = as.numeric(.data$w_1stWon + .data$w_2ndWon),
        serve_points = as.numeric(.data$w_svpt),
        return_points_won = as.numeric(.data$l_svpt - .data$l_1stWon - .data$l_2ndWon),
        return_points = as.numeric(.data$l_svpt)
      ),
    tml |>
      transmute(
        tml_match_id = .data$tml_match_id,
        player = .data$loser_name,
        player_norm = normalize_player_name(.data$loser_name),
        opponent_norm = normalize_player_name(.data$winner_name),
        tournament_norm = .data$tournament_norm,
        date = .data$tourney_date,
        rank = as.numeric(.data$loser_rank),
        rank_points = as.numeric(.data$loser_rank_points),
        serve_points_won = as.numeric(.data$l_1stWon + .data$l_2ndWon),
        serve_points = as.numeric(.data$l_svpt),
        return_points_won = as.numeric(.data$w_svpt - .data$w_1stWon - .data$w_2ndWon),
        return_points = as.numeric(.data$w_svpt)
      )
    ) |>
    arrange(.data$player_norm, .data$date)
}

#' Compute Priors For One MCP Match
#'
#' @param match_row One-row MCP match tibble.
#' @param long_by_player TML player-match table or split list keyed by player.
#' @return One-row prior tibble.
prior_for_match <- function(match_row, long_by_player) {
  p1 <- lookup_player_prior(match_row$p1_norm, match_row$tournament_norm, match_row$date, long_by_player)
  p2 <- lookup_player_prior(match_row$p2_norm, match_row$tournament_norm, match_row$date, long_by_player)

  tibble(
    match_id = match_row$match_id,
    p1_norm = match_row$p1_norm,
    p2_norm = match_row$p2_norm,
    tournament_norm = match_row$tournament_norm,
    current_tournament_start = p1$current_tournament_start %||% p2$current_tournament_start,
    rank_p1 = p1$rank,
    rank_p2 = p2$rank,
    rank_points_p1 = p1$rank_points,
    rank_points_p2 = p2$rank_points,
    serve_pct_p1 = p1$serve_pct,
    serve_pct_p2 = p2$serve_pct,
    return_pct_p1 = p1$return_pct,
    return_pct_p2 = p2$return_pct,
    matched_p1 = p1$matched,
    matched_p2 = p2$matched
  )
}

#' Lookup One Player Prior
#'
#' @param player_norm Normalized player name.
#' @param tournament_norm Normalized tournament name.
#' @param match_date MCP match date.
#' @param long_by_player TML player-match table or split list keyed by player.
#' @return One-row tibble with rank and rolling percentages.
lookup_player_prior <- function(player_norm, tournament_norm, match_date, long_by_player) {
  player_rows <- player_rows_for(player_norm, long_by_player)
  if (nrow(player_rows) == 0L) {
    return(empty_prior(FALSE, match_date - 21L))
  }

  same_tournament <- player_rows |>
    filter(
      .data$tournament_norm == .env$tournament_norm,
      .data$date <= .env$match_date,
      .data$date >= .env$match_date - 21L
    ) |>
    arrange(desc(.data$date))

  current_tournament_start <- if (nrow(same_tournament) > 0L) {
    same_tournament$date[[1]]
  } else {
    match_date - 21L
  }

  near_date <- player_rows |>
    filter(
      .data$date <= .env$match_date,
      abs(as.integer(.data$date - .env$match_date)) <= 7L
    ) |>
    arrange(abs(as.integer(.data$date - .env$match_date)), desc(.data$date))

  recent_before <- player_rows |>
    filter(.data$date < .env$match_date) |>
    arrange(desc(.data$date))

  rank_row <- bind_rows(same_tournament, near_date, recent_before) |>
    filter(!is.na(.data$rank), .data$rank > 0, .data$date <= .env$match_date) |>
    slice_head(n = 1)

  history <- player_rows |>
    filter(
      .data$date < .env$current_tournament_start,
      .data$date >= .env$current_tournament_start - 365L
    )

  tibble(
    rank = ifelse(nrow(rank_row) > 0L, rank_row$rank[[1]], NA_real_),
    rank_points = ifelse(nrow(rank_row) > 0L, rank_row$rank_points[[1]], NA_real_),
    serve_pct = safe_share(sum(history$serve_points_won, na.rm = TRUE), sum(history$serve_points, na.rm = TRUE)),
    return_pct = safe_share(sum(history$return_points_won, na.rm = TRUE), sum(history$return_points, na.rm = TRUE)),
    matched = nrow(rank_row) > 0L || nrow(history) > 0L,
    current_tournament_start = current_tournament_start
  )
}

#' Pull One Player's TML Rows
#'
#' @param player_norm Normalized player name.
#' @param long_by_player TML table or split list.
#' @return TML rows for that player.
player_rows_for <- function(player_norm, long_by_player) {
  if (is.list(long_by_player) && !inherits(long_by_player, "data.frame")) {
    out <- long_by_player[[player_norm]]
    if (is.null(out)) tibble() else out
  } else {
    long_by_player |> filter(.data$player_norm == .env$player_norm)
  }
}

#' Compute A Safe Share
#'
#' @param won Numerator.
#' @param total Denominator.
#' @return `won / total`, or NA when denominator is invalid.
safe_share <- function(won, total) {
  if (is.na(total) || total <= 0) {
    return(NA_real_)
  }
  won / total
}

#' Create Empty Prior Row
#'
#' @param matched Whether any evidence matched.
#' @param current_tournament_start Current tournament start fallback.
#' @return One-row empty prior tibble.
empty_prior <- function(matched, current_tournament_start = as.Date(NA)) {
  tibble(
    rank = NA_real_,
    rank_points = NA_real_,
    serve_pct = NA_real_,
    return_pct = NA_real_,
    matched = matched,
    current_tournament_start = current_tournament_start
  )
}

#' Null-Coalescing Helper
#'
#' @param x First value.
#' @param y Fallback value.
#' @return `x` when non-null/non-missing; otherwise `y`.
`%||%` <- function(x, y) {
  if (length(x) == 0L || is.na(x[[1]])) y else x
}

#' Write Prior Join Report
#'
#' @param mcp_matches Match-level MCP tibble.
#' @param priors Match-level prior tibble.
#' @return Writes `reports/join_report.md`.
write_join_report <- function(mcp_matches, priors) {
  fs::dir_create(here::here("reports"))

  unmatched_names <- bind_rows(
    priors |>
      filter(!.data$matched_p1) |>
      transmute(name = mcp_matches$p1[match(.data$match_id, mcp_matches$match_id)]),
    priors |>
      filter(!.data$matched_p2) |>
      transmute(name = mcp_matches$p2[match(.data$match_id, mcp_matches$match_id)])
  ) |>
    count(.data$name, sort = TRUE) |>
    slice_head(n = 20)

  both_matched <- sum(priors$matched_p1 & priors$matched_p2, na.rm = TRUE)
  player_slots <- sum(c(priors$matched_p1, priors$matched_p2), na.rm = TRUE)

  lines <- c(
    "# Join Report",
    "",
    paste0("- Matches: ", nrow(priors)),
    paste0("- Both players matched: ", both_matched),
    paste0("- Both-player join rate: ", ifelse(nrow(priors) > 0L, round(both_matched / nrow(priors), 4), NA_real_)),
    paste0("- Any player unmatched: ", sum(!(priors$matched_p1 & priors$matched_p2), na.rm = TRUE)),
    paste0("- Player-slot matched: ", player_slots, " / ", 2L * nrow(priors)),
    "",
    "## Top 20 Unmatched Names",
    "",
    if (nrow(unmatched_names) == 0L) {
      "No unmatched names."
    } else {
      c("| name | unmatched_matches |", "|---|---:|", paste0("| ", unmatched_names$name, " | ", unmatched_names$n, " |"))
    }
  )

  writeLines(lines, here::here("reports", "join_report.md"))
}
