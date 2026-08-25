suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tibble)
})

point_columns <- c(
  "match_id", "pt", "date", "tournament", "round", "surface", "best_of",
  "p1", "p2", "sets_p1", "sets_p2", "games_p1", "games_p2", "pts_p1",
  "pts_p2", "server", "tiebreak", "points_played", "pt_winner",
  "p1_wins_match"
)

#' Build Point-Level Table
#'
#' Reads MCP point and match files, parses score state before each point, validates
#' complete point sequences, and returns one row per point for men's matches dated
#' 2011-01-01 or later.
#'
#' @param raw_dir Root raw-data directory, an MCP directory, or a test fixture directory.
#' @return A tibble with the exact Phase A point-level column set.
build_points <- function(raw_dir, report_dir = here::here("reports")) {
  started_at <- Sys.time()
  message("[build_points] reading raw MCP files")

  mcp_dir <- if (dir.exists(file.path(raw_dir, "mcp"))) file.path(raw_dir, "mcp") else raw_dir
  matches_path <- find_first_file(mcp_dir, c("charting-m-matches.csv", "mini_matches.csv"))
  point_paths <- find_point_files(mcp_dir)
  if (length(point_paths) == 0L) {
    stop("no MCP point files found in ", mcp_dir, call. = FALSE)
  }

  matches_raw <- suppressWarnings(readr::read_csv(matches_path, show_col_types = FALSE, progress = FALSE))
  match_parse_issues <- nrow(readr::problems(matches_raw))
  if (match_parse_issues > 0L) {
    message("[build_points] match-file parse issues: ", match_parse_issues)
  }
  matches <- rename_mcp_match_columns(matches_raw)
  duplicate_match_ids <- matches |>
    count(.data$match_id, name = "rows") |>
    filter(.data$rows > 1L)
  if (nrow(duplicate_match_ids) > 0L) {
    message("[build_points] duplicate match_id rows in matches file: ", nrow(duplicate_match_ids), "; keeping best metadata row")
  }
  matches <- matches |>
    mutate(
      metadata_score = as.integer(!is.na(.data$p1) & !.data$p1 %in% c("R", "L", "")) +
        as.integer(!is.na(.data$p2) & !.data$p2 %in% c("R", "L", "")) +
        as.integer(!is.na(.data$date_int)) +
        as.integer(.data$best_of %in% c(3L, 5L))
    ) |>
    arrange(.data$match_id, desc(.data$metadata_score)) |>
    distinct(.data$match_id, .keep_all = TRUE) |>
    select(-"metadata_score")

  raw_points <- purrr::map_dfr(
    point_paths,
    \(path) readr::read_csv(path, col_types = mcp_point_col_types(), show_col_types = FALSE, progress = FALSE)
  )
  raw_n <- nrow(raw_points)
  message("[build_points] raw points: ", raw_n)

  point_scores <- classify_point_scores(raw_points$Pts, raw_points$Gm1, raw_points$Gm2)
  raw_points <- raw_points |>
    mutate(
      raw_count_outside_66 = point_scores$raw_count_outside_66,
      score_parseable = point_scores$score_parseable,
      tiebreak = infer_tiebreak(.data$match_id, .data$Set1, .data$Set2, .data$Gm1, .data$Gm2, .data$Pts)
    )

  parsed_scores <- parse_points(raw_points$Pts, raw_points$tiebreak, raw_points$Svr)

  parsed <- raw_points |>
    mutate(
      pt = suppressWarnings(as.integer(.data$Pt)),
      sets_p1 = suppressWarnings(as.integer(.data$Set1)),
      sets_p2 = suppressWarnings(as.integer(.data$Set2)),
      games_p1 = suppressWarnings(as.integer(.data$Gm1)),
      games_p2 = suppressWarnings(as.integer(.data$Gm2)),
      server = suppressWarnings(as.integer(.data$Svr)),
      pt_winner = suppressWarnings(as.integer(.data$PtWinner))
    ) |>
    bind_cols(parsed_scores) |>
    left_join(matches, by = "match_id", relationship = "many-to-one") |>
    mutate(
      date = as.Date(as.character(.data$date_int), format = "%Y%m%d"),
      points_played = .data$pt
    )

  match_drop_inputs <- bind_rows(
    parsed |>
      filter(.data$raw_count_outside_66) |>
      distinct(.data$match_id, .data$tournament) |>
      mutate(reason = "non-standard set format"),
    parsed |>
      filter(!.data$best_of %in% c(3L, 5L) | is.na(.data$best_of)) |>
      distinct(.data$match_id, .data$tournament) |>
      mutate(reason = "invalid best_of"),
    parsed |>
      filter(
        !.data$score_parseable | is.na(.data$pt) | is.na(.data$date) |
          is.na(.data$sets_p1) | is.na(.data$sets_p2) | is.na(.data$games_p1) |
          is.na(.data$games_p2) | is.na(.data$pts_p1) | is.na(.data$pts_p2) |
          !.data$server %in% c(1L, 2L) | !.data$pt_winner %in% c(1L, 2L) |
          is.na(.data$p1) | is.na(.data$p2)
      ) |>
      distinct(.data$match_id, .data$tournament) |>
      mutate(reason = "point parse failure")
  ) |>
    distinct(.data$match_id, .keep_all = TRUE)

  parsed_ok <- parsed |>
    anti_join(match_drop_inputs |> select("match_id"), by = "match_id")
  parsed_ok_n <- nrow(parsed_ok)
  message("[build_points] after parse/drop-screen rows: ", parsed_ok_n)

  after_date <- parsed_ok |>
    filter(.data$date >= as.Date("2011-01-01"))
  after_date_n <- nrow(after_date)
  message("[build_points] after >=2011 filter: ", after_date_n)

  validation <- validate_matches(after_date)
  all_drops <- bind_rows(
    match_drop_inputs |> select("match_id", "tournament", "reason"),
    validation$drops
  ) |>
    distinct(.data$match_id, .keep_all = TRUE)

  if (nrow(all_drops) > 0L) {
    print(all_drops |> count(.data$reason, name = "matches"))
  }
  message("[build_points] dropped incomplete/invalid matches: ", nrow(all_drops))

  complete_ids <- validation$summary |>
    filter(.data$valid) |>
    anti_join(all_drops |> select("match_id"), by = "match_id") |>
    select("match_id", "p1_wins_match")

  result <- after_date |>
    inner_join(complete_ids, by = "match_id") |>
    arrange(.data$date, .data$match_id, .data$pt) |>
    select(all_of(point_columns))

  write_build_report(
    raw_n = raw_n,
    parsed_n = parsed_ok_n,
    after_date_n = after_date_n,
    final_n = nrow(result),
    drops = all_drops,
    duplicate_match_ids = duplicate_match_ids,
    match_parse_issues = match_parse_issues,
    report_dir = report_dir
  )

  message("[build_points] final rows: ", nrow(result))
  elapsed <- difftime(Sys.time(), started_at, units = "secs")
  message("[build_points] finished in ", round(as.numeric(elapsed), 1), " seconds")
  result
}

#' Find First Existing Candidate File
#'
#' @param dir Directory to search.
#' @param candidates Candidate basenames in priority order.
#' @return Path to the first existing file.
find_first_file <- function(dir, candidates) {
  paths <- file.path(dir, candidates)
  found <- paths[file.exists(paths)]
  if (length(found) == 0L) {
    stop("none of these files found in ", dir, ": ", paste(candidates, collapse = ", "), call. = FALSE)
  }
  found[[1]]
}

#' Find MCP Point Files
#'
#' @param dir Directory to search.
#' @return Sorted point-file paths.
find_point_files <- function(dir) {
  paths <- list.files(dir, pattern = "^(charting-m-points.*|mini_points)\\.csv$", full.names = TRUE)
  sort(paths)
}

#' Standardize MCP Match Columns
#'
#' @param matches Raw MCP matches tibble.
#' @return Tibble with match metadata columns used by Phase A.
rename_mcp_match_columns <- function(matches) {
  nm <- names(matches)
  names(matches) <- nm |>
    str_replace_all(" ", "_") |>
    str_replace_all("\\?", "") |>
    tolower()

  if (!"final_tb" %in% names(matches)) {
    matches$final_tb <- NA_character_
  }

  matches |>
    transmute(
      match_id = .data$match_id,
      p1 = .data$player_1,
      p2 = .data$player_2,
      date_int = suppressWarnings(as.integer(.data$date)),
      tournament = .data$tournament,
      round = .data$round,
      surface = .data$surface,
      best_of = suppressWarnings(as.integer(.data$best_of)),
      final_tb = dplyr::coalesce(as.character(.data$final_tb), "")
    )
}

#' Classify Raw Point-Score Strings
#'
#' @param pts Raw MCP point-score strings.
#' @param gm1 P1 games before point.
#' @param gm2 P2 games before point.
#' @return Tibble with score classification flags.
classify_point_scores <- function(pts, gm1, gm2) {
  pts_chr <- trimws(as.character(pts))
  parts <- stringr::str_split_fixed(pts_chr, "-", 2)
  left <- toupper(parts[, 1])
  right <- toupper(parts[, 2])
  numeric_pair <- stringr::str_detect(pts_chr, "^[0-9]+-[0-9]+$")
  tennis_value <- function(x) x %in% c("0", "15", "30", "40", "AD")
  tennis_pair <- tennis_value(left) & tennis_value(right)
  raw_non_tennis <- numeric_pair & !(left %in% c("0", "15", "30", "40") & right %in% c("0", "15", "30", "40"))
  gm1_i <- suppressWarnings(as.integer(gm1))
  gm2_i <- suppressWarnings(as.integer(gm2))

  tibble(
    numeric_pair = numeric_pair,
    tennis_pair = tennis_pair,
    raw_non_tennis = raw_non_tennis,
    score_parseable = numeric_pair | tennis_pair,
    raw_count_outside_66 = raw_non_tennis & !(gm1_i == 6L & gm2_i == 6L)
  )
}

#' Infer Tiebreak Point Rows
#'
#' A tiebreak segment is a 6-6 game segment whose point scores include raw
#' tiebreak counts. `TbSet` is deliberately ignored because it marks set rules,
#' not points inside a tiebreak.
#'
#' @param match_id Match ids.
#' @param set1 P1 sets before point.
#' @param set2 P2 sets before point.
#' @param gm1 P1 games before point.
#' @param gm2 P2 games before point.
#' @param pts Raw point-score strings.
#' @return Logical vector.
infer_tiebreak <- function(match_id, set1, set2, gm1, gm2, pts) {
  scores <- classify_point_scores(pts, gm1, gm2)
  key <- paste(match_id, set1, set2, gm1, gm2, sep = "\r")
  is_66 <- suppressWarnings(as.integer(gm1)) == 6L & suppressWarnings(as.integer(gm2)) == 6L
  segment_has_raw <- ave(scores$raw_non_tennis, key, FUN = function(x) any(x, na.rm = TRUE))
  is_66 & as.logical(segment_has_raw)
}

#' Parse Point Scores
#'
#' @param pts Raw MCP point-score strings.
#' @param tiebreak Logical vector identifying tiebreak rows.
#' @param server Server vector. Non-tiebreak MCP scores are server-returner
#' scores and are converted into P1/P2 points with this column.
#' @return Tibble with `pts_p1` and `pts_p2`.
parse_points <- function(pts, tiebreak, server = rep(1L, length(pts))) {
  parts <- stringr::str_split_fixed(as.character(pts), "-", 2)
  p1 <- rep(NA_integer_, length(pts))
  p2 <- rep(NA_integer_, length(pts))
  normal_map <- c("0" = 0L, "15" = 1L, "30" = 2L, "40" = 3L, "AD" = 4L)

  normal <- !tiebreak
  server_i <- suppressWarnings(as.integer(server))
  server_pts <- unname(normal_map[toupper(parts[normal, 1])])
  return_pts <- unname(normal_map[toupper(parts[normal, 2])])
  normal_idx <- which(normal)
  p1[normal_idx] <- ifelse(server_i[normal_idx] == 1L, server_pts, return_pts)
  p2[normal_idx] <- ifelse(server_i[normal_idx] == 1L, return_pts, server_pts)

  tb_idx <- which(tiebreak)
  tb_server_pts <- suppressWarnings(as.integer(parts[tb_idx, 1]))
  tb_return_pts <- suppressWarnings(as.integer(parts[tb_idx, 2]))
  p1[tb_idx] <- ifelse(server_i[tb_idx] == 1L, tb_server_pts, tb_return_pts)
  p2[tb_idx] <- ifelse(server_i[tb_idx] == 1L, tb_return_pts, tb_server_pts)

  tibble(pts_p1 = p1, pts_p2 = p2)
}

#' Validate Match Point Sequences
#'
#' @param points Parsed point rows.
#' @return List containing per-match summary and dropped-match reasons.
validate_matches <- function(points) {
  groups <- split(seq_len(nrow(points)), points$match_id)
  rows <- lapply(groups, \(idx) validate_one_match_vectors(points, idx))
  summary <- bind_rows(rows)
  drops <- summary |>
    filter(!.data$valid) |>
    select("match_id", "tournament", "reason")
  list(summary = summary, drops = drops)
}

#' Validate One Match Using Plain Vectors
#'
#' @param points Parsed point rows.
#' @param idx Row indices for one match.
#' @return One-row tibble with validity, reason, and target.
validate_one_match_vectors <- function(points, idx) {
  ord <- idx[order(points$pt[idx])]
  best_of <- points$best_of[ord][[1]]
  target_sets <- ceiling(best_of / 2)

  sets_p1 <- points$sets_p1[ord]
  sets_p2 <- points$sets_p2[ord]
  games_p1 <- points$games_p1[ord]
  games_p2 <- points$games_p2[ord]
  pts_p1 <- points$pts_p1[ord]
  pts_p2 <- points$pts_p2[ord]
  pt_winner <- points$pt_winner[ord]
  tiebreak <- points$tiebreak[ord]

  s1 <- 0L
  s2 <- 0L
  g1 <- 0L
  g2 <- 0L
  p1 <- 0L
  p2 <- 0L
  reason <- NA_character_
  terminal <- FALSE
  winner <- NA_integer_

  for (i in seq_along(ord)) {
    if (
      sets_p1[[i]] != s1 || sets_p2[[i]] != s2 ||
        games_p1[[i]] != g1 || games_p2[[i]] != g2 ||
        pts_p1[[i]] != p1 || pts_p2[[i]] != p2
    ) {
      reason <- "state sequence mismatch"
      break
    }

    state <- advance_score_state_fast(s1, s2, g1, g2, p1, p2, pt_winner[[i]], tiebreak[[i]])
    s1 <- state[[1]]
    s2 <- state[[2]]
    g1 <- state[[3]]
    g2 <- state[[4]]
    p1 <- state[[5]]
    p2 <- state[[6]]

    if (is.na(p1) || is.na(p2)) {
      reason <- "state sequence mismatch"
      break
    }

    if (s1 >= target_sets || s2 >= target_sets) {
      terminal <- TRUE
      winner <- ifelse(s1 > s2, 1L, 2L)
      if (i != length(ord)) {
        reason <- "points after match end"
      }
      break
    }
  }

  valid <- is.na(reason) && terminal
  if (!terminal && is.na(reason)) {
    reason <- "incomplete match"
  }

  tibble(
    match_id = points$match_id[ord][[1]],
    tournament = points$tournament[ord][[1]],
    valid = valid,
    reason = reason,
    p1_wins_match = ifelse(valid, as.integer(winner == 1L), NA_integer_)
  )
}

#' Advance Tennis Score By One Point
#'
#' @param s1 P1 sets before point.
#' @param s2 P2 sets before point.
#' @param g1 P1 games before point.
#' @param g2 P2 games before point.
#' @param p1 P1 points before point.
#' @param p2 P2 points before point.
#' @param point_winner Point winner, 1 or 2.
#' @param tiebreak Whether the current point is in a tiebreak.
#' @return Integer vector c(s1, s2, g1, g2, p1, p2).
advance_score_state_fast <- function(s1, s2, g1, g2, p1, p2, point_winner, tiebreak) {
  if (isTRUE(tiebreak)) {
    if (point_winner == 1L) p1 <- p1 + 1L else p2 <- p2 + 1L
    if ((p1 >= 7L || p2 >= 7L) && abs(p1 - p2) >= 2L) {
      if (p1 > p2) s1 <- s1 + 1L else s2 <- s2 + 1L
      return(c(s1, s2, 0L, 0L, 0L, 0L))
    }
    return(c(s1, s2, g1, g2, p1, p2))
  }

  if (point_winner == 1L) {
    next_points <- advance_game_points_fast(p1, p2)
    p1 <- next_points[[1]]
    p2 <- next_points[[2]]
    game_winner <- if (next_points[[3]] == 1L) 1L else NA_integer_
  } else {
    next_points <- advance_game_points_fast(p2, p1)
    p2 <- next_points[[1]]
    p1 <- next_points[[2]]
    game_winner <- if (next_points[[3]] == 1L) 2L else NA_integer_
  }

  if (is.na(game_winner)) {
    return(c(s1, s2, g1, g2, p1, p2))
  }

  if (game_winner == 1L) g1 <- g1 + 1L else g2 <- g2 + 1L
  p1 <- 0L
  p2 <- 0L

  if ((g1 >= 6L || g2 >= 6L) && abs(g1 - g2) >= 2L) {
    if (g1 > g2) s1 <- s1 + 1L else s2 <- s2 + 1L
    return(c(s1, s2, 0L, 0L, 0L, 0L))
  }

  c(s1, s2, g1, g2, p1, p2)
}

#' Advance Non-Tiebreak Game Points
#'
#' @param a Points for the player who won the point.
#' @param b Opponent points.
#' @return Integer vector c(a, b, game_won).
advance_game_points_fast <- function(a, b) {
  if (a <= 2L) return(c(a + 1L, b, 0L))
  if (a == 3L && b <= 2L) return(c(0L, 0L, 1L))
  if (a == 3L && b == 3L) return(c(4L, 3L, 0L))
  if (a == 3L && b == 4L) return(c(3L, 3L, 0L))
  if (a == 4L && b == 3L) return(c(0L, 0L, 1L))
  c(NA_integer_, NA_integer_, 0L)
}

#' Write Build Report
#'
#' @param raw_n Raw point rows.
#' @param parsed_n Rows after parse/drop screen.
#' @param after_date_n Rows after date filter.
#' @param final_n Final rows returned.
#' @param drops Dropped match reasons.
#' @param duplicate_match_ids Duplicate match ids from matches file.
#' @return Writes `reports/build_report.md`.
write_build_report <- function(raw_n, parsed_n, after_date_n, final_n, drops, duplicate_match_ids, match_parse_issues = 0L, report_dir = here::here("reports")) {
  fs::dir_create(report_dir)
  drop_counts <- drops |> count(.data$reason, name = "matches")
  nonstandard_tournaments <- drops |>
    filter(.data$reason == "non-standard set format") |>
    count(.data$tournament, sort = TRUE, name = "matches")

  lines <- c(
    "# Build Report",
    "",
    paste0("- Raw point rows: ", raw_n),
    paste0("- Rows after parse/drop screen: ", parsed_n),
    paste0("- Rows after >=2011 filter: ", after_date_n),
    paste0("- Final point rows after match drops: ", final_n),
    paste0("- Match-file parse issues: ", match_parse_issues),
    paste0("- Duplicate match_id values in matches file: ", nrow(duplicate_match_ids)),
    "",
    "## Drop Reasons",
    "",
    if (nrow(drop_counts) == 0L) {
      "No dropped matches."
    } else {
      c("| reason | matches |", "|---|---:|", paste0("| ", drop_counts$reason, " | ", drop_counts$matches, " |"))
    },
    "",
    "## Non-Standard Set Format Tournaments",
    "",
    if (nrow(nonstandard_tournaments) == 0L) {
      "No non-standard set format tournaments."
    } else {
      c(
        "| tournament | matches |",
        "|---|---:|",
        paste0("| ", nonstandard_tournaments$tournament, " | ", nonstandard_tournaments$matches, " |")
      )
    }
  )

  writeLines(lines, file.path(report_dir, "build_report.md"))
}

#' MCP Point Column Types
#'
#' @return Readr column specification for MCP point files.
mcp_point_col_types <- function() {
  readr::cols(
    match_id = readr::col_character(),
    Pt = readr::col_integer(),
    Set1 = readr::col_integer(),
    Set2 = readr::col_integer(),
    Gm1 = readr::col_integer(),
    Gm2 = readr::col_integer(),
    Pts = readr::col_character(),
    `Gm#` = readr::col_character(),
    TbSet = readr::col_logical(),
    Svr = readr::col_integer(),
    `1st` = readr::col_character(),
    `2nd` = readr::col_character(),
    Notes = readr::col_character(),
    PtWinner = readr::col_integer()
  )
}
