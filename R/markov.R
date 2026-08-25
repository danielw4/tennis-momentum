#' Probability Server Holds From Game Start
#'
#' Closed-form hold probability from 0-0 for a server with point-win probability
#' `p`. The deuce subproblem is `p^2 / (p^2 + (1 - p)^2)`.
#'
#' @param p Server point-win probability.
#' @return Probability the server wins the game.
p_game <- function(p) {
  vapply(p, function(pp) {
    qq <- 1 - pp
    deuce <- pp^2 / (pp^2 + qq^2)
    pp^4 * (1 + 4 * qq + 10 * qq^2) + 20 * pp^3 * qq^3 * deuce
  }, numeric(1))
}

#' Probability P1 Wins A Tiebreak When P1 Serves First
#'
#' Computes the exact tiebreak recursion to seven points, win by two. For extended
#' deuce states, it uses the closed two-point-cycle solution.
#'
#' @param p P1 serve point-win probability.
#' @param q P2 serve point-win probability.
#' @return Probability P1 wins the tiebreak.
p_tiebreak <- function(p, q) {
  mapply(
    function(pp, qq) p_tiebreak_state(pp, qq, 0L, 0L, 1L),
    p,
    q
  )
}

#' Probability P1 Wins A Set From A Game State
#'
#' Game-level set recursion. Simplification: every set is treated as a tiebreak
#' set, including final sets and pre-2022 Slam final sets.
#'
#' @param p P1 serve point-win probability.
#' @param q P2 serve point-win probability.
#' @param best_of Match length; accepted for API symmetry and documentation.
#' @param games_p1 P1 games in current set.
#' @param games_p2 P2 games in current set.
#' @param server Server of the next game, 1 or 2.
#' @return Probability P1 wins the set.
p_set <- function(p, q, best_of = 3L, games_p1 = 0L, games_p2 = 0L, server = 1L) {
  mapply(
    function(pp, qq, bo, g1, g2, srv) p_set_one(pp, qq, as.integer(g1), as.integer(g2), as.integer(srv)),
    p,
    q,
    best_of,
    games_p1,
    games_p2,
    server
  )
}

#' Probability P1 Wins Match From Arbitrary Score State
#'
#' O'Malley-style score-state recursion using current score before a point is
#' played. All sets use a 6-6 tiebreak simplification.
#'
#' @param p P1 serve point-win probability.
#' @param q P2 serve point-win probability.
#' @param sets_p1 Sets won by P1 before the point.
#' @param sets_p2 Sets won by P2 before the point.
#' @param games_p1 Games won by P1 in current set before the point.
#' @param games_p2 Games won by P2 in current set before the point.
#' @param pts_p1 Points won by P1 in current game before the point.
#' @param pts_p2 Points won by P2 in current game before the point.
#' @param server Server of the current point, 1 or 2.
#' @param best_of Best-of value, 3 or 5.
#' @param tiebreak Whether the current game is a tiebreak.
#' @return Probability P1 wins the match.
p_match <- function(
    p,
    q,
    sets_p1 = 0L,
    sets_p2 = 0L,
    games_p1 = 0L,
    games_p2 = 0L,
    pts_p1 = 0L,
    pts_p2 = 0L,
    server = 1L,
    best_of = 3L,
    tiebreak = FALSE) {
  mapply(
    p_match_one,
    p,
    q,
    sets_p1,
    sets_p2,
    games_p1,
    games_p2,
    pts_p1,
    pts_p2,
    server,
    best_of,
    tiebreak
  )
}

#' Probability P1 Wins Match For Many States With Shared Memoization
#'
#' Evaluates many score states that share one `(p, q, best_of)` tuple, reusing
#' recursion caches across states.
#'
#' @param p P1 serve point-win probability.
#' @param q P2 serve point-win probability.
#' @param best_of Best-of value, 3 or 5.
#' @param sets_p1 Sets won by P1 before the point.
#' @param sets_p2 Sets won by P2 before the point.
#' @param games_p1 Games won by P1 in current set before the point.
#' @param games_p2 Games won by P2 in current set before the point.
#' @param pts_p1 Points won by P1 in current game before the point.
#' @param pts_p2 Points won by P2 in current game before the point.
#' @param server Server of the current point, 1 or 2.
#' @param tiebreak Whether the current game is a tiebreak.
#' @return Numeric vector of match-win probabilities.
p_match_cached_states <- function(
    p,
    q,
    best_of,
    sets_p1,
    sets_p2,
    games_p1,
    games_p2,
    pts_p1,
    pts_p2,
    server,
    tiebreak) {
  target <- ceiling(as.integer(best_of) / 2)
  match_env <- new.env(parent = emptyenv())
  game_env <- new.env(parent = emptyenv())
  tb_env <- new.env(parent = emptyenv())
  p_hold <- p_game(p)
  q_hold <- p_game(q)

  game_state <- function(point_prob, a, b) {
    key <- paste(round(point_prob, 4), a, b, sep = ":")
    if (exists(key, game_env, inherits = FALSE)) return(get(key, game_env))
    deuce <- point_prob^2 / (point_prob^2 + (1 - point_prob)^2)
    rec <- function(x, y) {
      if (x >= 4L && x - y >= 2L) return(1)
      if (y >= 4L && y - x >= 2L) return(0)
      if (x == 3L && y == 3L) return(deuce)
      if (x == 4L && y == 3L) return(point_prob + (1 - point_prob) * deuce)
      if (x == 3L && y == 4L) return(point_prob * deuce)
      point_prob * rec(x + 1L, y) + (1 - point_prob) * rec(x, y + 1L)
    }
    out <- rec(as.integer(a), as.integer(b))
    assign(key, out, game_env)
    out
  }

  tiebreak_state <- function(a, b, srv) {
    key <- paste(a, b, srv, sep = ":")
    if (exists(key, tb_env, inherits = FALSE)) return(get(key, tb_env))
    rec <- function(x, y, s) {
      if ((x >= 7L || y >= 7L) && abs(x - y) >= 2L) return(as.numeric(x > y))
      if (x >= 6L && y >= 6L) {
        point_prob <- if (s == 1L) p else 1 - q
        next_srv <- next_tb_server(s, x + y)
        next_prob <- if (next_srv == 1L) p else 1 - q
        if (x == y) {
          win_two <- point_prob * next_prob
          lose_two <- (1 - point_prob) * (1 - next_prob)
          return(win_two / (win_two + lose_two))
        }
        if (x == y + 1L) return(point_prob + (1 - point_prob) * rec(x, y + 1L, next_srv))
        if (y == x + 1L) return(point_prob * rec(x + 1L, y, next_srv))
      }
      point_prob <- if (s == 1L) p else 1 - q
      next_srv <- next_tb_server(s, x + y)
      point_prob * rec(x + 1L, y, next_srv) + (1 - point_prob) * rec(x, y + 1L, next_srv)
    }
    out <- rec(as.integer(a), as.integer(b), as.integer(srv))
    assign(key, out, tb_env)
    out
  }

  match_after_game <- function(s1, s2, g1, g2, next_server) {
    key <- paste(s1, s2, g1, g2, next_server, sep = ":")
    if (exists(key, match_env, inherits = FALSE)) return(get(key, match_env))
    if (s1 >= target) return(1)
    if (s2 >= target) return(0)

    if (g1 == g2 && g1 >= 6L) {
      tb <- tiebreak_state(0L, 0L, next_server)
      out <- tb * match_after_game(s1 + 1L, s2, 0L, 0L, 3L - next_server) +
        (1 - tb) * match_after_game(s1, s2 + 1L, 0L, 0L, 3L - next_server)
      assign(key, out, match_env)
      return(out)
    }

    game_p1 <- if (next_server == 1L) p_hold else 1 - q_hold
    after_game <- function(winner) {
      ns1 <- s1
      ns2 <- s2
      ng1 <- g1
      ng2 <- g2
      if (winner == 1L) ng1 <- ng1 + 1L else ng2 <- ng2 + 1L
      following_server <- 3L - next_server
      if ((ng1 >= 6L || ng2 >= 6L) && abs(ng1 - ng2) >= 2L) {
        if (ng1 > ng2) ns1 <- ns1 + 1L else ns2 <- ns2 + 1L
        return(match_after_game(ns1, ns2, 0L, 0L, following_server))
      }
      match_after_game(ns1, ns2, ng1, ng2, following_server)
    }
    out <- game_p1 * after_game(1L) + (1 - game_p1) * after_game(2L)
    assign(key, out, match_env)
    out
  }

  eval_one <- function(s1, s2, g1, g2, a, b, srv, tb) {
    if (s1 >= target) return(1)
    if (s2 >= target) return(0)
    if (isTRUE(tb)) {
      current_game_p1 <- tiebreak_state(a, b, srv)
    } else if (srv == 1L) {
      current_game_p1 <- game_state(p, a, b)
    } else {
      current_game_p1 <- 1 - game_state(q, b, a)
    }

    after_current <- function(winner) {
      ns1 <- s1
      ns2 <- s2
      ng1 <- g1
      ng2 <- g2
      if (isTRUE(tb)) {
        if (winner == 1L) ns1 <- ns1 + 1L else ns2 <- ns2 + 1L
        first_server <- infer_tb_first_server(srv, a + b)
        return(match_after_game(ns1, ns2, 0L, 0L, 3L - first_server))
      }
      if (winner == 1L) ng1 <- ng1 + 1L else ng2 <- ng2 + 1L
      next_server <- 3L - srv
      if ((ng1 >= 6L || ng2 >= 6L) && abs(ng1 - ng2) >= 2L) {
        if (ng1 > ng2) ns1 <- ns1 + 1L else ns2 <- ns2 + 1L
        return(match_after_game(ns1, ns2, 0L, 0L, next_server))
      }
      match_after_game(ns1, ns2, ng1, ng2, next_server)
    }

    current_game_p1 * after_current(1L) + (1 - current_game_p1) * after_current(2L)
  }

  mapply(
    eval_one,
    as.integer(sets_p1),
    as.integer(sets_p2),
    as.integer(games_p1),
    as.integer(games_p2),
    as.integer(pts_p1),
    as.integer(pts_p2),
    as.integer(server),
    as.logical(tiebreak)
  )
}

#' Scalar Match Probability Helper
#'
#' @param p P1 serve point-win probability.
#' @param q P2 serve point-win probability.
#' @return Probability P1 wins the match.
p_match_one <- function(p, q, sets_p1, sets_p2, games_p1, games_p2, pts_p1, pts_p2, server, best_of, tiebreak) {
  sets_p1 <- as.integer(sets_p1)
  sets_p2 <- as.integer(sets_p2)
  games_p1 <- as.integer(games_p1)
  games_p2 <- as.integer(games_p2)
  pts_p1 <- as.integer(pts_p1)
  pts_p2 <- as.integer(pts_p2)
  server <- as.integer(server)
  best_of <- as.integer(best_of)
  target <- ceiling(best_of / 2)

  if (sets_p1 >= target) return(1)
  if (sets_p2 >= target) return(0)

  env <- new.env(parent = emptyenv())
  match_after_game <- function(s1, s2, g1, g2, next_server) {
    key <- paste(s1, s2, g1, g2, next_server, sep = ":")
    if (exists(key, env, inherits = FALSE)) return(get(key, env))

    if (s1 >= target) return(1)
    if (s2 >= target) return(0)

    if (g1 == g2 && g1 >= 6L) {
      tb <- p_tiebreak_state(p, q, 0L, 0L, next_server)
      out <- tb * match_after_game(s1 + 1L, s2, 0L, 0L, 3L - next_server) +
        (1 - tb) * match_after_game(s1, s2 + 1L, 0L, 0L, 3L - next_server)
      assign(key, out, env)
      return(out)
    }

    game_p1 <- if (next_server == 1L) p_game(p) else 1 - p_game(q)
    out <- game_p1 * after_completed_game(s1, s2, g1, g2, 1L, next_server) +
      (1 - game_p1) * after_completed_game(s1, s2, g1, g2, 2L, next_server)
    assign(key, out, env)
    out
  }

  after_completed_game <- function(s1, s2, g1, g2, winner, old_server) {
    if (winner == 1L) g1 <- g1 + 1L else g2 <- g2 + 1L
    next_server <- 3L - old_server

    if ((g1 >= 6L || g2 >= 6L) && abs(g1 - g2) >= 2L) {
      if (g1 > g2) s1 <- s1 + 1L else s2 <- s2 + 1L
      return(match_after_game(s1, s2, 0L, 0L, next_server))
    }

    match_after_game(s1, s2, g1, g2, next_server)
  }

  if (isTRUE(tiebreak)) {
    current_game_p1 <- p_tiebreak_state(p, q, pts_p1, pts_p2, server)
  } else if (server == 1L) {
    current_game_p1 <- p_game_state(p, pts_p1, pts_p2)
  } else {
    current_game_p1 <- 1 - p_game_state(q, pts_p2, pts_p1)
  }

  after_current <- function(winner) {
    s1 <- sets_p1
    s2 <- sets_p2
    g1 <- games_p1
    g2 <- games_p2

    if (isTRUE(tiebreak)) {
      if (winner == 1L) s1 <- s1 + 1L else s2 <- s2 + 1L
      first_server <- infer_tb_first_server(server, pts_p1 + pts_p2)
      return(match_after_game(s1, s2, 0L, 0L, 3L - first_server))
    }

    if (winner == 1L) g1 <- g1 + 1L else g2 <- g2 + 1L
    next_server <- 3L - server
    if ((g1 >= 6L || g2 >= 6L) && abs(g1 - g2) >= 2L) {
      if (g1 > g2) s1 <- s1 + 1L else s2 <- s2 + 1L
      return(match_after_game(s1, s2, 0L, 0L, next_server))
    }

    match_after_game(s1, s2, g1, g2, next_server)
  }

  current_game_p1 * after_current(1L) + (1 - current_game_p1) * after_current(2L)
}

#' Probability Server Wins Game From Point State
#'
#' @param p Server point-win probability.
#' @param server_points Server points on 0/1/2/3/4 scale.
#' @param return_points Returner points on 0/1/2/3/4 scale.
#' @return Probability the server wins the game.
p_game_state <- function(p, server_points, return_points) {
  server_points <- as.integer(server_points)
  return_points <- as.integer(return_points)
  deuce <- p^2 / (p^2 + (1 - p)^2)
  env <- new.env(parent = emptyenv())

  rec <- function(a, b) {
    if (a >= 4L && a - b >= 2L) return(1)
    if (b >= 4L && b - a >= 2L) return(0)
    if (a == 3L && b == 3L) return(deuce)
    if (a == 4L && b == 3L) return(p + (1 - p) * deuce)
    if (a == 3L && b == 4L) return(p * deuce)

    key <- paste(a, b, sep = ":")
    if (exists(key, env, inherits = FALSE)) return(get(key, env))
    out <- p * rec(a + 1L, b) + (1 - p) * rec(a, b + 1L)
    assign(key, out, env)
    out
  }

  rec(server_points, return_points)
}

#' Probability P1 Wins Tiebreak From State
#'
#' @param p P1 serve point-win probability.
#' @param q P2 serve point-win probability.
#' @param pts_p1 P1 tiebreak points.
#' @param pts_p2 P2 tiebreak points.
#' @param server Current point server.
#' @return Probability P1 wins the tiebreak.
p_tiebreak_state <- function(p, q, pts_p1, pts_p2, server) {
  pts_p1 <- as.integer(pts_p1)
  pts_p2 <- as.integer(pts_p2)
  server <- as.integer(server)
  env <- new.env(parent = emptyenv())

  rec <- function(a, b, srv) {
    if ((a >= 7L || b >= 7L) && abs(a - b) >= 2L) {
      return(as.numeric(a > b))
    }

    if (a >= 6L && b >= 6L) {
      point_prob <- if (srv == 1L) p else 1 - q
      next_srv <- next_tb_server(srv, a + b)
      next_prob <- if (next_srv == 1L) p else 1 - q

      if (a == b) {
        win_two <- point_prob * next_prob
        lose_two <- (1 - point_prob) * (1 - next_prob)
        return(win_two / (win_two + lose_two))
      }
      if (a == b + 1L) {
        return(point_prob + (1 - point_prob) * rec(a, b + 1L, next_srv))
      }
      if (b == a + 1L) {
        return(point_prob * rec(a + 1L, b, next_srv))
      }
    }

    key <- paste(a, b, srv, sep = ":")
    if (exists(key, env, inherits = FALSE)) return(get(key, env))
    point_prob <- if (srv == 1L) p else 1 - q
    next_srv <- next_tb_server(srv, a + b)
    out <- point_prob * rec(a + 1L, b, next_srv) + (1 - point_prob) * rec(a, b + 1L, next_srv)
    assign(key, out, env)
    out
  }

  rec(pts_p1, pts_p2, server)
}

#' Advance Tiebreak Server
#'
#' @param server Current server.
#' @param total_points_before Tiebreak points played before current point.
#' @return Server for the next point.
next_tb_server <- function(server, total_points_before) {
  total_after <- total_points_before + 1L
  if (total_after %% 2L == 1L) {
    3L - server
  } else {
    server
  }
}

#' Infer Tiebreak First Server
#'
#' @param current_server Current point server.
#' @param total_points_before Tiebreak points played before current point.
#' @return Inferred first tiebreak server.
infer_tb_first_server <- function(current_server, total_points_before) {
  if (tb_server_at(1L, total_points_before) == current_server) 1L else 2L
}

#' Tiebreak Server At Position
#'
#' @param first_server First tiebreak server.
#' @param total_points_before Points played before the queried point.
#' @return Server at the queried point.
tb_server_at <- function(first_server, total_points_before) {
  server <- first_server
  if (total_points_before == 0L) {
    return(server)
  }
  for (i in seq_len(total_points_before)) {
    server <- next_tb_server(server, i - 1L)
  }
  server
}

#' Scalar Set Probability Helper
#'
#' @param p P1 serve point-win probability.
#' @param q P2 serve point-win probability.
#' @param games_p1 P1 games.
#' @param games_p2 P2 games.
#' @param server Next game server.
#' @return Probability P1 wins the set.
p_set_one <- function(p, q, games_p1, games_p2, server) {
  env <- new.env(parent = emptyenv())
  rec <- function(g1, g2, srv) {
    if ((g1 >= 6L || g2 >= 6L) && abs(g1 - g2) >= 2L) return(as.numeric(g1 > g2))
    if (g1 == g2 && g1 >= 6L) return(p_tiebreak_state(p, q, 0L, 0L, srv))

    key <- paste(g1, g2, srv, sep = ":")
    if (exists(key, env, inherits = FALSE)) return(get(key, env))
    game_p1 <- if (srv == 1L) p_game(p) else 1 - p_game(q)
    out <- game_p1 * rec(g1 + 1L, g2, 3L - srv) + (1 - game_p1) * rec(g1, g2 + 1L, 3L - srv)
    assign(key, out, env)
    out
  }
  rec(games_p1, games_p2, server)
}
