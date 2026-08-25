testthat::test_that("fit baseline helpers smoke-test on fixture-shaped points", {
  source(here::here("R", "build_points.R"))
  source(here::here("R", "markov.R"))
  source(here::here("R", "split.R"))
  source(here::here("R", "fit_baseline.R"))

  points <- build_points(here::here("tests", "fixtures"), report_dir = tempdir()) |>
    dplyr::mutate(
      p1_wins_match = as.integer(dplyr::row_number() %% 3L != 0L),
      best_of = dplyr::if_else(dplyr::row_number() <= 10L, 5L, .data$best_of),
      rank_diff_log = 0.1,
      rankpts_diff = 100,
      serve_pct_p1 = 0.64,
      serve_pct_p2 = 0.61,
      return_pct_p1 = 0.39,
      return_pct_p2 = 0.36,
      prior_missing = 0L,
      split = factor(dplyr::if_else(dplyr::row_number() <= 90L, "train", "valid"), levels = c("train", "valid", "test"))
    ) |>
    add_model_features() |>
    add_markov_probabilities()

  model <- glm(
    p1_wins_match ~ sets_p1 + sets_p2 + games_p1 + games_p2 + pts_p1 + pts_p2 +
      server_f + tiebreak + best_of_f + rank_diff_log_imp + rankpts_diff_imp +
      serve_pct_p1_imp + serve_pct_p2_imp + return_pct_p1_imp + return_pct_p2_imp +
      prior_missing + logit_markov,
    data = points |> dplyr::filter(.data$split == "train") |> dplyr::mutate(logit_markov = qlogis(.data$markov_prob)),
    family = binomial(),
    model = FALSE,
    y = FALSE
  )

  valid <- points |> dplyr::filter(.data$split == "valid") |> dplyr::mutate(logit_markov = qlogis(.data$markov_prob))
  pred <- suppressWarnings(predict(model, newdata = valid, type = "response"))
  metrics <- metric_row(valid, "valid", "lr_baseline", pred)
  testthat::expect_equal(metrics$model, "lr_baseline")
  testthat::expect_true(is.finite(metrics$log_loss))
})
