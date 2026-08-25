#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(scales)
})

source(here::here("R", "split.R"))
source(here::here("R", "fit_baseline.R"))
source(here::here("R", "momentum.R"))

#' Run Phase B Momentum Modeling
#'
#' Loads the Phase A point table, adds momentum features, fits LR-baseline and
#' LR-momentum on the training split, evaluates validation, runs the
#' match-level block bootstrap, and writes Phase B artifacts. The test split is
#' scored only when `TENNIS_FINAL=1`.
#'
#' @return Invisibly returns a list of metrics, bootstrap, and decision objects.
run_fit_momentum <- function() {
  started_at <- Sys.time()
  message("[fit_momentum] started")

  fs::dir_create(here::here("data", "processed"))
  fs::dir_create(here::here("reports"))

  points_path <- here::here("data", "processed", "points.parquet")
  if (!file.exists(points_path)) {
    stop("data/processed/points.parquet not found; run Phase A first", call. = FALSE)
  }

  message("[fit_momentum] loading data/processed/points.parquet")
  points <- arrow::read_parquet(points_path, as_data_frame = TRUE)
  points <- ensure_phase_a_model_features(points)

  momentum_started <- Sys.time()
  points <- add_momentum_features(points)
  message("[fit_momentum] momentum features finished in ", elapsed_seconds(momentum_started), " seconds")

  train <- points |> filter(.data$split == "train")
  valid <- points |> filter(.data$split == "valid")
  test <- points |> filter(.data$split == "test")
  message("[fit_momentum] split rows train/valid/test: ", nrow(train), "/", nrow(valid), "/", nrow(test))

  if (nrow(train) == 0L) {
    stop("training split is empty", call. = FALSE)
  }
  if (nrow(valid) == 0L) {
    stop("validation split is empty", call. = FALSE)
  }

  baseline_formula <- lr_baseline_formula()
  momentum_formula <- lr_momentum_formula()

  fit_started <- Sys.time()
  message("[fit_momentum] fitting LR-baseline")
  lr_baseline <- glm(baseline_formula, data = train, family = binomial(), model = FALSE, y = FALSE)
  message("[fit_momentum] fitting LR-momentum")
  lr_momentum <- glm(momentum_formula, data = train, family = binomial(), model = FALSE, y = FALSE)
  message("[fit_momentum] model fits finished in ", elapsed_seconds(fit_started), " seconds")

  valid_predictions <- add_model_predictions(valid, lr_baseline, lr_momentum)
  valid_metrics <- evaluate_momentum_predictions(valid_predictions, "valid")

  boot_started <- Sys.time()
  valid_match_losses <- summarise_match_logloss(valid_predictions)
  bootstrap <- bootstrap_match_delta(valid_match_losses, n_resamples = 1000L, seed = 20260825L)
  arrow::write_parquet(bootstrap, here::here("data", "processed", "bootstrap_phaseB.parquet"))
  boot_summary <- summarise_bootstrap_delta(bootstrap)
  message("[fit_momentum] validation bootstrap finished in ", elapsed_seconds(boot_started), " seconds")

  delta_logloss <- compute_delta_logloss(valid_metrics)
  decision <- tibble::tibble(
    split = "valid",
    delta_logloss = delta_logloss,
    ci_lower = boot_summary$ci_lower,
    ci_upper = boot_summary$ci_upper,
    momentum_declared = (delta_logloss >= 0.002) & (boot_summary$ci_lower > 0)
  )

  group_breakdowns <- bind_rows(
    bootstrap_delta_by(valid_match_losses, "best_of", seed = 20260825L),
    bootstrap_delta_by(valid_match_losses, "surface", seed = 20260825L)
  )

  coef_table <- tidy_momentum_coefficients(lr_momentum)

  write_phase_b_metrics_md(
    path = here::here("reports", "metrics_phaseB.md"),
    metrics = valid_metrics,
    bootstrap_summary = boot_summary,
    decision = decision,
    group_breakdowns = group_breakdowns,
    coefficients = coef_table
  )
  write_phase_b_calibration_plot(valid_predictions, here::here("reports", "calibration_phaseB.png"))

  prediction_cols <- c(
    "match_id", "pt", "split", "p1_wins_match", "prob_baseline", "prob_momentum",
    "best_of", "surface", "date", "p1", "p2", "tournament", "round"
  )
  arrow::write_parquet(
    valid_predictions |> select(all_of(prediction_cols)),
    here::here("data", "processed", "valid_predictions.parquet")
  )
  saveRDS(slim_glm(lr_momentum), here::here("data", "processed", "lr_momentum.rds"))

  test_metrics <- NULL
  if (identical(Sys.getenv("TENNIS_FINAL"), "1")) {
    message("[fit_momentum] TENNIS_FINAL=1; scoring gated test split")
    test_predictions <- add_model_predictions(test, lr_baseline, lr_momentum)
    test_metrics <- evaluate_momentum_predictions(test_predictions, "test")
    test_match_losses <- summarise_match_logloss(test_predictions)
    test_bootstrap <- bootstrap_match_delta(test_match_losses, n_resamples = 1000L, seed = 20260825L)
    test_boot_summary <- summarise_bootstrap_delta(test_bootstrap)
    test_decision <- tibble::tibble(
      split = "test",
      delta_logloss = compute_delta_logloss(test_metrics),
      ci_lower = test_boot_summary$ci_lower,
      ci_upper = test_boot_summary$ci_upper,
      momentum_declared = (compute_delta_logloss(test_metrics) >= 0.002) & (test_boot_summary$ci_lower > 0)
    )
    write_phase_b_metrics_md(
      path = here::here("reports", "metrics_test.md"),
      metrics = test_metrics,
      bootstrap_summary = test_boot_summary,
      decision = test_decision,
      group_breakdowns = bind_rows(
        bootstrap_delta_by(test_match_losses, "best_of", seed = 20260825L),
        bootstrap_delta_by(test_match_losses, "surface", seed = 20260825L)
      ),
      coefficients = coef_table,
      title = "Phase B Test Metrics"
    )
  }

  print(valid_metrics)
  print(decision)

  elapsed <- difftime(Sys.time(), started_at, units = "secs")
  message("[fit_momentum] finished in ", round(as.numeric(elapsed), 1), " seconds")
  invisible(list(
    metrics = valid_metrics,
    bootstrap = bootstrap,
    bootstrap_summary = boot_summary,
    decision = decision,
    group_breakdowns = group_breakdowns,
    coefficients = coef_table,
    test_metrics = test_metrics
  ))
}

#' Ensure Phase A Modeling Features Exist
#'
#' @param points Point-level tibble loaded from Phase A.
#' @return Tibble with split, imputed priors, factors, Markov probability, and logit.
ensure_phase_a_model_features <- function(points) {
  if (!"split" %in% names(points)) {
    points <- assign_split(points)
  }
  points <- add_model_features(points)
  if (!"markov_prob" %in% names(points)) {
    message("[fit_momentum] markov_prob missing; computing Markov probabilities")
    points <- add_markov_probabilities(points)
  }
  points |>
    mutate(
      markov_prob = clamp_prob(.data$markov_prob),
      logit_markov = qlogis(.data$markov_prob)
    )
}

#' LR-baseline Formula
#'
#' @return Formula matching Phase A LR-baseline.
lr_baseline_formula <- function() {
  p1_wins_match ~ sets_p1 + sets_p2 + games_p1 + games_p2 +
    pts_p1 + pts_p2 + server_f + tiebreak + best_of_f +
    rank_diff_log_imp + rankpts_diff_imp + serve_pct_p1_imp + serve_pct_p2_imp +
    return_pct_p1_imp + return_pct_p2_imp + prior_missing + logit_markov
}

#' LR-momentum Formula
#'
#' @return Formula matching LR-baseline plus pre-registered momentum features.
lr_momentum_formula <- function() {
  update(
    lr_baseline_formula(),
    . ~ . + won_last_1 + won_last_3 + won_last_5 +
      momentum_na_1 + momentum_na_3 + momentum_na_5 +
      just_broke + won_prev_set
  )
}

#' Add Fixed Predictions From Fitted Models
#'
#' @param data Evaluation data.
#' @param lr_baseline Fitted baseline GLM.
#' @param lr_momentum Fitted momentum GLM.
#' @return Data with clamped prediction columns.
add_model_predictions <- function(data, lr_baseline, lr_momentum) {
  data |>
    mutate(
      prob_baseline = clamp_prob(predict(lr_baseline, newdata = data, type = "response")),
      prob_momentum = clamp_prob(predict(lr_momentum, newdata = data, type = "response"))
    )
}

#' Evaluate Baseline And Momentum Predictions
#'
#' @param predictions Data with target and prediction columns.
#' @param split_name Split label.
#' @return Metrics tibble.
evaluate_momentum_predictions <- function(predictions, split_name) {
  bind_rows(
    metric_row(predictions, split_name, "lr_baseline", predictions$prob_baseline),
    metric_row(predictions, split_name, "lr_momentum", predictions$prob_momentum)
  )
}

#' Point-Level Log-Loss
#'
#' @param y Binary target.
#' @param prob Predicted probability.
#' @return Numeric log-loss vector.
point_log_loss <- function(y, prob) {
  prob <- clamp_prob(prob)
  -(y * log(prob) + (1 - y) * log(1 - prob))
}

#' Summarise Fixed Prediction Losses By Match
#'
#' @param predictions Data with match ids, target, prediction columns, and match descriptors.
#' @return One row per match with summed losses and point counts.
summarise_match_logloss <- function(predictions) {
  predictions |>
    mutate(
      .ll_baseline = point_log_loss(.data$p1_wins_match, .data$prob_baseline),
      .ll_momentum = point_log_loss(.data$p1_wins_match, .data$prob_momentum)
    ) |>
    group_by(.data$match_id) |>
    summarise(
      n = dplyr::n(),
      ll_baseline_sum = sum(.data$.ll_baseline),
      ll_momentum_sum = sum(.data$.ll_momentum),
      best_of = dplyr::first(.data$best_of),
      surface = dplyr::first(.data$surface),
      .groups = "drop"
    )
}

#' Match-Level Block Bootstrap For Log-Loss Delta
#'
#' @param match_losses One-row-per-match table from `summarise_match_logloss`.
#' @param n_resamples Number of bootstrap resamples.
#' @param seed Random seed.
#' @return One row per resample with weighted log-losses and delta.
bootstrap_match_delta <- function(match_losses, n_resamples = 1000L, seed = 20260825L) {
  if (nrow(match_losses) == 0L) {
    stop("match_losses is empty", call. = FALSE)
  }

  set.seed(seed)
  n_matches <- nrow(match_losses)
  idx <- matrix(
    sample.int(n_matches, size = n_matches * n_resamples, replace = TRUE),
    nrow = n_resamples
  )
  point_counts <- matrix(match_losses$n[idx], nrow = n_resamples)
  baseline_sums <- matrix(match_losses$ll_baseline_sum[idx], nrow = n_resamples)
  momentum_sums <- matrix(match_losses$ll_momentum_sum[idx], nrow = n_resamples)
  total_points <- rowSums(point_counts)
  ll_baseline <- rowSums(baseline_sums) / total_points
  ll_momentum <- rowSums(momentum_sums) / total_points

  tibble::tibble(
    resample = seq_len(n_resamples),
    delta = ll_baseline - ll_momentum,
    ll_baseline = ll_baseline,
    ll_momentum = ll_momentum
  )
}

#' Summarise Bootstrap Delta Distribution
#'
#' @param bootstrap Output from `bootstrap_match_delta`.
#' @return One-row tibble with mean and central 95 percent interval.
summarise_bootstrap_delta <- function(bootstrap) {
  tibble::tibble(
    bootstrap_mean = mean(bootstrap$delta),
    ci_lower = unname(stats::quantile(bootstrap$delta, 0.025)),
    ci_upper = unname(stats::quantile(bootstrap$delta, 0.975))
  )
}

#' Compute Validation Delta Log-Loss
#'
#' @param metrics Metrics tibble containing baseline and momentum rows.
#' @return Baseline minus momentum log-loss.
compute_delta_logloss <- function(metrics) {
  baseline <- metrics$log_loss[metrics$model == "lr_baseline"][[1]]
  momentum <- metrics$log_loss[metrics$model == "lr_momentum"][[1]]
  baseline - momentum
}

#' Bootstrap Delta By A Match-Level Group
#'
#' @param match_losses One-row-per-match loss table.
#' @param group_var Grouping column name.
#' @param seed Random seed.
#' @return Group-level descriptive delta and bootstrap interval.
bootstrap_delta_by <- function(match_losses, group_var, seed = 20260825L) {
  match_losses |>
    filter(!is.na(.data[[group_var]])) |>
    group_by(.data[[group_var]]) |>
    group_modify(\(.x, .y) {
      boot <- bootstrap_match_delta(.x, n_resamples = 1000L, seed = seed)
      summary <- summarise_bootstrap_delta(boot)
      tibble::tibble(
        group_type = group_var,
        group = as.character(.y[[group_var]][[1]]),
        n_matches = nrow(.x),
        n_points = sum(.x$n),
        delta_logloss = (sum(.x$ll_baseline_sum) - sum(.x$ll_momentum_sum)) / sum(.x$n),
        ci_lower = summary$ci_lower,
        ci_upper = summary$ci_upper
      )
    }) |>
    ungroup()
}

#' Tidy Momentum Coefficients
#'
#' @param model Fitted LR-momentum GLM.
#' @return Coefficient table for momentum terms only.
tidy_momentum_coefficients <- function(model) {
  momentum_terms <- c(
    "won_last_1", "won_last_3", "won_last_5",
    "momentum_na_1", "momentum_na_3", "momentum_na_5",
    "just_broke", "won_prev_set"
  )
  broom::tidy(model) |>
    filter(.data$term %in% momentum_terms) |>
    transmute(
      term = .data$term,
      estimate = .data$estimate,
      std_error = .data$std.error,
      z = .data$statistic
    )
}

#' Write Phase B Metrics Markdown
#'
#' @param path Output markdown path.
#' @param metrics Metrics tibble.
#' @param bootstrap_summary Bootstrap summary tibble.
#' @param decision Decision tibble.
#' @param group_breakdowns Group-level descriptive bootstrap table.
#' @param coefficients Tidy coefficient table.
#' @param title Report title.
#' @return Invisibly TRUE.
write_phase_b_metrics_md <- function(
  path,
  metrics,
  bootstrap_summary,
  decision,
  group_breakdowns,
  coefficients,
  title = "Phase B Validation Momentum Pre-Check"
) {
  metric_lines <- metrics |>
    mutate(
      log_loss = sprintf("%.6f", .data$log_loss),
      brier = sprintf("%.6f", .data$brier),
      accuracy = sprintf("%.6f", .data$accuracy)
    )

  delta_lines <- tibble::tibble(
    delta_logloss = sprintf("%.6f", decision$delta_logloss),
    bootstrap_mean = sprintf("%.6f", bootstrap_summary$bootstrap_mean),
    ci_lower = sprintf("%.6f", bootstrap_summary$ci_lower),
    ci_upper = sprintf("%.6f", bootstrap_summary$ci_upper)
  )

  group_lines <- group_breakdowns |>
    mutate(
      delta_logloss = sprintf("%.6f", .data$delta_logloss),
      ci_lower = sprintf("%.6f", .data$ci_lower),
      ci_upper = sprintf("%.6f", .data$ci_upper)
    )

  coef_lines <- coefficients |>
    mutate(
      estimate = sprintf("%.6f", .data$estimate),
      std_error = sprintf("%.6f", .data$std_error),
      z = sprintf("%.3f", .data$z)
    )

  lines <- c(
    paste0("# ", title),
    "",
    "## Metrics",
    "",
    "| split | model | log_loss | brier | accuracy | n |",
    "|---|---|---:|---:|---:|---:|",
    paste0(
      "| ", metric_lines$split, " | ", metric_lines$model, " | ", metric_lines$log_loss, " | ",
      metric_lines$brier, " | ", metric_lines$accuracy, " | ", metric_lines$n, " |"
    ),
    "",
    "## Log-Loss Delta",
    "",
    "Positive delta means LR-momentum improves over LR-baseline.",
    "",
    "| delta_logloss | bootstrap_mean | ci_lower | ci_upper |",
    "|---:|---:|---:|---:|",
    paste0(
      "| ", delta_lines$delta_logloss, " | ", delta_lines$bootstrap_mean, " | ",
      delta_lines$ci_lower, " | ", delta_lines$ci_upper, " |"
    ),
    "",
    "## Decision",
    "",
    paste0(
      if (identical(Sys.getenv("TENNIS_FINAL"), "1")) "FINAL (test set, 2024+) momentum_declared = " else "Validation pre-check momentum_declared = ", decision$momentum_declared,
      " using (delta_logloss >= 0.002) & (ci_lower > 0)."
    ),
    "",
    "## Descriptive Breakdowns",
    "",
    "| group_type | group | n_matches | n_points | delta_logloss | ci_lower | ci_upper |",
    "|---|---|---:|---:|---:|---:|---:|",
    paste0(
      "| ", group_lines$group_type, " | ", group_lines$group, " | ", group_lines$n_matches, " | ",
      group_lines$n_points, " | ", group_lines$delta_logloss, " | ",
      group_lines$ci_lower, " | ", group_lines$ci_upper, " |"
    ),
    "",
    "## Momentum Coefficients",
    "",
    "| term | estimate | std_error | z |",
    "|---|---:|---:|---:|",
    paste0(
      "| ", coef_lines$term, " | ", coef_lines$estimate, " | ",
      coef_lines$std_error, " | ", coef_lines$z, " |"
    )
  )

  writeLines(lines, path)
  invisible(TRUE)
}

#' Write Baseline-Vs-Momentum Calibration Plot
#'
#' @param predictions Validation predictions.
#' @param path Output PNG path.
#' @return Invisibly TRUE.
write_phase_b_calibration_plot <- function(predictions, path) {
  calibration <- predictions |>
    select("p1_wins_match", "prob_baseline", "prob_momentum") |>
    tidyr::pivot_longer(
      all_of(c("prob_baseline", "prob_momentum")),
      names_to = "model",
      values_to = "prob"
    ) |>
    mutate(
      model = dplyr::recode(
        .data$model,
        prob_baseline = "lr_baseline",
        prob_momentum = "lr_momentum"
      ),
      bin = pmin(10L, pmax(1L, ceiling(.data$prob * 10L)))
    ) |>
    group_by(.data$model, .data$bin) |>
    summarise(
      mean_pred = mean(.data$prob),
      observed = mean(.data$p1_wins_match),
      n = dplyr::n(),
      .groups = "drop"
    )

  plot <- ggplot(calibration, aes(x = .data$mean_pred, y = .data$observed, color = .data$model)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey55") +
    geom_point(aes(size = .data$n), alpha = 0.8) +
    geom_line() +
    scale_x_continuous(labels = percent_format(), limits = c(0, 1)) +
    scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
    scale_size_continuous(range = c(1.5, 5), guide = "none") +
    labs(x = "Mean predicted probability", y = "Observed P1 match win rate", color = NULL) +
    theme_minimal(base_size = 11)

  ggsave(path, plot, width = 7, height = 5, dpi = 160)
  invisible(TRUE)
}

#' Format Elapsed Seconds
#'
#' @param started_at Start time.
#' @return Rounded elapsed seconds.
elapsed_seconds <- function(started_at) {
  round(as.numeric(difftime(Sys.time(), started_at, units = "secs")), 1)
}

if (sys.nframe() == 0L) {
  run_fit_momentum()
}
