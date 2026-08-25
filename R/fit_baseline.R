#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(scales)
})

source(here::here("R", "build_points.R"))
source(here::here("R", "priors.R"))
source(here::here("R", "markov.R"))
source(here::here("R", "split.R"))

#' Run Phase A Baseline Modeling
#'
#' Builds the point table, joins priors, computes the Markov analytic baseline,
#' fits LR baselines, evaluates valid/test splits, and writes Phase A artifacts.
#'
#' @return Invisibly returns the metrics tibble.
run_fit_baseline <- function() {
  started_at <- Sys.time()
  message("[fit_baseline] started")

  fs::dir_create(here::here("data", "processed"))
  fs::dir_create(here::here("reports"))

  points <- build_points(here::here("data", "raw"))
  points <- add_priors(points, here::here("data", "raw", "tml"))
  points <- assign_split(points)
  points <- add_model_features(points)

  message("[fit_baseline] computing Markov probabilities")
  markov_started <- Sys.time()
  points <- add_markov_probabilities(points)
  points$logit_markov <- qlogis(points$markov_prob)
  message("[fit_baseline] Markov finished in ", round(as.numeric(difftime(Sys.time(), markov_started, units = "secs")), 1), " seconds")

  arrow::write_parquet(points, here::here("data", "processed", "points.parquet"))
  message("[fit_baseline] wrote data/processed/points.parquet rows: ", nrow(points))

  train <- points |> filter(.data$split == "train")
  valid <- points |> filter(.data$split == "valid")
  test <- points |> filter(.data$split == "test")
  message("[fit_baseline] split rows train/valid/test: ", nrow(train), "/", nrow(valid), "/", nrow(test))

  if (nrow(train) == 0L) {
    stop("training split is empty", call. = FALSE)
  }

  lr_formula <- p1_wins_match ~ sets_p1 + sets_p2 + games_p1 + games_p2 +
    pts_p1 + pts_p2 + server_f + tiebreak + best_of_f +
    rank_diff_log_imp + rankpts_diff_imp + serve_pct_p1_imp + serve_pct_p2_imp +
    return_pct_p1_imp + return_pct_p2_imp + prior_missing + logit_markov

  priors_formula <- p1_wins_match ~ rank_diff_log_imp + rankpts_diff_imp +
    serve_pct_p1_imp + serve_pct_p2_imp + return_pct_p1_imp + return_pct_p2_imp +
    prior_missing

  message("[fit_baseline] fitting LR-baseline")
  lr_model <- glm(lr_formula, data = train, family = binomial(), model = FALSE, y = FALSE)
  priors_model <- glm(priors_formula, data = train, family = binomial(), model = FALSE, y = FALSE)
  metrics <- evaluate_split(valid, "valid", lr_model, priors_model)
  if (identical(Sys.getenv("TENNIS_FINAL"), "1")) {
    test_metrics <- evaluate_split(test, "test", lr_model, priors_model)
    write_metrics_md(test_metrics, here::here("reports", "metrics_test_phaseA.md"), title = "Phase A Test Metrics")
  }
  saveRDS(slim_glm(lr_model), here::here("data", "processed", "lr_baseline.rds"))

  write_metrics_md(metrics, here::here("reports", "metrics_phaseA.md"))
  write_calibration_plot(valid, lr_model, here::here("reports", "calibration_phaseA.png"))

  print(metrics)
  elapsed <- difftime(Sys.time(), started_at, units = "secs")
  message("[fit_baseline] finished in ", round(as.numeric(elapsed), 1), " seconds")
  invisible(metrics)
}

#' Add Modeling Convenience Features
#'
#' @param points Point-level tibble with priors.
#' @return Tibble with imputed priors and serve probabilities.
add_model_features <- function(points) {
  points |>
    mutate(
      p_serve_p1 = if_else(is.na(.data$serve_pct_p1), 0.64, .data$serve_pct_p1),
      p_serve_p2 = if_else(is.na(.data$serve_pct_p2), 0.64, .data$serve_pct_p2),
      rank_diff_log_imp = if_else(is.na(.data$rank_diff_log), 0, .data$rank_diff_log),
      rankpts_diff_imp = if_else(is.na(.data$rankpts_diff), 0, .data$rankpts_diff),
      serve_pct_p1_imp = if_else(is.na(.data$serve_pct_p1), 0.64, .data$serve_pct_p1),
      serve_pct_p2_imp = if_else(is.na(.data$serve_pct_p2), 0.64, .data$serve_pct_p2),
      return_pct_p1_imp = if_else(is.na(.data$return_pct_p1), 0.36, .data$return_pct_p1),
      return_pct_p2_imp = if_else(is.na(.data$return_pct_p2), 0.36, .data$return_pct_p2),
      prior_missing = as.integer(.data$prior_missing),
      server_f = factor(.data$server, levels = c(1L, 2L)),
      best_of_f = factor(.data$best_of, levels = c(3L, 5L))
    )
}

#' Add Cached Markov Probabilities
#'
#' @param points Point-level tibble with model features.
#' @return Input tibble with `markov_prob`.
add_markov_probabilities <- function(points) {
  keys <- points |>
    mutate(
      p_serve_p1_key = round(clamp_prob(.data$p_serve_p1), 2),
      p_serve_p2_key = round(clamp_prob(.data$p_serve_p2), 2)
    ) |>
    distinct(
      .data$p_serve_p1_key, .data$p_serve_p2_key, .data$sets_p1, .data$sets_p2,
      .data$games_p1, .data$games_p2, .data$pts_p1, .data$pts_p2,
      .data$server, .data$best_of, .data$tiebreak
    )

  message("[fit_baseline] distinct Markov states: ", nrow(keys))
  key_groups <- split(seq_len(nrow(keys)), paste(keys$p_serve_p1_key, keys$p_serve_p2_key, keys$best_of, sep = ":"))
  keys$markov_prob <- NA_real_
  for (idx in key_groups) {
    first <- idx[[1]]
    keys$markov_prob[idx] <- p_match_cached_states(
      keys$p_serve_p1_key[[first]],
      keys$p_serve_p2_key[[first]],
      keys$best_of[[first]],
      keys$sets_p1[idx],
      keys$sets_p2[idx],
      keys$games_p1[idx],
      keys$games_p2[idx],
      keys$pts_p1[idx],
      keys$pts_p2[idx],
      keys$server[idx],
      keys$tiebreak[idx]
    )
  }
  keys$markov_prob <- clamp_prob(keys$markov_prob)

  points |>
    mutate(
      p_serve_p1_key = round(clamp_prob(.data$p_serve_p1), 2),
      p_serve_p2_key = round(clamp_prob(.data$p_serve_p2), 2)
    ) |>
    left_join(
      keys,
      by = c(
        "p_serve_p1_key", "p_serve_p2_key", "sets_p1", "sets_p2",
        "games_p1", "games_p2", "pts_p1", "pts_p2", "server", "best_of", "tiebreak"
      ),
      relationship = "many-to-one"
    ) |>
    select(-all_of(c("p_serve_p1_key", "p_serve_p2_key")))
}

#' Evaluate Models On One Split
#'
#' @param data Split data.
#' @param split_name Split label.
#' @param lr_model Fitted LR-baseline model.
#' @param priors_model Fitted priors-only model.
#' @return Metrics tibble.
evaluate_split <- function(data, split_name, lr_model, priors_model) {
  if (nrow(data) == 0L) {
    return(tibble(
      split = split_name,
      model = c("naive", "markov", "priors_only", "lr_baseline"),
      log_loss = NA_real_,
      brier = NA_real_,
      accuracy = NA_real_,
      n = 0L
    ))
  }

  bind_rows(
    metric_row(data, split_name, "naive", rep(0.5, nrow(data))),
    metric_row(data, split_name, "markov", data$markov_prob),
    metric_row(data, split_name, "priors_only", predict(priors_model, newdata = data, type = "response")),
    metric_row(data, split_name, "lr_baseline", predict(lr_model, newdata = data, type = "response"))
  )
}

#' Compute One Metrics Row
#'
#' @param data Evaluation data.
#' @param split_name Split label.
#' @param model Model label.
#' @param prob Predicted probabilities.
#' @return One-row metrics tibble.
metric_row <- function(data, split_name, model, prob) {
  y <- data$p1_wins_match
  prob <- clamp_prob(prob)
  tibble(
    split = split_name,
    model = model,
    log_loss = mean(-(y * log(prob) + (1 - y) * log(1 - prob))),
    brier = mean((prob - y)^2),
    accuracy = mean(as.integer(prob > 0.5) == y),
    n = length(y)
  )
}

#' Clamp Probabilities Away From Zero And One
#'
#' @param x Numeric probabilities.
#' @return Clamped probabilities.
clamp_prob <- function(x) {
  pmin(pmax(as.numeric(x), 1e-6), 1 - 1e-6)
}

#' Write Metrics Markdown
#'
#' @param metrics Metrics tibble.
#' @param path Output markdown path.
#' @return Writes a markdown file.
write_metrics_md <- function(metrics, path, title = "Phase A Metrics") {
  out <- metrics |>
    mutate(
      log_loss = sprintf("%.6f", .data$log_loss),
      brier = sprintf("%.6f", .data$brier),
      accuracy = sprintf("%.6f", .data$accuracy)
    )

  lines <- c(
    paste0("# ", title),
    "",
    "| split | model | log_loss | brier | accuracy | n |",
    "|---|---|---:|---:|---:|---:|",
    paste0(
      "| ", out$split, " | ", out$model, " | ", out$log_loss, " | ",
      out$brier, " | ", out$accuracy, " | ", out$n, " |"
    )
  )
  writeLines(lines, path)
}

#' Write Validation Calibration Plot
#'
#' @param valid Validation split tibble.
#' @param lr_model Fitted LR-baseline model.
#' @param path Output PNG path.
#' @return Invisibly TRUE when written, FALSE when skipped.
write_calibration_plot <- function(valid, lr_model, path) {
  if (nrow(valid) == 0L) {
    message("[fit_baseline] validation split empty; skipping calibration plot")
    return(invisible(FALSE))
  }

  calibration <- valid |>
    mutate(
      lr_baseline = clamp_prob(predict(lr_model, newdata = valid, type = "response")),
      markov = .data$markov_prob
    ) |>
    select("p1_wins_match", "lr_baseline", "markov") |>
    tidyr::pivot_longer(all_of(c("lr_baseline", "markov")), names_to = "model", values_to = "prob") |>
    mutate(bin = pmin(10L, pmax(1L, ceiling(.data$prob * 10L)))) |>
    group_by(.data$model, .data$bin) |>
    summarise(mean_pred = mean(.data$prob), observed = mean(.data$p1_wins_match), n = dplyr::n(), .groups = "drop")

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

#' Strip Training-Length Vectors From A GLM
#'
#' @param model Fitted glm.
#' @return Smaller glm suitable for prediction.
slim_glm <- function(model) {
  model$residuals <- NULL
  model$fitted.values <- NULL
  model$effects <- NULL
  model$weights <- NULL
  model$prior.weights <- NULL
  model$linear.predictors <- NULL
  model$working.weights <- NULL
  model$y <- NULL
  model$model <- NULL
  model
}

if (sys.nframe() == 0L) {
  run_fit_baseline()
}
