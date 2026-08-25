# Phase B Validation Momentum Pre-Check

## Metrics

| split | model | log_loss | brier | accuracy | n |
|---|---|---:|---:|---:|---:|
| valid | lr_baseline | 0.486820 | 0.162842 | 0.748089 | 99670 |
| valid | lr_momentum | 0.486904 | 0.162849 | 0.748440 | 99670 |

## Log-Loss Delta

Positive delta means LR-momentum improves over LR-baseline.

| delta_logloss | bootstrap_mean | ci_lower | ci_upper |
|---:|---:|---:|---:|
| -0.000083 | -0.000094 | -0.000936 | 0.000700 |

## Decision

FINAL (test set, 2024+) momentum_declared = FALSE using (delta_logloss >= 0.002) & (ci_lower > 0).

## Descriptive Breakdowns

| group_type | group | n_matches | n_points | delta_logloss | ci_lower | ci_upper |
|---|---|---:|---:|---:|---:|---:|
| best_of | 3 | 438 | 64254 | -0.000170 | -0.001055 | 0.000696 |
| best_of | 5 | 155 | 35416 | 0.000073 | -0.001611 | 0.002007 |
| surface | Clay | 154 | 25143 | 0.000579 | -0.000894 | 0.001903 |
| surface | Grass | 73 | 13638 | 0.001274 | -0.000920 | 0.003680 |
| surface | Hard | 366 | 60889 | -0.000661 | -0.001758 | 0.000379 |

## Momentum Coefficients

| term | estimate | std_error | z |
|---|---:|---:|---:|
| won_last_1 | -0.012845 | 0.009029 | -1.423 |
| won_last_3 | -0.090377 | 0.022132 | -4.084 |
| won_last_5 | -0.015415 | 0.028458 | -0.542 |
| momentum_na_1 | 0.095827 | 0.038839 | 2.467 |
| momentum_na_3 | NA | NA | NA |
| momentum_na_5 | NA | NA | NA |
| just_broke | 0.078037 | 0.012193 | 6.400 |
| won_prev_set | 0.088585 | 0.007238 | 12.238 |
