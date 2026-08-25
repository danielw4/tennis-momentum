# Phase B Test Metrics

## Metrics

| split | model | log_loss | brier | accuracy | n |
|---|---|---:|---:|---:|---:|
| test | lr_baseline | 0.465180 | 0.154038 | 0.771156 | 232639 |
| test | lr_momentum | 0.465113 | 0.154070 | 0.770413 | 232639 |

## Log-Loss Delta

Positive delta means LR-momentum improves over LR-baseline.

| delta_logloss | bootstrap_mean | ci_lower | ci_upper |
|---:|---:|---:|---:|
| 0.000067 | 0.000074 | -0.000490 | 0.000708 |

## Decision

FINAL (test set, 2024+) momentum_declared = FALSE using (delta_logloss >= 0.002) & (ci_lower > 0).

## Descriptive Breakdowns

| group_type | group | n_matches | n_points | delta_logloss | ci_lower | ci_upper |
|---|---|---:|---:|---:|---:|---:|
| best_of | 3 | 1143 | 159470 | -0.000166 | -0.000667 | 0.000322 |
| best_of | 5 | 325 | 73169 | 0.000575 | -0.000938 | 0.002254 |
| surface | Clay | 422 | 66207 | -0.000037 | -0.001143 | 0.001024 |
| surface | Grass | 115 | 21521 | 0.001644 | -0.000743 | 0.004290 |
| surface | Hard | 931 | 144911 | -0.000119 | -0.000764 | 0.000547 |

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
