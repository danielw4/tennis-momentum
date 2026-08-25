# tennis-momentum

Does momentum exist in men's professional tennis? A point-level win-probability model built in R on
~1M charted points, used to test — under a pre-registered decision rule — whether recently won points
predict outcomes beyond score state and player strength.

**Report:** <https://danielw4.github.io/tennis-momentum/> (interactive win-probability explorer, pre-registered test, calibration).

**Answer: no.** On 232,639 held-out points from 2024–2026, adding momentum features (share of last 1/3/5 points won,
previous game was a break, won previous set) to a score-state + player-strength logistic model changed log-loss by
**+0.00007**, with a match-level bootstrap 95% CI of [−0.0005, +0.0007]. The pre-registered bar was ≥ +0.002 with the whole
interval above zero. The 2023 validation season gave the same result (−0.00008). Individual momentum coefficients are
"statistically significant" at n ≈ 500k — and add nothing to prediction, which is why the criterion was predictive, not a p-value.

**Baselines** (validation 2023 / test 2024–26 log-loss): naive 0.693 / 0.693 · pre-match priors only 0.622 / 0.610 ·
Markov (O'Malley 2008) 0.527 / 0.498 · logistic regression 0.487 / 0.465.

852,160 points across 5,280 matches (2011–2026) after documented drops ([`reports/build_report.md`](reports/build_report.md));
95.8% of matches joined to pre-match rankings ([`reports/join_report.md`](reports/join_report.md)). Full design, data pins and
decision rule: [`SPEC.md`](SPEC.md).

## Reproduce

```r
renv::restore()
source("scripts/fetch_data.R")     # pulls pinned upstream CSVs into data/raw/ (not committed)
source("scripts/run_phaseA.R")     # build points -> priors -> Markov + LR baselines -> reports/ (~3 min)
source("scripts/run_phaseB.R")     # momentum features -> bootstrap -> decision (~20 s)
testthat::test_dir("tests/testthat")   # 69 tests
# TENNIS_FINAL=1 scores the 2024+ test set (run once); `quarto render` rebuilds docs/
```

## Data & license

Point data: [Tennis Abstract Match Charting Project](https://github.com/JeffSackmann/tennis_MatchChartingProject).
Match/ranking data: [TML-Database](https://github.com/Tennismylife/TML-Database). Both CC BY-NC-SA 4.0;
this repository cites and does not redistribute them.
