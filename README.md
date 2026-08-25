# tennis-momentum

Does momentum exist in men's professional tennis? A point-level win-probability model built in R on
~1M charted points, used to test — under a pre-registered decision rule — whether recently won points
predict outcomes beyond score state and player strength.

**Status:** Phase A complete — baseline models fitted and validated (2023 season, 99,670 points):

| model | log-loss | Brier | accuracy |
|---|---:|---:|---:|
| naive (0.5) | 0.693 | 0.250 | 52.5% |
| pre-match priors only | 0.622 | 0.217 | 65.6% |
| Markov (O'Malley 2008, no fitting) | 0.527 | 0.178 | 72.8% |
| logistic regression (score state + priors + Markov) | **0.487** | **0.163** | **74.8%** |

852,160 points across 5,280 matches (2011–2026) after documented drops ([`reports/build_report.md`](reports/build_report.md));
95.8% of matches joined to pre-match rankings ([`reports/join_report.md`](reports/join_report.md)).
The 2024+ test set has not been touched. Phase B (the momentum test itself) is next. See [`docs/SPEC.md`](docs/SPEC.md) for the full
pre-registered design, data pins, and decision rule.

## Reproduce

```r
renv::restore()
source("scripts/fetch_data.R")     # pulls pinned upstream CSVs into data/raw/ (not committed)
source("scripts/run_phaseA.R")     # build points -> priors -> Markov + LR baseline -> reports/ (~3 min)
testthat::test_dir("tests/testthat")
```

## Data & license

Point data: [Tennis Abstract Match Charting Project](https://github.com/JeffSackmann/tennis_MatchChartingProject).
Match/ranking data: [TML-Database](https://github.com/Tennismylife/TML-Database). Both CC BY-NC-SA 4.0;
this repository cites and does not redistribute them.
