# tennis-momentum

Does momentum exist in men's professional tennis? A point-level win-probability model built in R on
~1M charted points, used to test — under a pre-registered decision rule — whether recently won points
predict outcomes beyond score state and player strength.

**Status:** Phase A (baseline model) in progress. See [`docs/SPEC.md`](docs/SPEC.md) for the full
pre-registered design, data pins, and decision rule.

## Reproduce

```r
renv::restore()
source("scripts/fetch_data.R")     # pulls pinned upstream CSVs into data/raw/ (not committed)
```

## Data & license

Point data: [Tennis Abstract Match Charting Project](https://github.com/JeffSackmann/tennis_MatchChartingProject).
Match/ranking data: [TML-Database](https://github.com/Tennismylife/TML-Database). Both CC BY-NC-SA 4.0;
this repository cites and does not redistribute them.
