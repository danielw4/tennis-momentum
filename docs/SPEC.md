# tennis-momentum — Project Specification (pre-registered)

**Author:** Daniel Wu · **Started:** 2026-08-24 · **Status:** Phase A in progress

## 1. Question

Does *momentum* exist in men's professional tennis — do recently won points predict the next point
(and the match outcome) **beyond** what the score state and the players' pre-match strength already
explain?

The project builds a point-level in-match win-probability model as the baseline, then tests whether
adding recent-history ("momentum") features improves out-of-sample prediction. The null result is a
legitimate finding and will be reported as such.

## 2. Data (pinned)

| Source | Commit | What we use | License |
|---|---|---|---|
| JeffSackmann/tennis_MatchChartingProject | `2c59eef194967e688b69e73df344184a06322cd8` (2026-05-25) | `charting-m-matches.csv`, `charting-m-points-2010s.csv`, `charting-m-points-2020s.csv` | CC BY-NC-SA 4.0 |
| Tennismylife/TML-Database | `c5537eed87d8a76f3adb598cdf506d885872923b` (2026-01-27) | `2011.csv` … `2026.csv` (match results with rank, rank points, serve stats) | CC BY-NC-SA 4.0 |

Scope: **men's matches, 2011-01-01 onward**, both best-of-3 and best-of-5 (`best_of` is a model feature).
Data is fetched by `scripts/fetch_data.R` at the pinned SHAs and is never committed.

Known limitation stated up front: MCP is crowd-charted, so it over-represents high-profile players and
late-round matches. Conclusions are about *charted* matches; the temporal split below still gives an
honest forecasting test within that population.

## 3. Unit of analysis

One row per **point**, keyed by `match_id` + `Pt`. Target: `p1_wins_match` (1 if Player 1 wins the match).
Player 1 / Player 2 are as labelled in MCP (not winner/loser), so the target is not leaked by labelling.

## 4. Features

**Score state (always in):** sets won P1/P2, games won in current set P1/P2, points in current game
(mapped to 0/1/2/3/AD scale), server (P1/P2), tiebreak flag, `best_of`, and a derived
`points_from_match` count.

**Pre-match strength priors (from TML, joined on normalised player name + tournament + date ±7 days):**
rank difference (log), rank-points difference, each player's rolling serve-points-won % and
return-points-won % over their previous 52 weeks of TML matches (computed strictly before match date).
Matches that fail the join are kept with prior features set to NA + missing indicator, and their count is reported.

**Momentum features (the treatment — added only in the momentum model):**
- `won_last_k` for k ∈ {1, 3, 5}: share of the last k points won by P1 (NA at match start → 0.5 + indicator)
- `just_broke`: P1 (resp. P2) won the previous game on return
- `won_prev_set`: who won the most recently completed set (0 if none)

## 5. Models

1. **Markov / analytic baseline** (O'Malley 2008): closed-form P(win match | score state, p_serve_P1, p_serve_P2),
   with serve-point win probabilities estimated from each player's TML rolling serve %. No fitting. This is
   the domain-theory baseline.
2. **LR-baseline:** logistic regression on score-state + prior features (+ Markov probability as a feature).
3. **LR-momentum:** LR-baseline + momentum features.
4. *(Optional, Phase B)* gradient-boosted trees on the same two feature sets, reported only if they beat LR
   by a material margin on the validation year.

## 6. Split

Temporal, at the match level: **train 2011–2022 · validate 2023 · test 2024–2026**. No point from a test
match ever appears in training. The test set is touched once, after all modelling choices are frozen on validation.

## 7. Pre-registered decision rule (frozen before any model is fit)

Metrics: log-loss (primary) and Brier score, computed per point on the held-out test set, plus calibration plots.

**Momentum is declared present iff** LR-momentum improves test log-loss over LR-baseline by **≥ 0.002**
(absolute) **and** a match-level block bootstrap (1,000 resamples of matches) puts the 95 % CI for the
improvement entirely above 0. Statistical significance of any individual coefficient at n ≈ 10⁶ points is
explicitly *not* sufficient.

Secondary (descriptive, not decision-bearing): effect size of `won_last_3`, and whether the effect
differs by `best_of` and by surface.

## 8. Deliverables

- `reports/index.qmd` → rendered to `docs/` → GitHub Pages at `https://danielw4.github.io/tennis-momentum/`
- Interactive charts (ggiraph): win-probability trajectory for any selected match; calibration; momentum effect plot
- `reports/metrics.md`: the frozen numbers
- `renv.lock` for reproducibility

## 9. Phases

**Phase A (ships first, goes on resume):** fetch → build point table → priors join → Markov + LR-baseline →
temporal split → metrics + calibration → report skeleton on Pages.
**Phase B:** momentum features → decision rule → bootstrap → interactive charts → final write-up → optional GBM.
