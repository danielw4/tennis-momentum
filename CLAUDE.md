# tennis-momentum — project conventions

- `SPEC.md` is the pre-registration; do not change features, split, metric, or decision rule after the fact.
- Report source is `index.qmd` at repo root; `quarto render` writes to `docs/` and **wipes it** — never keep hand-written files in `docs/`.
- `scripts/strip_bundled_fonts.sh` runs post-render to drop gt's 18 MB Liberation fonts; keep it wired in `_quarto.yml`.
- Test split (2024+) is scored only with `TENNIS_FINAL=1`; it has been run once. Do not re-run it for exploratory changes.
- MCP `TbSet` column means "tiebreak set", not "point in tiebreak" — tiebreaks are inferred from raw-count `Pts` at 6-6.
- TML `tourney_date` is the tournament start; priors must exclude the current tournament entirely (leakage otherwise).
- dplyr inside functions: qualify arguments that share a column name with `.env$` (`filter(.data$x == .env$x)`).
- Data (`data/raw`, `data/processed`) is never committed (CC BY-NC-SA); `scripts/fetch_data.R` restores it from pinned SHAs.
- Commits are authored `Daniel Wu <danielwu.data@gmail.com>`, no Co-Authored-By trailer; Daniel pushes.
