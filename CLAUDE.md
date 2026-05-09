# Top 11 Optimizer — CLAUDE.md

Project context for Claude Code. Keep this file updated as the project evolves.

---

## What This Project Is

A Bundesliga fantasy lineup optimizer for the **Top 11** game at game.manager-united.de.  
Each matchday: select 11 players, one per Bundesliga club, within formation constraints.  
Goal: maximize expected points via data-driven player selection.

---

## Stack

- **Language**: R
- **Key packages**: curl, jsonlite, purrr, dplyr, slider, here, brms, ompr, worldfootballR, shiny
- **Data**: scraped from manager-united.de API via session-cookie auth
- **Current dataset**: Season 9 (Jan 2026+), matchdays 93–108, ~449 players
- **Season IDs**: Season 9 = BL 2025/26 Rückrunde (MDs 93–108). Season 7 = Hinrunde but has no per-metric breakdown — only multiplier summaries, not useful for modeling.

---

## Project Structure

```
top11/
├── R/
│   ├── auth.R.example           # Credential template — copy to auth.R and fill in
│   ├── auth.R                   # Real credentials — gitignored, never committed
│   ├── 00_load_pick_rates.R     # Parses pick rate PDFs → pick_rates.rds (legacy)
│   ├── 00b_fetch_fixtures.R     # Fetches upcoming fixture list from API + builds opp xGA features
│   ├── 00c_fetch_lineups.R      # Scrapes confirmed lineups from ESPN API → confirmed_starters_MD{N}.rds
│   ├── 01_spider.R              # Scrapes player stats + pick rates from the API
│   ├── 02_features.R            # Feature engineering → features.rds
│   ├── 03_scorer_v1.R           # Simple prototype scorer → shortlist_MD{N}.csv
│   ├── 03_model_pickrate.R      # Model A: Bayesian beta regression for pick rate
│   ├── 03_model_points.R        # Model B: brms hurdle-lognormal points model
│   ├── 04_optimizer.R           # ILP lineup optimizer (ompr + GLPK)
│   ├── 05_dashboard.R           # Shiny dashboard (bslib) — 5 tabs
│   └── 06_regret.R              # Regret tracker: model vs optimal vs actual lineup comparison
├── data/
│   ├── raw/                     # PDFs and checkpoints — gitignored
│   │   ├── checkpoints/         # Per-matchday .rds files (md_*.rds) + pick rate files (pr_*.rds)
│   │   └── Top11_*.pdf          # Pick rate PDFs (legacy source, superseded by API)
│   └── processed/               # Combined datasets — gitignored
│       ├── all_players.rds      # Long format: one row per metric per player per MD
│       ├── pick_rates.rds       # Pick rates from API (player_id, matchday_id, pick_rate)
│       ├── features.rds         # Wide format: one row per player per MD
│       ├── hsht_MD{N}.rds       # Combined model output per matchday (points + pick rate + HSHT scores)
│       ├── pred_pick_rate_MD{N}.rds  # Model A posterior predictions per matchday
│       ├── pred_points_MD{N}.rds     # Model B posterior predictions per matchday
│       ├── confirmed_starters_MD{N}.rds  # Confirmed starters from ESPN (matchday morning)
│       └── regret_history.rds   # Regret tracker history across matchdays
├── output/                      # Lineup recommendations — gitignored
│   └── lineup_MD{N}.csv         # Baseline + HSHT lineups per matchday
├── docs/
│   ├── Punktevergabe.txt        # Scoring rules
│   └── project_plan.md          # Roadmap and modeling strategy
├── CLAUDE.md                    # This file
└── README.md
```

---

## API Endpoints

Base URL: `https://api.manager-united.de/api/v1`  
All endpoints require session-cookie auth (see `R/auth.R`).

| Endpoint                                                        | Purpose                                                 |
| --------------------------------------------------------------- | ------------------------------------------------------- |
| `GET /seasons/9/matchdays`                                      | All matchday IDs for season 9                           |
| `GET /matchups?matchday_id={id}`                                | All games for a matchday (home/away team IDs, game IDs) |
| `GET /matchups/team-lineup?team_id={id}&game_id={id}`           | Full squad for a team in a game                         |
| `GET /players/profile/matchday?player_id={id}&matchday_id={id}` | Per-player stat breakdown                               |
| `GET /players/profile/season?player_id={id}&season_id=9`        | Season aggregate stats                                  |
| `GET /players/pickrate?player_id={id}&season_id=9`              | Pick rate data                                          |
| `GET /top11/lineups?user_id=859&matchday_id={id}`               | User's lineup for a matchday                            |
| `GET /top11/points?matchday_id={id}&game=top11&user_id=859`     | User's points for a matchday                            |

Auth expires mid-session — spider handles this gracefully and checkpoints progress.

**Auth format** (`R/auth.R`): uses `COOKIE_HEADER` (raw cookie string, paste directly from DevTools — no encoding/decoding) and `XSRF_TOKEN` (URL-decoded header value). The spider uses the `curl` R package with a persistent handle; `sync_xsrf()` reads the rotated token from the cookie jar after each request. Do **not** use the old `COOKIES` named-vector format.

---

## Main Data Schema

`data/processed/all_players.rds` — long format, one row per metric per player per matchday.

| Column                      | Type    | Description                                                                                                                                     |
| --------------------------- | ------- | ----------------------------------------------------------------------------------------------------------------------------------------------- |
| `matchday_id`               | int     | Internal matchday ID (93–106 season 9)                                                                                                          |
| `game_id`                   | int     | Individual match ID                                                                                                                             |
| `player_id`                 | int     | Player ID                                                                                                                                       |
| `first_name`, `last_name`   | chr     | Player name                                                                                                                                     |
| `position`                  | chr     | G / D / M / F                                                                                                                                   |
| `team_id`, `team_name`      | int/chr | Club                                                                                                                                            |
| `is_substitute`             | lgl     | Started as substitute                                                                                                                           |
| `metric_id`, `metric_label` | int/chr | Stat type (e.g. "Tore", "Gespielte Minuten")                                                                                                    |
| `value`                     | num     | Raw stat count                                                                                                                                  |
| `pp`                        | num     | Points per unit of this metric                                                                                                                  |
| `points`                    | num     | value × pp                                                                                                                                      |
| `total_points`              | num     | Total matchday points from API — **includes hot-take ×1.5 multiplier** when applicable; use `raw_points = sum(points)` for pre-multiplier score |

Wide format (one row per player per matchday) available in `sample_matchday_wide.csv`.  
Season summary (one row per player) available in `sample_season_summary.csv`.

---

## Scoring Rules (summary)

Full rules in `docs/Punktevergabe.txt`. Key items:

- **Goals**: +4.0 pts | **Assists**: +1.0 | **Penalties won**: +2.0
- **Goals conceded (GK)**: -1.0 per goal | **All outfield**: -0.25 per goal conceded
- **Minutes played**: +0.05 per minute
- **Yellow card**: -0.5 | **Red card**: -3.0
- **Man of the Match**: +2.0 (added post-matchday from external source)

**Multipliers:**

- **Captain**: raw points × 1.5
- **Hot-take** (≤3% pick rate): raw points × 1.5

**Matchpoints** (head-to-head outcome): 1st at 100 pts, 2nd at 111 pts, then +1 every 11 pts thereafter.

---

## Game Constraints

- Select exactly **11 players** per matchday
- Maximum **one player per Bundesliga club**
- Formation rules: TBD (to be scraped/confirmed)
- Season 9 current matchday: 108 (in progress — some games complete, remainder 2026-05-09/10)

---

## Modeling Strategy

The central insight is the **×2.25 captain + hot-take stack**. The optimizer must explicitly hunt for players who are both predicted to score well AND likely to be unpopular (pick rate ≤ 3%). We call these **High Scoring Hot Takes (HSHT)**.

To find them, we use two separate models:

- **Model A — Pick rate prediction** (`03_model_pickrate.R`): Bayesian beta regression (`brms`) with player random effects and a dispersion sub-model (phi). Key findings: pick rate is strongly autocorrelated; velocity is mean-reverting (crowd overshoots after good games); consecutive sub-3% matchdays (`n_sub3pct`) compound obscurity and tighten the posterior; popular players have higher pick rate variance than obscure ones. Output: posterior mean + 80% CI + `p_hot_take` derived from `colMeans(posterior_epred <= 0.03)`.
- **Model B — Points prediction** (`03_model_points.R`): predicts next-matchday raw points distribution using a brms hierarchical model with player random effects. Features: form, fixture difficulty, minutes trend, position-specific rates. Output: posterior mean + credible interval.

These models are intentionally separate. The _gap_ between them is the signal: players where Model B predicts high points but Model A predicts the crowd will ignore them.

**HSHT score:**

```
HSHT_score      = E(raw_points) × P(pick_rate ≤ 3%) × 1.5
market_edge     = E(raw_points) / pred_pick_rate   # "undervalued" ratio
captain_value   = HSHT_score × 1.5
```

**Captain strategy:** The captain armband goes to the highest expected raw scorer in the XI — **not** a hot-take prospect. If a hot-take player's actual pick rate ends up above 3%, the ×1.5 hot-take multiplier doesn't apply and you're left multiplying a shaky score by 1.5. The ×2.25 stack is not a deliberate target.

---

## Project Goals & Roadmap

1. **Data pipeline** ✅ — `01_spider.R` + pick rates via API; `00b_fetch_fixtures.R` for fixture schedule
2. **Feature engineering** ✅ — `02_features.R`; 20+ features including form, minutes trend, pick rate velocity, fixture difficulty, home flag
3. **Prototype scorer** ✅ — `03_scorer_v1.R` producing shortlist with hot-take tiers
4. **Pick rate model** ✅ — `03_model_pickrate.R`; Bayesian beta regression (`brms`) with dispersion sub-model, player random effects, pick rate velocity, n_sub3pct, fixture difficulty
5. **Points model** ✅ — `03_model_points.R`; brms hurdle-lognormal hierarchical model with position-specific sigma
6. **Lineup optimizer** ✅ — `04_optimizer.R`; ompr ILP, max 1 per club, formation constraints, simulation-based inclusion/captain probabilities, variance-aware captain selection
7. **Dashboard** ✅ — `05_dashboard.R`; Shiny (bslib), 5 tabs: Lineup, Shortlist, Diagnostics, Regret, Calibration; UI polished (issue #11 closed)
8. **Confirmed lineups** ✅ — `00c_fetch_lineups.R`; ESPN public API (no auth), fuzzy name matching, bench penalty integration; PR #22 pending live test
9. **Regret tracker** ✅ — `06_regret.R`; compares model lineup vs ex-post optimal vs actual outcome across matchdays

**Open issues:**
- **#4** — Improve pick rate model (additional features, recalibration)
- **#22** — ESPN lineup scraper (PR open; pending live MD108 test)
- **#24** — Partial matchday re-optimization (re-run ILP after Friday games complete)
- **#25** — xG/xGA enrichment from FBref via worldfootballR
- **#26** — Automated matchday pipeline via Windows Task Scheduler

---

## Conventions

- Use `here::here()` for all file paths
- Credentials always in `R/auth.R` — never hardcoded, never committed
- Prefer tidyverse style; long format for metric-level data, wide for modeling/optimization
- Treat predicted values as distributions, not point estimates (stochastic epistemology)
- Checkpoint-based scraping: one `.rds` per matchday in `data/raw/checkpoints/`

## Guidelines for Claude

- When creating github issues, please always add necessary context and your initial thoughts on solutions as well as a level of effort estimate (i.e., how much time do we expect this will take) and a priority estimate (High/Medium/Low/... with an explanation on why that priority estimate was chosen)
- **Do not execute R scripts directly.** Write the code, then ask the user to run it in RStudio. This is faster, avoids shell/encoding issues on Windows, and lets the user see output and errors in their familiar environment.
- **Do not close GitHub issues until the user has tested the fix and confirmed it works.** Write the resolution comment and close only after the user verifies the code runs correctly and produces the expected output.
- **Use feature branches — never commit directly to `main`.** Create a branch before starting any issue or meaningful change (`feat/short-description` for features, `fix/short-description` for bug fixes). Open a PR to merge back to `main` after the user confirms the code works. Delete the branch after merge. One branch per issue; keep branches short-lived.
