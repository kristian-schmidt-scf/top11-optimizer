# Top 11 Optimizer — manager-united.de

Bundesliga fantasy lineup optimizer for the **Top 11** game at [game.manager-united.de](https://game.manager-united.de).  
Each matchday: pick 11 players (one per Bundesliga club) within formation constraints to maximise points.

---

## Current Status

| Step | Script | Status |
|------|--------|--------|
| Load pick rate PDFs (legacy) | `00_load_pick_rates.R` | ✅ Done |
| Fetch fixture difficulty | `00b_fetch_fixtures.R` | ✅ Done |
| Fetch confirmed lineups | `00c_fetch_lineups.R` | ✅ Done (ESPN API) |
| Scrape player stats | `01_spider.R` | ✅ Done |
| Feature engineering | `02_features.R` | ✅ Done |
| Prototype scorer | `03_scorer_v1.R` | ✅ Done |
| Pick rate model (Model A) | `03_model_pickrate.R` | ✅ Done |
| Points model (Model B) | `03_model_points.R` | ✅ Done |
| Lineup optimizer | `04_optimizer.R` | ✅ Done |
| Shiny dashboard | `05_dashboard.R` | ✅ Done (5 tabs) |
| Regret tracker | `06_regret.R` | ✅ Done |

**Current dataset:** Season 9 (Jan 2026+), matchdays 93–108, ~449 players.

---

## Project Structure

```
top11/
├── R/
│   ├── auth.R.example           # Credential template — copy to auth.R and fill in
│   ├── auth.R                   # Real credentials — gitignored, never committed
│   ├── 00_load_pick_rates.R     # Parses pick rate PDFs → pick_rates.rds (legacy)
│   ├── 00b_fetch_fixtures.R     # Fetches fixture difficulty from API → fixture_features.rds
│   ├── 00c_fetch_lineups.R      # Scrapes confirmed lineups from ESPN API → confirmed_starters_MD{N}.rds
│   ├── 01_spider.R              # Scrapes player stats from the API → all_players.rds
│   ├── 02_features.R            # Feature engineering → features.rds
│   ├── 03_scorer_v1.R           # Simple prototype scorer → shortlist_MD{N}.csv
│   ├── 03_model_pickrate.R      # Model A: brms beta regression for next-MD pick rate
│   ├── 03_model_points.R        # Model B: brms hurdle-lognormal points model
│   ├── 04_optimizer.R           # ILP lineup optimizer (ompr + GLPK)
│   ├── 05_dashboard.R           # Shiny dashboard (bslib) — 5 tabs
│   └── 06_regret.R              # Regret tracker: model vs optimal vs actual
├── data/
│   ├── raw/
│   │   ├── checkpoints/         # Per-matchday .rds files — gitignored
│   │   └── Top11_*.pdf          # Pick rate PDFs — gitignored
│   └── processed/               # Combined datasets — gitignored
│       ├── all_players.rds      # Long format: one row per metric per player per MD
│       ├── pick_rates.rds       # Pick rates from API
│       ├── features.rds         # Wide format: one row per player per MD
│       ├── hsht_MD{N}.rds       # Combined model output per matchday
│       ├── pred_pick_rate_MD{N}.rds  # Model A predictions
│       ├── pred_points_MD{N}.rds     # Model B predictions
│       ├── confirmed_starters_MD{N}.rds  # Confirmed starters from ESPN
│       └── regret_history.rds   # Regret tracker history
├── output/                      # Lineup recommendations — gitignored
│   └── lineup_MD{N}.csv         # Baseline + HSHT lineups per matchday
├── docs/
│   ├── Punktevergabe.txt        # Full scoring rules
│   └── project_plan.md          # Roadmap and modeling notes
└── README.md
```

---

## Setup

1. Clone the repo and open in RStudio (set working directory to project root).
2. Install dependencies:
   ```r
   install.packages(c(
     "curl", "jsonlite", "purrr", "dplyr", "tidyr", "slider", "here",
     "brms", "worldfootballR", "stringdist",
     "ompr", "ompr.roi", "ROI", "ROI.plugin.glpk",
     "shiny", "bslib", "DT", "ggplot2", "scales",
     "ggrepel"  # optional — improves pitch label layout
   ))
   ```
3. Copy `R/auth.R.example` to `R/auth.R` and paste in fresh session cookies from your browser.

---

## Pipeline

Run scripts in order from RStudio:

```
# Pre-matchday (run Friday morning)
00b_fetch_fixtures.R        →  fixture_features.rds
01_spider.R                 →  all_players.rds
02_features.R               →  features.rds
03_model_pickrate.R         →  pred_pick_rate_MD{N}.rds
03_model_points.R           →  pred_points_MD{N}.rds  +  hsht_MD{N}.rds
04_optimizer.R              →  output/lineup_MD{N}.csv

# Matchday morning (~60–75 min before each kickoff)
00c_fetch_lineups.R         →  confirmed_starters_MD{N}.rds

# Post-matchday
06_regret.R                 →  regret_history.rds
```

The spider is **resumable**: already-scraped matchdays are skipped. Re-run after refreshing cookies if auth expires mid-session.

---

## Modeling Strategy

The central insight is the **HSHT stack** (High Scoring Hot Take): players predicted to score well but likely ignored by the crowd (≤3% pick rate). The pipeline uses two separate models to find the gap:

- **Model A** (`03_model_pickrate.R`): Bayesian beta regression (`brms`) with player random effects and a dispersion sub-model. Key findings: pick rate is strongly autocorrelated; velocity is mean-reverting (crowd overshoots after good games); consecutive sub-3% matchdays compound obscurity and tighten the posterior (`phi_n_sub3pct = +0.13`); popular players have higher pick rate variance than obscure ones (`phi_pr_lag1_01 = −2.58`). `p_hot_take` is a true posterior probability: `P(predicted pick rate ≤ 3%)`.
- **Model B** (`03_model_points.R`): brms hurdle-lognormal hierarchical model with player random effects. Predicts raw points distribution given form, minutes trend, fixture difficulty, and position.

The combined output per player:

| Column | Description |
|--------|-------------|
| `pred_pts_mean` | Posterior mean expected raw points |
| `pred_pts_lo80` / `pred_pts_hi80` | 80% credible interval |
| `pred_pick_rate` | Posterior mean predicted pick rate (%) |
| `pred_pr_lo80` / `pred_pr_hi80` | 80% credible interval on pick rate |
| `p_hot_take` | Posterior P(pick rate ≤ 3%) — derived from MCMC draws |
| `hsht_score` | `pred_pts_mean × P(HT) × 1.5` |
| `market_edge` | `pred_pts_mean / pred_pick_rate` |

---

## Optimizer

`04_optimizer.R` solves an integer linear program (ompr + GLPK) and produces **two lineups** per run:

- **Baseline** — maximises true expected value: `pred_pts_mean × (1 + 0.5 × P(HT))`
- **HSHT** — weighted composite: `α × pred_pts_mean + (1-α) × hsht_score` (default α = 0.7)

**Constraints:** exactly 11 players, max 1 per club, G=1, D∈[3,5], M∈[3,6], F∈[1,3], exactly 1 captain.

**Captain:** always the highest raw `pred_pts_mean` in the selected XI — hot-take probability is not used for the captain decision.

Output: `output/lineup_MD{N}.csv` with both lineups, plus a console diff showing which players differ between them.

---

## Scoring Rules

See `docs/Punktevergabe.txt` for the full breakdown. Key items:

- **Goals**: +4.0 pts | **Assists**: +1.0 | **Minutes**: +0.05/min
- **Goals conceded (GK)**: −1.0 per goal | **Outfield**: −0.25 per goal conceded
- **Yellow card**: −0.5 | **Red card**: −3.0
- **Captain**: raw points × 1.5
- **Hot-take** (≤3% pick rate at kickoff): raw points × 1.5
- **Matchpoints**: 1st = 100 pts, 2nd = 111 pts, then +1 per 11 pts

> `total_points` from the API includes the hot-take multiplier. All modeling uses `raw_points = sum(metric points)` — the pre-multiplier value.
