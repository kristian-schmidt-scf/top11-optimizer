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
- **Key packages**: httr, jsonlite, purrr, dplyr, here, tidymodels (planned), lpSolve or ompr (planned)
- **Data**: scraped from manager-united.de API via session-cookie auth
- **Current dataset**: Season 9 (Jan 2026+), matchdays 93–107+, ~434 players, ~96k rows

---

## Project Structure

```
top11/
├── R/
│   ├── auth.R.example      # Credential template — copy to auth.R and fill in
│   ├── auth.R              # Real credentials — gitignored, never committed
│   ├── 01_spider.R         # Scrapes player stats from the API
│   ├── 02_features.R       # Feature engineering (planned)
│   ├── 03_model.R          # Points prediction model (planned)
│   └── 04_optimizer.R      # Lineup optimizer (planned)
├── data/
│   ├── raw/checkpoints/    # Per-matchday .rds files — gitignored
│   └── processed/          # Combined dataset — gitignored
│       └── all_players.rds # Main data file (long format)
├── output/                 # Lineup recommendations — gitignored
├── docs/
│   └── Punktevergabe.txt   # Scoring rules
├── CLAUDE.md               # This file
└── README.md
```

---

## API Endpoints

Base URL: `https://api.manager-united.de/api/v1`  
All endpoints require session-cookie auth (see `R/auth.R`).

| Endpoint | Purpose |
|----------|---------|
| `GET /seasons/9/matchdays` | All matchday IDs for season 9 |
| `GET /matchups?matchday_id={id}` | All games for a matchday (home/away team IDs, game IDs) |
| `GET /matchups/team-lineup?team_id={id}&game_id={id}` | Full squad for a team in a game |
| `GET /players/profile/matchday?player_id={id}&matchday_id={id}` | Per-player stat breakdown |
| `GET /players/profile/season?player_id={id}&season_id=9` | Season aggregate stats |
| `GET /players/pickrate?player_id={id}&season_id=9` | Pick rate data |
| `GET /top11/lineups?user_id=859&matchday_id={id}` | User's lineup for a matchday |
| `GET /top11/points?matchday_id={id}&game=top11&user_id=859` | User's points for a matchday |

Auth expires mid-session — spider handles this gracefully and checkpoints progress.

---

## Main Data Schema

`data/processed/all_players.rds` — long format, one row per metric per player per matchday.

| Column | Type | Description |
|--------|------|-------------|
| `matchday_id` | int | Internal matchday ID (93–106 season 9) |
| `game_id` | int | Individual match ID |
| `player_id` | int | Player ID |
| `first_name`, `last_name` | chr | Player name |
| `position` | chr | G / D / M / F |
| `team_id`, `team_name` | int/chr | Club |
| `is_substitute` | lgl | Started as substitute |
| `metric_id`, `metric_label` | int/chr | Stat type (e.g. "Tore", "Gespielte Minuten") |
| `value` | num | Raw stat count |
| `pp` | num | Points per unit of this metric |
| `points` | num | value × pp |
| `total_points` | num | Total matchday points from API — **includes hot-take ×1.5 multiplier** when applicable; use `raw_points = sum(points)` for pre-multiplier score |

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
- Season 9 current matchday: ~107

---

## Project Goals & Roadmap

1. **Data pipeline** ✅ — `01_spider.R` working; needs cookie refresh each session
2. **Feature engineering** — fixture difficulty, form, position-adjusted scoring, pick rates
3. **Points model** — predict expected points *distribution* per player (not point estimates); Bayesian approach preferred
4. **Lineup optimizer** — ILP or heuristic to select optimal 11 subject to constraints; captain/hot-take selection
5. **Dashboard** — interactive R/HTML tool for reviewing recommendations

---

## Conventions

- Use `here::here()` for all file paths
- Credentials always in `R/auth.R` — never hardcoded, never committed
- Prefer tidyverse style; long format for metric-level data, wide for modeling/optimization
- Treat predicted values as distributions, not point estimates (stochastic epistemology)
- Checkpoint-based scraping: one `.rds` per matchday in `data/raw/checkpoints/`
