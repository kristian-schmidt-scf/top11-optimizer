# Top 11 Optimizer — manager-united.de

Bundesliga fantasy lineup optimizer for the **Top 11** game at [game.manager-united.de](https://game.manager-united.de).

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
├── output/                 # Lineup recommendations — gitignored
├── docs/
│   └── Punktevergabe.txt   # Scoring rules
└── README.md
```

## Setup

1. Clone the repo and open in RStudio (or set working directory to project root).
2. Install dependencies:
   ```r
   install.packages(c("httr", "jsonlite", "purrr", "dplyr", "here"))
   ```
3. Copy `R/auth.R.example` to `R/auth.R` and paste in fresh session cookies from your browser.

## Data Pipeline

Run scripts in order:

| Script | Purpose |
|--------|---------|
| `01_spider.R` | Scrapes all matchdays; checkpoints per matchday to `data/raw/checkpoints/` |
| `02_features.R` | Builds model features from long-format data *(planned)* |
| `03_model.R` | Predicts expected points distribution per player *(planned)* |
| `04_optimizer.R` | Selects optimal 11-player lineup *(planned)* |

The spider is **resumable**: already-scraped matchdays are skipped. Re-run after refreshing cookies if auth expires mid-session.

## Scoring Rules

See `docs/Punktevergabe.txt` for the full points breakdown. Key multipliers:

- **Captain**: raw points × 1.5
- **Hot-take** (≤3% pick rate): raw points × 1.5
- **Matchpoints**: 1st at 100pts, 2nd at 111pts, then +1 every 11pts

## Constraints

- 11 players per matchday
- Maximum **one player per Bundesliga club**
- Formation rules: TBD

## Data

Current dataset: Season 9 (January 2026 onwards), matchdays 93–107+, ~430 players.

Main processed file: `data/processed/all_players.rds`

Schema (long format — one row per metric per player per matchday):

| Column | Type | Description |
|--------|------|-------------|
| `matchday_id` | int | Internal matchday ID |
| `game_id` | int | Individual match ID |
| `player_id` | int | Player ID |
| `first_name`, `last_name` | chr | Player name |
| `position` | chr | G / D / M / F |
| `team_id`, `team_name` | int/chr | Club |
| `is_substitute` | lgl | Started as sub |
| `metric_id`, `metric_label` | int/chr | Stat type |
| `value` | num | Raw stat count |
| `pp` | num | Points per unit |
| `points` | num | `value × pp` |
| `total_points` | num | Total matchday points (repeated per metric row) |
