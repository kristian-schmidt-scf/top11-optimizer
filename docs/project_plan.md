# Top 11 Optimizer — Project Plan

_Last updated: 2026-04-29_

---

## Strategic insight

Since multipliers stack, a **captain who is also a hot take scores ×2.25** (1.5 × 1.5). That is the single highest-leverage decision in the game. The optimizer should explicitly hunt for this combination — a player who is (a) predicted to score well, (b) reliably unpopular, and (c) worth stacking both multipliers on.

---

## Game constraints

- 11 players per matchday, max 1 per Bundesliga club (always all 18 clubs play)
- Allowed formations: 4-3-3, 4-4-2, 3-5-2, 3-6-1, 5-4-1, 3-4-3, 4-5-1, 5-3-2
- **Captain**: raw points × 1.5
- **Hot-take** (≤3% pick rate): raw points × 1.5
- Multipliers stack: captain + hot-take = ×2.25
- Pick rate is NOT observable in advance — must be estimated from historical data

---

## Phase 0 — Pick Rate Data Enrichment

**Goal:** Add per-matchday pick rates to the dataset.

- Update `01_spider.R` to hit `/players/pickrate?player_id={id}&season_id=9` for each player × matchday
- Store as separate checkpoints: `data/raw/checkpoints/pickrates_md_{id}.rds`
- Combine into `data/processed/pick_rates.rds` — one row per player per matchday
- Columns: `player_id`, `matchday_id`, `pick_rate`
- Fallback: Excel sheet with historical pick rates if API returns season-only data

Note: Pick rate data is only reliable from matchday 93 onwards (game rules changed).

---

## Phase 1 — Feature Engineering: `02_features.R` ✅

**Goal:** Wide format — one row per player per matchday — with all predictive features.

**Status:** Basic form features + pick rate join implemented. Metric-level features to be added before model training.

**Note:** Use `raw_points = sum(metric points)` throughout — `total_points` from the API already bakes in the ×1.5 hot-take multiplier (verified empirically).

### Form features (implemented)
| Feature | Description |
|---|---|
| `pts_roll3`, `pts_roll5` | Rolling mean of `raw_points` over last 3 / 5 matchdays |
| `pts_wt5` | Recency-weighted average of `raw_points` (last 5 MDs) |
| `pick_rate` | From PDFs; NA where unavailable |
| `hot_take` | `pick_rate ≤ 3%` |
| `started_pdf` | Whether player started, per PDF |

### Metric-level features (to add)
| Feature | Source metric | Notes |
|---|---|---|
| `mins_roll3`, `mins_roll5` | Gespielte Minuten | Fitness/selection proxy; most predictive for whether a player plays |
| `is_starter_rate5` | `is_substitute` | % of last 5 MDs started; low = rotation risk |
| `goals_roll3`, `goals_roll5` | Tore | Recent goal scoring |
| `assists_roll3` | Assists | Recent creative output |
| `goals_per_90_season` | Tore / mins | Rate-adjusted scoring; accounts for partial appearances |
| `pts_sd5` | `raw_points` | Std dev over last 5 — risk signal; low = reliable, high = boom/bust |
| `pts_momentum` | `raw_points` | Avg last 2 MDs minus avg previous 3 MDs — positive = heating up |
| `clean_sheet_rate5` | Goals conceded = 0 | GK/DEF only |
| `goals_conceded_per_game5` | Goals conceded | GK/DEF only |
| `motm_rate5` | Man of the Match | Rate in last 5 MDs |
| `pick_rate_roll3`, `pick_rate_roll5` | `pick_rate` | Rolling mean pick rate |
| `pick_rate_trend` | `pick_rate` | Slope over last 5 MDs — rising = crowd catching on |
| `hot_take_rate5` | `hot_take` | % of last 5 MDs as hot take |
| `home_flag` | game fixture | 1 if playing at home next MD |
| `opp_xga_roll5` | FBRef via worldfootballR | Opponent goals conceded tendency — fixture difficulty |

External data: `worldfootballR` package → FBRef xGA per team per matchday.

---

## Phase 2a — Simple Prototype Scorer: `03_scorer_v1.R` ✅

**Goal:** Ranked shortlist for the upcoming matchday — no model training required.

Implemented:
- `pts_wt5` = recency-weighted average of `raw_points` (last 5 MDs)
- `eff_pts_wt5` = `pts_wt5 × ht_mult` where `ht_mult = 1.5` if `hot_take`, else `1.0`
- `capt_eff_pts` = `eff_pts_wt5 × 1.5`
- Tiers: HOT TAKE (hot_take & pts_wt5 ≥ 10), STRONG (pts_wt5 ≥ 14), SOLID (pts_wt5 ≥ 10), BENCH
- Output: `output/shortlist_MD{N}.csv`

---

## Phase 2b — Two-Model HSHT System

### Strategic concept: High Scoring Hot Take (HSHT)

The ×2.25 captain + hot-take stack is the single highest-leverage decision. A HSHT candidate is a player who is both predicted to score well AND likely to be overlooked by the crowd (pick rate ≤ 3%). The key insight is that **these two signals are not independent** — the crowd chases last week's performance, creating a lag that the model can exploit.

**HSHT score:**
```
HSHT_score   = E(raw_points) × P(pick_rate ≤ 3%) × 1.5
market_edge  = E(raw_points) / pred_pick_rate    # undervalued ratio — primary sort key
captain_pts  = HSHT_score × 1.5
```

---

### Model A — Pick Rate Prediction: `03_model_pickrate.R`

**Goal:** Predict next-matchday pick rate as a continuous value.

- Framework: beta regression (pick_rate is 0–1 bounded) or log-normal if zero-inflated
- Target: `pick_rate` (next matchday)
- Key features: `pick_rate_roll3`, `pick_rate_trend`, `pts_roll3` (lagged — crowd reacts to last MD), `position`, team tier
- Critical constraint: only 14 MDs of pick_rate data — keep model simple, avoid overfitting
- Output: `pred_pick_rate` per player per upcoming MD
- Validate: train on MDs 93–103, test on 104–106

**Design note:** The crowd lags by ~1 MD. A player who scored big in MD N will be picked more in MD N+1. This lag is the exploitable signal — find players whose `pred_pts` (Model B) outpaces their `pred_pick_rate` (Model A).

---

### Model B — Points Prediction: `03_model_points.R`

**Goal:** Replace weighted average with a distributional prediction.

- Framework: `brms` — hierarchical model with player-level random effects
- Target: `raw_points` (pre-multiplier; `total_points` from API includes hot-take ×1.5)
- Features: form features, metric-level rates (goals/90, mins_roll3, pts_sd5), fixture difficulty (opp_xga_roll5), home_flag, position, pts_momentum
- Output: posterior predictive distribution per player — mean + 90% credible interval
- Uncertainty matters: for captain, prefer low-variance + high-mean; for hot-take, variance matters less
- Validate: train on MDs 93–101, test on 102–106

---

## Phase 3 — Lineup Optimizer: `04_optimizer.R`

**Goal:** Select optimal full 11-player lineup.

- Framework: `ompr` (ILP)
- Decision variables: binary player selection, binary captain flag
- Constraints: exactly 11 players, exactly 1 captain, max 1 per club, formation rules
- Objective: maximise `sum(eff_pts)` where captain gets additional ×1.5 boost
- HSHT logic: optimizer explicitly considers `market_edge` score to surface ×2.25 stack candidates

---

## Phase 4 — Dashboard: `05_dashboard.R`

- Shiny app: Shortlist / Lineup / Historical accuracy tabs
- Fixture difficulty heatmap per club
- Pick rate trend sparklines per player
- One-click lineup generation + captain recommendation
- Track actual vs predicted points each matchday

---

## Milestone plan

| Target | Deliverable |
|---|---|
| 2026-04-28 ✅ | Pick rates backfilled via PDFs; `00_load_pick_rates.R` complete |
| 2026-04-29 ✅ | `02_features.R` + `03_scorer_v1.R` complete; MD107 shortlist generated |
| 2026-04-29 ✅ | hot-take double-counting bug fixed (Issue #2); HSHT strategy defined |
| Week of 2026-05-05 | Metric-level features added to `02_features.R`; worldfootballR xGA data fetched |
| Week of 2026-05-05 | Model A (`03_model_pickrate.R`) fit and validated |
| Week of 2026-05-05 | Model B (`03_model_points.R`) fit and validated |
| Week of 2026-05-12 | Full lineup optimizer (`04_optimizer.R`) with HSHT captain logic |
| Week of 2026-05-19 | Shiny dashboard (`05_dashboard.R`) |

---

## Stack

- **Language**: R
- **Key packages**: httr, jsonlite, purrr, dplyr, here, brms, ompr, worldfootballR, shiny
- **Data**: scraped from manager-united.de API via session-cookie auth
- **External data**: FBRef via worldfootballR (fixture difficulty / xG)
