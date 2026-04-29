# Top 11 Optimizer — Project Plan

_Last updated: 2026-04-28_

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

## Phase 1 — Feature Engineering: `02_features.R`

**Goal:** Wide format — one row per player per matchday — with all predictive features.

| Feature | Description |
|---|---|
| `pts_roll3`, `pts_roll5` | Rolling mean of `total_points` over last 3 / 5 matchdays |
| `pts_weighted` | Recency-weighted average (more recent = higher weight) |
| `mins_roll3` | Rolling mean minutes played — proxy for fitness/selection |
| `is_starter_rate` | % of recent matchdays started (not substitute) |
| `pick_rate_roll3`, `pick_rate_roll5` | Rolling mean pick rate |
| `hot_take_rate` | % of last 5 matchdays where pick_rate ≤ 3% |
| `pick_rate_trend` | Slope of pick rate over last 5 MDs — rising = warning sign |
| `home_flag` | 1 if playing at home |
| `opp_goals_conceded_roll5` | Opponent goals conceded last 5 games (fixture difficulty proxy) |
| `position` | G / D / M / F as factor |

External data (full model): `worldfootballR` package → FBRef xG/xGA per team for richer fixture difficulty.

---

## Phase 2a — Simple Prototype Scorer: `03_scorer_v1.R`

**Goal:** Ranked shortlist for the upcoming matchday — no model training required.

Approach:
1. For each player, compute over last 5 matchdays:
   - `expected_pts` = recency-weighted average of `total_points`
   - `p_hot_take` = `hot_take_rate` (% of last 5 MDs with pick_rate ≤ 3%)
   - `effective_pts` = `expected_pts × (p_hot_take × 1.5 + (1 - p_hot_take) × 1.0)`
   - `captain_effective_pts` = `effective_pts × 1.5`
2. Filter to players whose club plays in the target matchday
3. Output ranked table per position + flag top ×2.25 stack candidate
4. Write to `output/shortlist_md{N}.csv`

---

## Phase 2b — Bayesian Points Model: `03_model.R`

**Goal:** Replace weighted average with a distributional prediction.

- Framework: `brms` — hierarchical model with player-level random effects
- Target: `total_points` (pre-multiplier raw score)
- Features: form, fixture difficulty (xGA from FBRef), home/away, minutes trend, position
- Output: posterior predictive distribution per player (mean + credible interval)
- Uncertainty matters: low-variance predictions preferred for captain/hot-take slot
- Validate on held-out matchdays (e.g. train 93–101, test 102–106)

---

## Phase 3 — Lineup Optimizer: `04_optimizer.R`

**Goal:** Select optimal full 11-player lineup.

- Framework: `ompr` (ILP)
- Decision variables: binary player selection, binary captain flag
- Constraints: exactly 11 players, exactly 1 captain, max 1 per club, formation rules
- Objective: maximise sum of `effective_pts`, with captain getting additional ×1.5 boost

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
| 2026-04-28 | Pick rates backfilled; spider updated |
| 2026-04-29 | `02_features.R` producing feature-rich wide dataset |
| 2026-04-30 | `03_scorer_v1.R` producing shortlist for MD107 |
| 2026-05-01 | Validate against MD106 actuals; tune weights |
| 2026-05-02 | Use shortlist for MD107 (Bundesliga Spieltag 32) |
| Week of 2026-05-05 | Bayesian model + external fixture data |
| Week of 2026-05-12 | Full lineup optimizer |

---

## Stack

- **Language**: R
- **Key packages**: httr, jsonlite, purrr, dplyr, here, brms, ompr, worldfootballR, shiny
- **Data**: scraped from manager-united.de API via session-cookie auth
- **External data**: FBRef via worldfootballR (fixture difficulty / xG)
