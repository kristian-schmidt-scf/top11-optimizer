# Top 11 Optimizer — Project Plan

_Last updated: 2026-05-02_

---

## Strategic insight

Since multipliers stack, a **captain who is also a hot take scores ×2.25** (1.5 × 1.5). The optimizer hunts for the _gap_ between Model B (high predicted points) and Model A (crowd ignores them). Finding that gap — a player the model loves and the crowd overlooks — is the core edge.

**Captain strategy:** The armband goes to the highest expected raw scorer in the XI, not a hot-take prospect. If a hot-take player's pick rate ends up above 3%, the ×1.5 multiplier doesn't apply and you've just multiplied a shaky score. The ×2.25 stack is a bonus, not a deliberate target.

---

## Game constraints

- 11 players per matchday, max 1 per Bundesliga club
- Formation rules: G=1, D∈[3,5], M∈[3,6], F∈[1,3]
- **Captain**: raw points × 1.5
- **Hot-take** (≤3% pick rate at kickoff): raw points × 1.5
- Multipliers stack: captain + hot-take = ×2.25
- Pick rate is NOT observable in advance — must be estimated from historical data

---

## Phase 0 — Data Ingestion ✅

| Script | Output | Status |
|---|---|---|
| `00_load_pick_rates.R` | `pick_rates.rds` | ✅ Done — parses pick rate PDFs (one per matchday), fuzzy-matches player names |
| `00b_fetch_fixtures.R` | `fixture_features.rds` | ✅ Done — pulls opponent xGA rolling averages via worldfootballR |
| `01_spider.R` | `all_players.rds` | ✅ Done — resumable spider, session-cookie auth, per-matchday checkpoints |

Pick rate data reliable from MD93 onwards (game rules changed). Spider handles auth expiry gracefully.

---

## Phase 1 — Feature Engineering: `02_features.R` ✅

Wide format — one row per player per matchday. All features computed from `raw_points = sum(metric points)` — not `total_points`, which already bakes in the ×1.5 hot-take multiplier.

### Implemented features

| Feature | Description |
|---|---|
| `pts_roll3`, `pts_roll5` | Rolling mean of `raw_points` |
| `pts_wt5` | Recency-weighted average (last 5 MDs) |
| `min_roll5` | Rolling mean minutes played; 0-filled for non-appearances |
| `min_trend` | `min_roll5 − lag(min_roll5, 2)` — playing time momentum |
| `goals_roll5` | Rolling mean goals scored |
| `goals_md` | Goals scored in a given matchday (instantaneous, not rolled) |
| `goals_lag1` | Goals scored last matchday — crowd visibility spike signal |
| `pick_rate` | From PDFs; NA where unavailable |
| `hot_take` | `pick_rate ≤ 3%` |
| `started_pdf` | Whether player started, per PDF |
| `started_lag1` | Whether player started last matchday |
| `pr_lag1`, `pr_lag2` | Lagged pick rates (% units, 0–100) |
| `pr_velocity` | `pr_lag1 − pr_lag2` — crowd interest direction |
| `n_sub3pct` | Consecutive matchdays with pick rate ≤ 3% — obscurity streak |

`min_full.rds` saved as a standalone intermediate (used by both models).

---

## Phase 2a — Prototype Scorer: `03_scorer_v1.R` ✅

Simple ranked shortlist — no model training.

- `eff_pts_wt5 = pts_wt5 × (1.5 if hot_take else 1.0)`
- Tiers: HOT TAKE (hot_take & pts_wt5 ≥ 10), STRONG (≥ 14), SOLID (≥ 10), BENCH
- Output: `output/shortlist_MD{N}.csv`

---

## Phase 2b — Two-Model HSHT System ✅

### Model A — Pick Rate: `03_model_pickrate.R` ✅

**Framework:** Bayesian beta regression (`brms`), upgraded from initial `betareg` prototype.

**Key design decisions:**
- Response squeezed to open (0,1) per Smithson & Verkuilen (2006): `y' = (y*(n-1) + 0.5) / n`
- Dispersion sub-model (`phi ~`) captures that popular players are *more* volatile than obscure ones
- Player random effects in both mu and phi formulas
- `p_hot_take = colMeans(posterior_epred(fit) <= 0.03)` — proper posterior probability, not a point estimate

**Formula:**
```r
bf(pr_01 ~ pr_lag1_01 + pr_vel_01 + pts_wt5 + started_lag1 +
           n_sub3pct + goals_lag1 + position +
           min_trend_sc + opp_xga_roll5 + (1 | player_id),
   phi   ~ pr_lag1_01 + n_sub3pct + (1 | player_id))
```

**Key findings from fitted model:**
- Pick rate is strongly autocorrelated (`pr_lag1_01` dominant predictor)
- Velocity is mean-reverting — crowd overshoots after good games then fades
- `n_sub3pct` tightens phi: long-obscure players are very predictably obscure (`phi_n_sub3pct ≈ +0.13`)
- Popular players have higher pick rate variance (`phi_pr_lag1_01 ≈ −2.58`)
- `goals_lag1` spikes pick rate (crowd reacts to visible events)

**Output:** `pred_pick_rate_MD{N}.rds` — posterior mean + 80% CI + `p_hot_take` per player.

---

### Model B — Points: `03_model_points.R` ✅

**Framework:** brms hurdle-lognormal hierarchical model with player random effects.

**Key design decisions:**
- Hurdle component handles the structural mass at 0 (player didn't play / scored nothing)
- Lognormal component captures the right-skewed raw points distribution
- Player random effects for both hurdle and lognormal components

**Output:** `pred_points_MD{N}.rds` + `hsht_MD{N}.rds` — combined per-player table with:

| Column | Description |
|---|---|
| `pred_pts_mean` | Posterior mean expected raw points |
| `pred_pts_lo80` / `pred_pts_hi80` | 80% credible interval |
| `pred_pick_rate` | Posterior mean predicted pick rate (%) |
| `pred_pr_lo80` / `pred_pr_hi80` | 80% CI on pick rate |
| `p_hot_take` | Posterior P(pick rate ≤ 3%) |
| `hsht_score` | `pred_pts_mean × P(HT) × 1.5` |
| `market_edge` | `pred_pts_mean / pred_pick_rate` |

---

## Phase 3 — Lineup Optimizer: `04_optimizer.R` ✅

**Framework:** `ompr` ILP solved with GLPK.

Produces **two lineups** per run:
- **Baseline** — true EV objective: `pred_pts_mean × (1 + 0.5 × P(HT))`
- **HSHT** — weighted composite: `α × pred_pts_mean + (1−α) × hsht_score` (default α = 0.7)

Captain bonus: `0.5 × pred_pts_mean` only — no P(HT) in captain objective (strategic decision).

Constraints: exactly 11 players, max 1 per club, G=1, D∈[3,5], M∈[3,6], F∈[1,3], exactly 1 captain.

Output: `output/lineup_MD{N}.csv` with both lineups + console diff.

---

## Phase 4 — Dashboard: `05_dashboard.R` ✅ (v1)

**Framework:** Shiny + bslib (`page_navbar`), ggplot2 pitch visualization, DT.

Three tabs:
- **Lineup** — ggplot2 schematic pitch with player labels (gold = captain, green = hot-take), value boxes (formation, predicted total, captain, hot-take count), lineup table
- **Shortlist** — DT table with position/pts/P(HT) filters, P(HT) color gradient, CSV/Excel export, pick rate 80% CI columns
- **Diagnostics** — predicted vs observed pick rate scatter, P(HT) distribution histogram, per-player pick rate history with prediction CI overlay

UI polish improvements tracked in **issue #11**.

---

## Milestone log

| Date | Deliverable |
|---|---|
| 2026-04-28 ✅ | Pick rates backfilled via PDFs; `00_load_pick_rates.R` complete |
| 2026-04-29 ✅ | `02_features.R` + `03_scorer_v1.R`; MD107 shortlist generated |
| 2026-04-29 ✅ | Hot-take double-counting bug fixed (issue #2); HSHT strategy defined |
| 2026-04-30 ✅ | `03_model_pickrate.R` — brms Beta regression with dispersion sub-model (issue #10) |
| 2026-04-30 ✅ | `04_optimizer.R` — ILP optimizer, baseline + HSHT lineups (issue #7) |
| 2026-05-02 ✅ | `03_model_points.R` — brms hurdle-lognormal points model |
| 2026-05-02 ✅ | `05_dashboard.R` — Shiny dashboard v1 (issue #11 open for polish) |

---

## Open work

| Issue | Description | Priority |
|---|---|---|
| #11 | Dashboard UI polish (label overlap, scroll, loading states) | Low |

---

## Stack

- **Language**: R
- **Key packages**: httr, jsonlite, purrr, dplyr, slider, here, brms, ompr, ompr.roi, ROI.plugin.glpk, worldfootballR, shiny, bslib, DT, ggplot2
- **Data**: scraped from manager-united.de API via session-cookie auth
- **External data**: FBRef via worldfootballR (opponent xGA / fixture difficulty)
- **Current dataset**: Season 9 (Jan 2026+), MDs 93–107, ~430 players
