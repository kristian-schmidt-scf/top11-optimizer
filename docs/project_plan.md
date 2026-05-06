# Top 11 Optimizer — Project Plan

_Last updated: 2026-05-06_

---

## Strategic insight

### The multiplier structure

Two multipliers apply independently:
- **Captain** (×1.5): one player per lineup, chosen before kickoff
- **Hot-take** (×1.5): any player with ≤3% pick rate at kickoff

They stack to ×2.25 when the same player receives both — but chasing that stack as a deliberate target is a mistake (see captain strategy below).

### The exploitable signal: crowd lag

The crowd chases last week's performance. A player who scored big in MD _N_ will be heavily picked in MD _N+1_, even if their fixture is harder or their minutes trend is down. This one-week lag is systematic and exploitable.

The pipeline separates this into two independent models:
- **Model A** predicts where the crowd will go (pick rate)
- **Model B** predicts where the points will come from (raw points)

The gap between them — players Model B rates highly but Model A predicts the crowd will ignore — is the signal. That gap is quantified as:

```
HSHT score  = E(raw_points) × P(pick_rate ≤ 3%) × 1.5
market_edge = E(raw_points) / pred_pick_rate       # "undervalued" ratio
```

### The 3% threshold effect

There is a step function in the game's reward structure at 3% pick rate: above it, no hot-take multiplier; at or below it, ×1.5. This means a player predicted at 4% pick rate is categorically less interesting than one at 2%, even if their expected raw points are identical. `p_hot_take = P(pick_rate ≤ 3%)` is a proper posterior probability (derived from full MCMC draws) that accounts for this threshold explicitly.

### Captain strategy

The armband goes to the **highest expected raw scorer in the selected XI**, not a hot-take prospect. Reasons:
1. If a hot-take player's actual pick rate lands above 3%, the ×1.5 multiplier is lost — you end up multiplying a volatile score by 1.5 with no upside
2. Hot-take candidates tend to have higher score variance (that's part of why the crowd ignores them) — the wrong player for a guaranteed 1.5× boost
3. The ×2.25 stack may happen naturally when the best scorer is also genuinely obscure, but it is a bonus, not a target

Captain bonus in the optimizer: `0.5 × pred_pts_mean` only — no P(HT) term.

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
| `00_load_pick_rates.R` | `pick_rates.rds` | ✅ Legacy — PDF parsing + fuzzy name matching; superseded by spider Step 5 |
| `00b_fetch_fixtures.R` | `fixture_features.rds` | ✅ Done — derives opp xGA from spider data; fetches upcoming fixture list live from API |
| `01_spider.R` | `all_players.rds` + `pick_rates.rds` | ✅ Done — resumable spider (curl-based, persistent handle, XSRF auto-sync); Step 5 fetches pick rates directly from API |

Pick rate data from API (`player_pick_rates` field, 0–100% scale, `player_id` keyed — no fuzzy matching needed). Spider uses `curl` package instead of `httr` to avoid cookie double-encoding and XSRF rotation issues (issue #1). `02_features.R` detects API-sourced pick_rates by presence of `player_id` column and skips the PDF fuzzy-match block.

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
| `assists_roll5` | Rolling mean assists |
| `clean_sheet_roll5` | Rolling mean clean sheet rate |
| `goals_md` | Goals scored in a given matchday (instantaneous, not rolled) |
| `goals_lag1` | Goals scored last matchday — crowd visibility spike signal |
| `pick_rate` | From API (spider Step 5); NA where unavailable |
| `hot_take` | `pick_rate ≤ 3%` |
| `started_pdf` | NA when using API pick rates (no starting XI data from API) |
| `pr_lag1`, `pr_lag2` | Lagged pick rates (% units, 0–100) |
| `pr_velocity` | `pr_lag1 − pr_lag2` — crowd interest direction |
| `n_sub3pct` | Consecutive matchdays with pick rate ≤ 3% — obscurity streak |
| `pts_sd5` | Rolling std dev of `raw_points` over last 5 MDs — score variance signal |
| `pts_momentum` | `slide_mean(raw_points, 2) − lag(pts_roll3, 3)` — recent vs earlier form |
| `goals_conceded_roll5` | Rolling mean goals conceded per MD (companion to `clean_sheet_roll5`) |
| `start_rate5` | Rolling mean of started (not substitute) over last 5 appearances |
| `pick_rate_roll5` | Rolling mean pick rate over last 5 MDs (NA-aware) |
| `hot_take_rate5` | Rolling mean of `hot_take` indicator — how often the player is obscure |
| `home_flag` | `TRUE` if playing at home; from `fixture_features.rds` (`is_home` column) |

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
bf(pr_01 ~ pr_lag1_01 + pr_vel_01 + pts_wt5 +
           n_sub3pct + goals_lag1 + position +
           min_trend_sc + opp_xga_roll5 + (1 | player_id),
   phi   ~ pr_lag1_01 + n_sub3pct + (1 | player_id))
```

`started_lag1` dropped: posterior mean −0.008, 95% CI [−0.09, +0.08] — effectively zero. Also unavailable when using API-sourced pick rates (spider Step 5 has no starting XI data).

**Key findings from fitted model:**
- Pick rate is strongly autocorrelated (`pr_lag1_01 ≈ +4.74` logit — dominant predictor)
- Velocity is mean-reverting (`pr_vel_01 ≈ −2.40`) — crowd overshoots after good games then fades
- `min_trend_sc ≈ +0.72` — second-strongest fixed effect; rising minutes attracts crowd attention
- `n_sub3pct ≈ −0.14` per MD tightens phi: long-obscure players are very predictably obscure (`phi_n_sub3pct ≈ +0.14`)
- Popular players have higher pick rate variance (`phi_pr_lag1_01 ≈ −2.29`)
- `goals_lag1 ≈ +0.18` spikes pick rate (crowd reacts to visible events)
- Position effects negligible once form/history accounted for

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
| 2026-05-05 ✅ | Issue #1 resolved — spider rewritten to use `curl` (persistent handle, XSRF auto-sync, raw cookie string) |
| 2026-05-05 ✅ | Pick rates now fetched from API (spider Step 5); `00b_fetch_fixtures.R` fetches fixtures live; `started_lag1` dropped from pick rate model |
| 2026-05-06 ✅ | Issue #9 resolved — `02_features.R` extended with 7 new features: `pts_sd5`, `pts_momentum`, `goals_conceded_roll5`, `start_rate5`, `pick_rate_roll5`, `hot_take_rate5`, `home_flag` |

---

## Open work

| Issue | Description | Priority |
|---|---|---|
| #13 | Enrich pick rate model with new features from issue #9 | High |
| #12 | Enrich points model with new features from issue #9 | High |
| #11 | Dashboard UI polish (label overlap, scroll, loading states) | Low |
| #6 | Position-specific sigma in points model | Medium |
| #8 | Upgrade scorer to use model predictions | Medium |

---

## Stack

- **Language**: R
- **Key packages**: curl, jsonlite, purrr, dplyr, slider, here, brms, ompr, ompr.roi, ROI.plugin.glpk, shiny, bslib, DT, ggplot2
- **Data**: scraped from manager-united.de API via session-cookie auth (`curl` package, persistent handle)
- **External data**: opponent xGA derived from spider data (actual goals conceded); fixture schedule from API
- **Current dataset**: Season 9 (Jan 2026+), MDs 93–108, ~448 players
