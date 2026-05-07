library(brms)
library(dplyr)
library(here)

NEXT_MD <- 108L

# ---- 1. Load data ----
features         <- readRDS(here("data", "processed", "features.rds"))
fixture_features <- readRDS(here("data", "processed", "fixture_features.rds"))

message("Features: ", nrow(features), " rows | ",
        n_distinct(features$player_id), " players | ",
        n_distinct(features$matchday_id), " matchdays")

# ---- 2. Build model dataset ----
# Keep only rows with actual pick rate observations AND all required predictors.
# pr_velocity requires two prior MDs of pick rate data (pr_lag2 non-NA).
# min_trend requires two prior MDs of minutes data.
# Response squeezed to open (0, 1) per Smithson & Verkuilen (2006):
#   y' = (y * (n - 1) + 0.5) / n
model_data <- features |>
  filter(
    !is.na(pick_rate),
    !is.na(pr_lag1),
    !is.na(pr_velocity),
    !is.na(min_trend),
    !is.na(pts_momentum)
  ) |>
  left_join(
    fixture_features |> rename(team_name = team),
    by = c("matchday_id", "team_name")
  ) |>
  filter(!is.na(opp_xga_roll5)) |>
  mutate(
    n_rows          = n(),
    pr_01           = (pick_rate / 100 * (n_rows - 1) + 0.5) / n_rows,
    pr_lag1_01      = pr_lag1 / 100,
    pr_vel_01       = pr_velocity / 100,
    min_trend_sc    = min_trend / 90,        # scale to roughly [-1, 1]
    goals_lag1      = coalesce(goals_lag1, 0),
    pts_momentum_sc = pts_momentum / 10,     # scale: typical range ~ [-1.5, 1.5]
    hot_take_rate5  = coalesce(hot_take_rate5, 0),
    start_rate5     = coalesce(start_rate5, 0.5)
  )

message("Training rows: ", nrow(model_data),
        " | players: ", n_distinct(model_data$player_id),
        " | matchdays: ", paste(range(model_data$matchday_id), collapse = "-"))

# ---- 3. Fit brms Bayesian beta regression ----
# Mean (mu) formula: crowd pick rate is driven by:
#   - where pick rate was last MD (pr_lag1_01) — strong autocorrelation
#   - direction of crowd interest (pr_vel_01) — going up or down
#   - player recent form (pts_wt5) — crowd chases performance
#   - form momentum (pts_momentum_sc) — crowd chases improving, not just good
#   - consecutive MDs below 3% (n_sub3pct) — crowd discovery lag
#   - fraction of last 5 MDs below 3% (hot_take_rate5) — medium-term obscurity
#   - goals scored last MD (goals_lag1) — high-visibility events spike pick rate
#   - position — GKs have structurally different crowd dynamics
#   - playing time trend (min_trend_sc) — more minutes → more crowd attention
#   - start rate over last 5 MDs (start_rate5) — starters more visible to crowd
#   - fixture difficulty (opp_xga_roll5) — crowd piles into easy fixtures
#   - player random effect — captures stable star-power / obscurity baseline
#
# Precision (phi) formula: how predictable is this player's pick rate?
#   - high pr_lag1 → more stable (popular players stay popular)
#   - more consecutive sub-3% MDs → more stable in obscurity
#   - player random effect — some players are inherently volatile
#   (hot_take_rate5 and start_rate5 tested but null in phi — n_sub3pct subsumes them)
priors <- c(
  prior(normal(0, 2),    class = Intercept),
  prior(normal(0, 1),    class = b),
  prior(exponential(1),  class = sd),
  prior(normal(3, 1),    class = Intercept, dpar = phi),  # exp(3) ≈ 20: moderate precision
  prior(normal(0, 1),    class = b,         dpar = phi),
  prior(exponential(1),  class = sd,        dpar = phi)
)

fit <- brm(
  bf(pr_01 ~ pr_lag1_01 + pr_vel_01 + pts_wt5 +
             n_sub3pct + goals_lag1 + position +
             min_trend_sc + opp_xga_roll5 +
             hot_take_rate5 + start_rate5 + pts_momentum_sc + (1 | player_id),
     phi   ~ pr_lag1_01 + n_sub3pct + (1 | player_id)),
  data       = model_data,
  family     = Beta(),
  prior      = priors,
  chains     = 4,
  iter       = 2000,
  warmup     = 1000,
  cores      = parallel::detectCores(),
  seed       = 42,
  file       = here("data", "processed", "fit_pickrate_model"),
  file_refit = "on_change"
)

print(summary(fit))

# ---- 4. Predict for NEXT_MD ----
# Use each player's most recent observed matchday as predictor values.
# Join fixture features for NEXT_MD to get opponent difficulty.
last_obs <- features |>
  filter(!is.na(pick_rate), !is.na(pr_lag1), !is.na(pr_velocity), !is.na(min_trend)) |>
  group_by(player_id) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    pr_lag1_01      = pr_lag1 / 100,
    pr_vel_01       = pr_velocity / 100,
    min_trend_sc    = min_trend / 90,
    goals_lag1      = coalesce(goals_lag1, 0),
    pts_momentum_sc = coalesce(pts_momentum / 10, 0),
    hot_take_rate5  = coalesce(hot_take_rate5, 0),
    start_rate5     = coalesce(start_rate5, 0.5),
    matchday_id     = NEXT_MD
  ) |>
  left_join(
    fixture_features |>
      filter(matchday_id == NEXT_MD) |>
      rename(team_name = team),
    by = c("matchday_id", "team_name")
  ) |>
  filter(!is.na(opp_xga_roll5))

if (nrow(last_obs) == 0)
  stop("No players with MD", NEXT_MD, " fixture data — run 00b_fetch_fixtures.R first.")

message("Predicting for ", nrow(last_obs), " players (MD", NEXT_MD, ")")

# posterior_epred gives the posterior distribution of mu (expected pick rate).
# Each column is a player; each row is a posterior draw.
# p_hot_take = fraction of draws where mu <= 0.03 — a proper posterior probability.
pdraws <- posterior_epred(fit, newdata = last_obs, allow_new_levels = TRUE)

predictions <- last_obs |>
  mutate(
    matchday_id    = NEXT_MD,
    pred_pick_rate = round(colMeans(pdraws, na.rm = TRUE) * 100, 2),
    pred_pr_lo80   = round(apply(pdraws, 2, quantile, 0.10, na.rm = TRUE) * 100, 2),
    pred_pr_hi80   = round(apply(pdraws, 2, quantile, 0.90, na.rm = TRUE) * 100, 2),
    p_hot_take     = round(colMeans(pdraws <= 0.03, na.rm = TRUE), 4)
  ) |>
  select(player_id, first_name, last_name, position, team_name, matchday_id,
         pick_rate_last = pick_rate, pts_wt5_last = pts_wt5,
         pred_pick_rate, pred_pr_lo80, pred_pr_hi80, p_hot_take)

out_path <- here("data", "processed", paste0("pred_pick_rate_MD", NEXT_MD, ".rds"))
saveRDS(predictions, out_path)
message("\nPredictions saved: ", nrow(predictions), " players → ", out_path)

# Save draw matrix for simulation optimizer (04_optimizer.R).
# pdraws is [n_draws × n_players]; columns aligned to last_obs row order.
saveRDS(
  list(player_ids = last_obs$player_id, draws = pdraws),
  here("data", "processed", paste0("epred_pr_MD", NEXT_MD, ".rds"))
)
message("PR draw matrix saved: ", nrow(pdraws), " draws × ", ncol(pdraws), " players")

# ---- 5. Preview ----
cat("\n=== CONFIDENT HOT-TAKES (p_hot_take >= 0.5, sorted by pts_wt5) ===\n")
predictions |>
  filter(p_hot_take >= 0.5) |>
  arrange(desc(p_hot_take), desc(pts_wt5_last)) |>
  select(first_name, last_name, position, team_name,
         pick_rate_last, pred_pick_rate, pred_pr_lo80, pred_pr_hi80,
         p_hot_take, pts_wt5_last) |>
  print(n = 20)

cat("\n=== BORDERLINE CASES (p_hot_take 0.3-0.5 — uncertain either side) ===\n")
predictions |>
  filter(p_hot_take >= 0.3, p_hot_take < 0.5) |>
  arrange(desc(pts_wt5_last)) |>
  select(first_name, last_name, position, team_name,
         pick_rate_last, pred_pick_rate, pred_pr_lo80, pred_pr_hi80,
         p_hot_take, pts_wt5_last) |>
  print(n = 20)
