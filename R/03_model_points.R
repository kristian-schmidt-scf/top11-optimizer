library(brms)
library(dplyr)
library(tidyr)
library(here)

NEXT_MD <- 108L

# ---- 1. Load data ----
# NOTE: run 01_spider.R first (with fresh auth.R cookies) to scrape matchdays
# 76-92 (Season 9 Hinrunde). The spider skips already-completed checkpoints
# automatically — more data dramatically improves player random effects.
features         <- readRDS(here("data", "processed", "features.rds"))
fixture_features <- readRDS(here("data", "processed", "fixture_features.rds"))

message("Features: ", nrow(features), " rows | ",
        n_distinct(features$matchday_id), " matchdays | ",
        n_distinct(features$player_id), " players")

# ---- 2. Build model dataset ----
# Include non-played matchdays (raw_points = 0) from the complete minutes grid
# so the model learns that low min_roll5_lag1 predicts near-zero points.
# Without these rows the intercept reflects "average player who showed up"
# (~8 pts) and players with 0 recent minutes still get inflated predictions.
#
# pts_wt5 is forward-filled across non-played rows (carry last known form).
# Exclude NEXT_MD since it hasn't been played yet.
min_full <- readRDS(here("data", "processed", "min_full.rds"))

player_meta <- features |>
  group_by(player_id) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(player_id, position, team_name)

# Forward-fill form features across the full min_full grid (which includes
# 0-minute rows). This ensures recent non-appearances don't create NAs in
# the lagged predictors — we carry the last observed form forward.
form_ff <- features |>
  select(player_id, matchday_id, pts_wt5) |>
  right_join(min_full |> select(player_id, matchday_id),
             by = c("player_id", "matchday_id")) |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  fill(pts_wt5, .direction = "down") |>
  ungroup()

model_data <- min_full |>
  filter(matchday_id < NEXT_MD) |>
  left_join(form_ff |> select(player_id, matchday_id, pts_wt5),
            by = c("player_id", "matchday_id")) |>
  left_join(player_meta, by = "player_id") |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(
    pts_wt5_lag1   = lag(pts_wt5),
    min_roll5_lag1 = lag(min_roll5)
  ) |>
  ungroup() |>
  left_join(
    features |>
      distinct(player_id, matchday_id, .keep_all = TRUE) |>
      select(player_id, matchday_id, raw_points),
    by = c("player_id", "matchday_id")
  ) |>
  mutate(raw_points = coalesce(raw_points, 0)) |>
  left_join(
    fixture_features |> rename(team_name = team),
    by = c("matchday_id", "team_name")
  ) |>
  filter(!is.na(pts_wt5_lag1), !is.na(min_roll5_lag1), !is.na(opp_xga_roll5))

message("Training rows: ", nrow(model_data),
        " | players: ", n_distinct(model_data$player_id),
        " | matchdays: ", paste(range(model_data$matchday_id), collapse = "-"))

# ---- 3. Fit brms model ----
# family = hurdle_lognormal():
#   - hurdle component (hu): P(raw_points = 0), driven primarily by min_roll5_lag1
#   - lognormal component: E(log(raw_points) | raw_points > 0)
# posterior_epred() returns E[raw_points] = P(plays) * E(pts | plays),
# so non-starters are automatically down-weighted without any post-hoc filter.
# Negatives (red cards with no contributions) are clamped to 0 — they belong
# in the hurdle (no positive contribution) rather than distorting the lognormal.
model_data <- model_data |>
  mutate(raw_points_pos = pmax(raw_points, 0))

priors <- c(
  prior(normal(2, 1),   class = Intercept),          # log-scale: exp(2) ≈ 7 pts
  prior(normal(0, 1),   class = b),
  prior(normal(0, 1),   class = Intercept, dpar = sigma),  # log-scale baseline sigma
  prior(normal(0, 0.5), class = b,         dpar = sigma),  # position effects on sigma
  prior(exponential(0.5), class = sd),
  prior(normal(0, 2),   class = Intercept, dpar = hu),
  prior(normal(0, 1),   class = b,         dpar = hu)
)

fit <- brm(
  bf(raw_points_pos ~ pts_wt5_lag1 + min_roll5_lag1 + opp_xga_roll5 + position +
                      (1 | player_id),
     hu              ~ min_roll5_lag1 + (1 | player_id),
     sigma           ~ position),
  data       = model_data,
  family     = hurdle_lognormal(),
  prior      = priors,
  chains     = 4,
  iter       = 2000,
  warmup     = 1000,
  cores      = parallel::detectCores(),
  seed       = 42,
  file       = here("data", "processed", "fit_points_model"),
  file_refit = "on_change"
)

print(summary(fit))

# ---- 4. Predict for MD107 ----
# pts_wt5 from the player's most recent appearance; min_roll5_lag1 from the
# full matchday grid (includes 0s for non-appearances) so recent absences
# correctly reduce participation estimates.
min_full <- readRDS(here("data", "processed", "min_full.rds"))

last_min <- min_full |>
  group_by(player_id) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(player_id, min_roll5_lag1 = min_roll5)

last_obs <- features |>
  filter(!is.na(pts_wt5)) |>
  group_by(player_id) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    matchday_id  = NEXT_MD,
    pts_wt5_lag1 = pts_wt5
  ) |>
  left_join(last_min, by = "player_id") |>
  left_join(
    fixture_features |>
      filter(matchday_id == NEXT_MD) |>
      rename(team_name = team),
    by = c("matchday_id", "team_name")
  ) |>
  filter(!is.na(opp_xga_roll5), !is.na(min_roll5_lag1))

message("\nPlayers with MD", NEXT_MD, " fixture: ", nrow(last_obs))

# Posterior expected value with 80% credible interval.
# posterior_epred: draws of E[y|θ] — used for the mean (optimization target).
# posterior_predict: draws from the full predictive distribution including
#   lognormal variance + hurdle randomness — used for the 80% CI so that
#   coverage reflects actual outcome uncertainty, not just parameter uncertainty.
epred <- posterior_epred(fit,  newdata = last_obs, allow_new_levels = TRUE)
ppred <- posterior_predict(fit, newdata = last_obs, allow_new_levels = TRUE)

# Save draw matrix for simulation optimizer (04_optimizer.R).
# epred is [n_draws × n_players]; columns aligned to last_obs row order.
saveRDS(
  list(player_ids = last_obs$player_id, draws = epred),
  here("data", "processed", paste0("epred_pts_MD", NEXT_MD, ".rds"))
)
message("Points draw matrix saved: ", nrow(epred), " draws × ", ncol(epred), " players")

predictions <- last_obs |>
  mutate(
    matchday_id   = NEXT_MD,
    pred_pts_mean = round(apply(epred, 2, mean,                          na.rm = TRUE), 2),
    pred_pts_lo80 = round(apply(ppred, 2, quantile, probs = 0.10, na.rm = TRUE), 2),
    pred_pts_hi80 = round(apply(ppred, 2, quantile, probs = 0.90, na.rm = TRUE), 2)
  ) |>
  select(player_id, first_name, last_name, position, team_name, matchday_id,
         pts_wt5_last = pts_wt5, opp_xga_roll5,
         pred_pts_mean, pred_pts_lo80, pred_pts_hi80)

saveRDS(predictions, here("data", "processed", paste0("pred_points_MD", NEXT_MD, ".rds")))
message("Predictions saved: ", nrow(predictions), " players")

# ---- 5. Preview ----
cat("\n=== TOP 20 BY PREDICTED POINTS ===\n")
predictions |>
  arrange(desc(pred_pts_mean)) |>
  select(first_name, last_name, position, team_name,
         pts_wt5_last, pred_pts_mean, pred_pts_lo80, pred_pts_hi80) |>
  head(20) |>
  print(n = 20)

cat("\n=== TOP 5 PER POSITION ===\n")
predictions |>
  group_by(position) |>
  slice_max(pred_pts_mean, n = 5, with_ties = FALSE) |>
  ungroup() |>
  arrange(position, desc(pred_pts_mean)) |>
  select(position, first_name, last_name, team_name,
         pts_wt5_last, pred_pts_mean, pred_pts_lo80, pred_pts_hi80) |>
  print(n = 30)

# ---- 6. HSHT candidates (join with pick rate model output) ----
pr_path <- here("data", "processed", paste0("pred_pick_rate_MD", NEXT_MD, ".rds"))
if (file.exists(pr_path)) {
  pick_preds <- readRDS(pr_path)

  hsht <- predictions |>
    inner_join(pick_preds |> select(player_id, pred_pick_rate, p_hot_take),
               by = "player_id") |>
    mutate(
      hsht_score     = round(pred_pts_mean * p_hot_take * 1.5, 3),
      captain_value  = round(pred_pts_mean * 1.5, 2),
      market_edge    = round(pred_pts_mean / pmax(pred_pick_rate, 0.1), 2)
    ) |>
    arrange(desc(hsht_score))

  cat("\n=== TOP HSHT CANDIDATES (E[pts] × P(pick≤3%) × 1.5) ===\n")
  hsht |>
    head(20) |>
    select(first_name, last_name, position, team_name,
           pts_wt5_last, pred_pts_mean, pred_pick_rate, p_hot_take,
           hsht_score, captain_value) |>
    print(n = 20)

  cat("\n=== UNDERVALUED PICKS (high market_edge, pred_pts_mean >= 8) ===\n")
  hsht |>
    filter(pred_pts_mean >= 8) |>
    arrange(desc(market_edge)) |>
    select(first_name, last_name, position, team_name,
           pred_pts_mean, pred_pick_rate, market_edge, hsht_score) |>
    head(20) |>
    print(n = 20)

  saveRDS(hsht, here("data", "processed", paste0("hsht_MD", NEXT_MD, ".rds")))
  message("\nhsht_MD", NEXT_MD, ".rds saved: ", nrow(hsht), " players")
} else {
  message("\nSkipping HSHT section — run 03_model_pickrate.R first to generate ", pr_path)
}
