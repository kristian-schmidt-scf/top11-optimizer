library(brms)
library(dplyr)
library(here)

NEXT_MD <- 107L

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
# Lag pts_wt5 by 1: predict raw_points(t) using pts_wt5(t-1) to avoid
# using the same matchday's score as its own predictor.
# is_home is NA for all historical Rückrunde rows (not available from spider
# data), so it is excluded from the formula; add it once 00b_fetch_fixtures.R
# is extended to derive home/away from the matchups API.
model_data <- features |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(pts_wt5_lag1 = lag(pts_wt5)) |>
  ungroup() |>
  filter(!is.na(pts_wt5_lag1)) |>
  left_join(
    fixture_features |> rename(team_name = team),
    by = c("matchday_id", "team_name")
  ) |>
  filter(!is.na(opp_xga_roll5))

message("Training rows: ", nrow(model_data),
        " | players: ", n_distinct(model_data$player_id),
        " | matchdays: ", paste(range(model_data$matchday_id), collapse = "-"))

# ---- 3. Fit brms model ----
# family = student(): robust t-distribution handles occasional negative values
# from red-card games (no shift gymnastics needed).
# (1 | player_id): player random intercepts capture stable scoring baselines;
# these improve substantially when Hinrunde data (MDs 76-92) is included.
priors <- c(
  prior(normal(8, 10),    class = Intercept),  # rough prior: ~8 pts/game average
  prior(normal(0, 5),     class = b),
  prior(exponential(0.5), class = sigma),
  prior(gamma(2, 0.1),    class = nu),          # t degrees of freedom
  prior(exponential(0.5), class = sd)           # player RE sd
)

fit <- brm(
  raw_points ~ pts_wt5_lag1 + opp_xga_roll5 + position + (1 | player_id),
  data       = model_data,
  family     = student(),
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
# Use each player's most recent observed matchday as the predictor snapshot.
# pts_wt5 from the last observed MD becomes pts_wt5_lag1 for the upcoming MD.
last_obs <- features |>
  filter(!is.na(pts_wt5)) |>
  group_by(player_id) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    matchday_id  = NEXT_MD,
    pts_wt5_lag1 = pts_wt5
  ) |>
  left_join(
    fixture_features |>
      filter(matchday_id == NEXT_MD) |>
      rename(team_name = team),
    by = c("matchday_id", "team_name")
  ) |>
  filter(!is.na(opp_xga_roll5))

message("\nPlayers with MD", NEXT_MD, " fixture: ", nrow(last_obs))

# Posterior expected value with 80% credible interval.
# allow_new_levels = TRUE: for players not in training data, the model
# samples a new random effect from the estimated RE distribution.
epred <- posterior_epred(fit, newdata = last_obs, allow_new_levels = TRUE)

predictions <- last_obs |>
  mutate(
    matchday_id   = NEXT_MD,
    pred_pts_mean = round(apply(epred, 2, mean), 2),
    pred_pts_lo80 = round(apply(epred, 2, quantile, probs = 0.10), 2),
    pred_pts_hi80 = round(apply(epred, 2, quantile, probs = 0.90), 2)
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
