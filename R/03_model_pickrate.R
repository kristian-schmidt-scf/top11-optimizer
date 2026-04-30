library(betareg)   # install.packages("betareg") if missing
library(dplyr)
library(here)

NEXT_MD <- 107L

# ---- 1. Load features ----
features <- readRDS(here("data", "processed", "features.rds"))

# pick_rate is in percent (0-100); only rows with PDF pick rate data are usable
# Lag features: the crowd's pick decision for matchday t is driven by what
# happened at t-1, so we use t-1 pick rate and form as predictors of t pick rate.
model_data <- features |>
  filter(!is.na(pick_rate)) |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(
    pr_lag1      = lag(pick_rate) / 100,
    pts_lag1     = lag(pts_wt5),
    started_lag1 = as.integer(coalesce(lag(started_pdf), FALSE))
  ) |>
  ungroup() |>
  filter(!is.na(pr_lag1), !is.na(pts_lag1))

message("Training rows: ", nrow(model_data),
        " | players: ", n_distinct(model_data$player_id),
        " | matchdays: ", paste(range(model_data$matchday_id), collapse = "-"))

# ---- 2. Beta regression ----
# Response must be in open interval (0, 1); apply Smithson & Verkuilen (2006)
# squeeze: y' = (y * (n-1) + 0.5) / n
n <- nrow(model_data)
model_data <- model_data |>
  mutate(
    pr     = pick_rate / 100,
    pr_adj = (pr * (n - 1) + 0.5) / n
  )

fit <- betareg(
  pr_adj ~ pr_lag1 + pts_lag1 + started_lag1 + position,
  data = model_data,
  link = "logit"
)

print(summary(fit))

# ---- 3. Predict for MD107 ----
# Predictor values = each player's most recent observed matchday
last_obs <- features |>
  filter(!is.na(pick_rate), !is.na(pts_wt5)) |>
  group_by(player_id) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    pr_lag1      = pick_rate / 100,
    pts_lag1     = pts_wt5,
    started_lag1 = as.integer(coalesce(started_pdf, FALSE))
  )

pred_mu  <- predict(fit, newdata = last_obs, type = "response")
pred_phi <- predict(fit, newdata = last_obs, type = "precision")

# P(pick_rate <= 3%) from the fitted Beta(mu*phi, (1-mu)*phi) distribution
p_hot_take <- pbeta(0.03, shape1 = pred_mu * pred_phi,
                          shape2 = (1 - pred_mu) * pred_phi)

predictions <- last_obs |>
  mutate(
    matchday_id    = NEXT_MD,
    pred_pick_rate = round(pred_mu * 100, 2),
    p_hot_take     = round(p_hot_take, 4)
  ) |>
  select(player_id, first_name, last_name, position, team_name, matchday_id,
         pick_rate_last = pick_rate, pts_wt5_last = pts_wt5,
         pred_pick_rate, p_hot_take)

saveRDS(predictions, here("data", "processed", "pred_pick_rate_MD107.rds"))
message("\nPredictions saved: ", nrow(predictions), " players")

# ---- 4. Preview ----
cat("\n=== TOP HSHT CANDIDATES (p_hot_take * pts_wt5_last) ===\n")
predictions |>
  mutate(hsht_proxy = round(p_hot_take * pts_wt5_last, 3)) |>
  arrange(desc(hsht_proxy)) |>
  select(first_name, last_name, position, team_name,
         pick_rate_last, pred_pick_rate, p_hot_take, pts_wt5_last, hsht_proxy) |>
  head(20) |>
  print(n = 20)

cat("\n=== PLAYERS PREDICTED BELOW 3% (hot-take zone) ===\n")
predictions |>
  filter(pred_pick_rate <= 3) |>
  arrange(desc(pts_wt5_last)) |>
  select(first_name, last_name, position, team_name,
         pick_rate_last, pred_pick_rate, p_hot_take, pts_wt5_last) |>
  print(n = 30)
