library(dplyr)
library(here)

NEXT_MD <- 108L

# ---- Load inputs ----
features <- readRDS(here("data", "processed", "features.rds"))
hsht     <- readRDS(here("data", "processed", paste0("hsht_MD", NEXT_MD, ".rds")))

message("Features matchdays: ", min(features$matchday_id), "–", max(features$matchday_id))
message("HSHT players loaded: ", nrow(hsht))

# ---- Reference stats: last observed per player ----
current <- features |>
  group_by(player_id) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup()

# ---- Appearance count in last 5 matchdays ----
last5_ids <- sort(unique(features$matchday_id)) |> tail(5)
n_last5 <- features |>
  filter(matchday_id %in% last5_ids) |>
  count(player_id, name = "n_last5")

# ---- Build shortlist ----
shortlist <- hsht |>
  inner_join(
    current |> select(player_id, team_id, pts_roll3, pts_roll5,
                      pick_rate, started_pdf,
                      last_matchday = matchday_id),
    by = "player_id"
  ) |>
  left_join(n_last5, by = "player_id") |>
  replace_na(list(n_last5 = 0L)) |>
  filter(n_last5 >= 2) |>
  mutate(
    player_name = paste(first_name, last_name),
    hot_take    = pred_pick_rate <= 0.03,
    tier = case_when(
      hot_take & pred_pts_mean >= 10 ~ "HOT TAKE",
      pred_pts_mean >= 14            ~ "STRONG",
      pred_pts_mean >= 10            ~ "SOLID",
      TRUE                           ~ "BENCH"
    )
  ) |>
  arrange(desc(pred_pts_mean)) |>
  select(tier, player_name, position, team_name,
         pred_pts_mean, pred_pts_lo80, pred_pts_hi80,
         pred_pick_rate, p_hot_take, hot_take,
         hsht_score, captain_value, market_edge,
         pts_wt5 = pts_wt5_last, pts_roll3, pts_roll5, pick_rate,
         n_last5, last_matchday, started_pdf)

# ---- Save ----
out <- here("output", paste0("shortlist_MD", NEXT_MD, ".csv"))
write.csv(shortlist, out, row.names = FALSE)
message("Shortlist saved: ", out)
message("Players: ", nrow(shortlist),
        " | HOT TAKEs: ", sum(shortlist$hot_take, na.rm = TRUE),
        " | STRONGs: ", sum(shortlist$tier == "STRONG"),
        " | SOLIDs: ", sum(shortlist$tier == "SOLID"))

# ---- Console preview ----
cat("\n=== CAPTAIN CANDIDATES (top 10 by pred_pts_mean) ===\n")
shortlist |>
  slice_head(n = 10) |>
  select(tier, player_name, position, team_name,
         pts_wt5, pred_pts_mean, pred_pts_lo80, pred_pts_hi80,
         pred_pick_rate, captain_value) |>
  print(n = 10)

cat("\n=== TOP 5 PER POSITION (by pred_pts_mean) ===\n")
shortlist |>
  group_by(position) |>
  slice_max(pred_pts_mean, n = 5, with_ties = FALSE) |>
  ungroup() |>
  arrange(position, desc(pred_pts_mean)) |>
  select(position, tier, player_name, team_name,
         pts_wt5, pred_pts_mean, pred_pick_rate, hsht_score, n_last5) |>
  print(n = 40)

if (any(shortlist$hot_take, na.rm = TRUE)) {
  cat("\n=== HOT TAKE CANDIDATES (pred_pick_rate ≤ 3%) ===\n")
  shortlist |>
    filter(hot_take) |>
    arrange(desc(hsht_score)) |>
    select(player_name, position, team_name,
           pred_pts_mean, pred_pick_rate, p_hot_take, hsht_score, captain_value) |>
    print()
} else {
  cat("\nNo hot take candidates — check pred_pick_rate_MD", NEXT_MD, ".rds.\n", sep = "")
}

cat("\n=== TOP UNDERVALUED PICKS (high market_edge, pred_pts_mean ≥ 8) ===\n")
shortlist |>
  filter(pred_pts_mean >= 8) |>
  arrange(desc(market_edge)) |>
  head(10) |>
  select(player_name, position, team_name,
         pred_pts_mean, pred_pick_rate, market_edge, hsht_score) |>
  print(n = 10)
