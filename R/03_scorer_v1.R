library(dplyr)
library(here)

NEXT_MD <- 107L  # MD107 = game Spieltag 15 = Bundesliga Spieltag 32

features <- readRDS(here("data", "processed", "features.rds"))

message("Data covers matchdays: ", min(features$matchday_id), "–", max(features$matchday_id))

# Most-recent stats snapshot per player
current <- features |>
  group_by(player_id) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup()

# Count appearances in the last 5 matchdays
last5_ids <- sort(unique(features$matchday_id)) |> tail(5)
n_last5 <- features |>
  filter(matchday_id %in% last5_ids) |>
  count(player_id, name = "n_last5")

shortlist <- current |>
  select(player_id, first_name, last_name, position, team_id, team_name,
         last_matchday = matchday_id,
         pts_roll3, pts_roll5, pts_wt5,
         pick_rate, hot_take, started_pdf) |>
  left_join(n_last5, by = "player_id") |>
  replace_na(list(n_last5 = 0L)) |>
  filter(n_last5 >= 2) |>  # must have featured in at least 2 of last 5 matchdays
  mutate(
    player_name  = paste(first_name, last_name),
    ht_mult      = if_else(hot_take, 1.5, 1.0),
    eff_pts_wt5  = round(pts_wt5 * ht_mult, 2),
    capt_eff_pts = round(eff_pts_wt5 * 1.5, 2),
    tier = case_when(
      hot_take & pts_wt5 >= 10 ~ "HOT TAKE",
      pts_wt5 >= 14            ~ "STRONG",
      pts_wt5 >= 10            ~ "SOLID",
      TRUE                     ~ "BENCH"
    )
  ) |>
  arrange(desc(eff_pts_wt5)) |>
  select(tier, player_name, position, team_name,
         pts_roll3, pts_roll5, pts_wt5,
         pick_rate, hot_take,
         eff_pts_wt5, capt_eff_pts,
         n_last5, last_matchday, started_pdf)

out <- here("output", paste0("shortlist_MD", NEXT_MD, ".csv"))
write.csv(shortlist, out, row.names = FALSE)
message("Shortlist saved: ", out)
message("Players: ", nrow(shortlist),
        " | HOT TAKEs: ", sum(shortlist$hot_take, na.rm = TRUE),
        " | STRONGs: ", sum(shortlist$tier == "STRONG"),
        " | SOLIDs: ", sum(shortlist$tier == "SOLID"))

# ---- Console preview ----
cat("\n=== CAPTAIN CANDIDATES (top 10 by capt_eff_pts) ===\n")
shortlist |>
  slice_head(n = 10) |>
  select(tier, player_name, position, team_name,
         pts_wt5, pick_rate, eff_pts_wt5, capt_eff_pts) |>
  print(n = 10)

cat("\n=== TOP 5 PER POSITION (by eff_pts_wt5) ===\n")
shortlist |>
  group_by(position) |>
  slice_max(eff_pts_wt5, n = 5, with_ties = FALSE) |>
  ungroup() |>
  arrange(position, desc(eff_pts_wt5)) |>
  select(position, tier, player_name, team_name,
         pts_wt5, pick_rate, eff_pts_wt5, capt_eff_pts, n_last5) |>
  print(n = 40)

if (any(shortlist$hot_take, na.rm = TRUE)) {
  cat("\n=== HOT TAKE CANDIDATES (≤3% pick rate) ===\n")
  shortlist |>
    filter(hot_take) |>
    select(player_name, position, team_name,
           pts_wt5, pick_rate, eff_pts_wt5, capt_eff_pts) |>
    print()
} else {
  cat("\nNo hot take candidates found — check that pick_rates.rds is populated.\n")
}

