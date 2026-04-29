library(dplyr)
library(tidyr)
library(stringr)
library(slider)
library(here)

# ---- 1. Collapse long → player × matchday ----
players_long <- readRDS(here("data", "processed", "all_players.rds"))

player_md <- players_long |>
  distinct(matchday_id, game_id, player_id, first_name, last_name,
           position, team_id, team_name, is_substitute, total_points)

# ---- 2. Rolling form features ----
player_form <- player_md |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(
    n_played  = row_number(),
    pts_roll3 = slide_dbl(total_points, mean, .before = 2),
    pts_roll5 = slide_dbl(total_points, mean, .before = 4),
    pts_wt5   = slide_dbl(total_points,
                           ~ weighted.mean(.x, seq_along(.x)),
                           .before = 4)
  ) |>
  ungroup()

# ---- 3. Join pick rates from PDFs ----
pick_path <- here("data", "processed", "pick_rates.rds")

if (!file.exists(pick_path)) {
  message("pick_rates.rds missing — run 00_load_pick_rates.R first; pick_rate features will be NA")
  features <- player_form |>
    mutate(pick_rate = NA_real_, started_pdf = NA, hot_take = FALSE)
} else {
  pick_rates <- readRDS(pick_path)

  # PDF short names → API full team names
  # Verify against unique(player_md$team_name) if join rate is low
  team_lookup <- tribble(
    ~short,          ~full,
    "Bayern",        "FC Bayern München",
    "Dortmund",      "Borussia Dortmund",
    "Leverkusen",    "Bayer 04 Leverkusen",
    "Stuttgart",     "VfB Stuttgart",
    "Frankfurt",     "Eintracht Frankfurt",
    "Leipzig",       "RB Leipzig",
    "Hoffenheim",    "TSG Hoffenheim",
    "Freiburg",      "SC Freiburg",
    "Wolfsburg",     "VfL Wolfsburg",
    "Gladbach",      "Borussia Mönchengladbach",
    "Köln",          "1. FC Köln",
    "HSV",           "Hamburger SV",
    "Heidenheim",    "1. FC Heidenheim 1846",
    "Bremen",        "SV Werder Bremen",
    "Mainz",         "1. FSV Mainz 05",
    "Augsburg",      "FC Augsburg",
    "Union Berlin",  "1. FC Union Berlin",
    "St. Pauli",     "FC St. Pauli"
  )

  unmapped <- setdiff(unique(pick_rates$team_name), team_lookup$short)
  if (length(unmapped) > 0)
    warning("PDF team names not in lookup: ", paste(unmapped, collapse = ", "))

  # Build three name keys per API player: last_name, first+last, initial.last
  api_keys <- player_md |>
    distinct(player_id, matchday_id, first_name, last_name, team_name) |>
    mutate(
      key_last = str_to_lower(str_squish(last_name)),
      key_full = str_to_lower(str_squish(paste(first_name, last_name))),
      key_init = paste0(str_to_lower(str_sub(first_name, 1, 1)), ".",
                        str_to_lower(str_squish(last_name)))
    ) |>
    pivot_longer(starts_with("key_"), names_to = NULL, values_to = "name_key") |>
    select(player_id, matchday_id, team_name, name_key)

  pdf_keys <- pick_rates |>
    left_join(team_lookup, by = c("team_name" = "short")) |>
    mutate(
      name_norm = str_to_lower(str_squish(player_name)),
      team_full = coalesce(full, team_name)
    )

  pick_matched <- pdf_keys |>
    inner_join(api_keys,
               by = c("name_norm" = "name_key",
                      "matchday_id",
                      "team_full" = "team_name")) |>
    distinct(player_id, matchday_id, pick_rate, started)

  n_total   <- nrow(pdf_keys)
  n_matched <- nrow(pick_matched)
  pct_miss  <- round((n_total - n_matched) / n_total * 100, 1)
  message("Pick rate matching: ", n_matched, "/", n_total,
          " rows matched (", pct_miss, "% unmatched)")
  if (pct_miss > 20)
    warning("High unmatched rate — check team_lookup and player name formats in PDFs")

  features <- player_form |>
    left_join(pick_matched |> rename(started_pdf = started),
              by = c("player_id", "matchday_id")) |>
    mutate(hot_take = !is.na(pick_rate) & pick_rate <= 3.0)
}

saveRDS(features, here("data", "processed", "features.rds"))
message("features.rds saved: ",
        nrow(features), " rows | ",
        n_distinct(features$player_id), " players | ",
        n_distinct(features$matchday_id), " matchdays")
