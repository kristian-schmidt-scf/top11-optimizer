library(dplyr)
library(tidyr)
library(stringr)
library(slider)
library(here)

# ---- 1. Collapse long → player × matchday ----
players_long <- readRDS(here("data", "processed", "all_players.rds"))

player_md <- players_long |>
  mutate(team_name = stringr::str_squish(team_name)) |>
  group_by(matchday_id, game_id, player_id, first_name, last_name,
           position, team_id, team_name, is_substitute) |>
  summarise(
    total_points = first(total_points),          # API value — includes hot-take ×1.5 when applicable
    raw_points   = sum(points, na.rm = TRUE),     # sum of metrics only, no multipliers
    .groups = "drop"
  ) |>
  # A player can appear under multiple game_ids for the same matchday if the API
  # returns cup fixtures alongside league games. Keep the highest-scoring row so
  # rolling features are computed on one row per player per matchday.
  group_by(player_id, matchday_id) |>
  slice_max(raw_points, n = 1, with_ties = FALSE) |>
  ungroup()

n_dupes <- nrow(player_md) - n_distinct(player_md[c("player_id", "matchday_id")])
if (n_dupes > 0) warning(n_dupes, " duplicate (player, matchday) rows remain after dedup")

# ---- 2. Rolling form features ----
# Use raw_points (not total_points) so the hot-take multiplier in 03_scorer_v1.R
# is the only place it is applied — total_points already bakes it in.
player_form <- player_md |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(
    n_played  = row_number(),
    pts_roll3 = slide_dbl(raw_points, mean, .before = 2),
    pts_roll5 = slide_dbl(raw_points, mean, .before = 4),
    pts_wt5      = slide_dbl(raw_points,
                              ~ weighted.mean(.x, seq_along(.x)),
                              .before = 4),
    pts_sd5      = slide_dbl(raw_points, sd, .before = 4),
    pts_momentum = slide_dbl(raw_points, mean, .before = 1) - lag(pts_roll3, 3)
  ) |>
  ungroup()

# ---- 2b. Per-metric rolling features ----
# Restrict players_long to the one game_id per player per matchday that
# player_md already selected (slice_max on raw_points). Without this,
# a player appearing in both a league and a cup fixture under the same
# matchday_id would have their stats summed across both games, and GKs
# would double-count via both "Gegentore" and "Gegentore (Torwart)".
players_long_dedup <- players_long |>
  semi_join(player_md |> select(player_id, matchday_id, game_id),
            by = c("player_id", "matchday_id", "game_id"))

# Minutes and goals rolling averages per player. NA for synthetic Season 7
# rows (no metric-level breakdown). min_roll5 is the key participation
# signal — it distinguishes regular starters from brief substitutes.
roll_metric <- function(data, label, col_name) {
  data |>
    filter(metric_label == label) |>
    mutate(team_name = str_squish(team_name)) |>
    group_by(player_id, matchday_id) |>
    summarise(val = sum(value, na.rm = TRUE), .groups = "drop") |>
    arrange(player_id, matchday_id) |>
    group_by(player_id) |>
    mutate(!!col_name := slide_dbl(val, mean, .before = 4, .complete = FALSE)) |>
    ungroup() |>
    select(player_id, matchday_id, !!col_name)
}

# Goals and assists: use player_md as base so 0s are included for non-scoring
# games — gives goals/assists per game played, not per goal/assist game.
# goals_full also supplies goals_md (instantaneous) for the goals_lag1 feature.
goals_full <- player_md |>
  select(player_id, matchday_id) |>
  left_join(
    players_long_dedup |>
      filter(metric_label == "Tore") |>
      group_by(player_id, matchday_id) |>
      summarise(goals_md = sum(value, na.rm = TRUE), .groups = "drop"),
    by = c("player_id", "matchday_id")
  ) |>
  mutate(goals_md = coalesce(goals_md, 0L)) |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(goals_roll5 = slide_dbl(goals_md, mean, .before = 4, .complete = FALSE)) |>
  ungroup()

goals_roll   <- goals_full |> select(player_id, matchday_id, goals_roll5)
goals_per_md <- goals_full |> select(player_id, matchday_id, goals_md)

assists_full <- player_md |>
  select(player_id, matchday_id) |>
  left_join(
    players_long_dedup |>
      filter(metric_label == "Vorlagen") |>
      group_by(player_id, matchday_id) |>
      summarise(assists_md = sum(value, na.rm = TRUE), .groups = "drop"),
    by = c("player_id", "matchday_id")
  ) |>
  mutate(assists_md = coalesce(assists_md, 0L)) |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(assists_roll5 = slide_dbl(assists_md, mean, .before = 4, .complete = FALSE)) |>
  ungroup()

assists_roll <- assists_full |> select(player_id, matchday_id, assists_roll5)

# Yellow cards are 0/1 per game — same 0-fill approach as above
yellow_roll <- player_md |>
  select(player_id, matchday_id) |>
  left_join(
    players_long_dedup |>
      filter(metric_label == "Gelbe Karte") |>
      group_by(player_id, matchday_id) |>
      summarise(yellow = as.numeric(any(value > 0)), .groups = "drop"),
    by = c("player_id", "matchday_id")
  ) |>
  mutate(yellow = coalesce(yellow, 0)) |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(yellow_roll5 = slide_dbl(yellow, mean, .before = 4, .complete = FALSE)) |>
  ungroup() |>
  select(player_id, matchday_id, yellow_roll5)

# Clean sheet rate: rolling mean of (team conceded 0 goals that MD).
# "Gegentore ALLE" and "Gegentore TW" only appear in the API when goals WERE
# conceded (value > 0), so NA after the left join means clean sheet.
# Computed per player rather than per team so it picks up partial appearances.
cs_full <- player_md |>
  select(player_id, matchday_id) |>
  left_join(
    players_long_dedup |>
      filter(
        (position == "G" & metric_label == "Gegentore (Torwart)") |
        (position != "G" & metric_label == "Gegentore")
      ) |>
      group_by(player_id, matchday_id) |>
      summarise(goals_conceded = sum(value, na.rm = TRUE), .groups = "drop"),
    by = c("player_id", "matchday_id")
  ) |>
  mutate(
    goals_conceded = coalesce(goals_conceded, 0),
    clean_sheet    = as.numeric(goals_conceded == 0)
  ) |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(
    clean_sheet_roll5    = slide_dbl(clean_sheet,    mean, .before = 4, .complete = FALSE),
    goals_conceded_roll5 = slide_dbl(goals_conceded, mean, .before = 4, .complete = FALSE)
  ) |>
  ungroup()

cs_roll <- cs_full |> select(player_id, matchday_id, clean_sheet_roll5)
gc_roll  <- cs_full |> select(player_id, matchday_id, goals_conceded_roll5)

# For minutes, fill 0 for matchdays where a player didn't appear so that
# recent non-appearances correctly drag down min_roll5.
all_mds <- sort(unique(player_md$matchday_id))

player_active <- player_md |>
  group_by(player_id) |>
  summarise(first_md = min(matchday_id), .groups = "drop") |>
  mutate(last_md = max(all_mds))  # extend to end of data so recent non-appearances show as 0

minutes_per_md <- players_long_dedup |>
  filter(metric_label == "Gespielte Minuten") |>
  group_by(player_id, matchday_id) |>
  summarise(minutes = sum(value, na.rm = TRUE), .groups = "drop")

min_full <- crossing(
    player_active |> select(player_id, first_md, last_md),
    tibble(matchday_id = all_mds)
  ) |>
  filter(matchday_id >= first_md, matchday_id <= last_md) |>
  select(player_id, matchday_id) |>
  left_join(minutes_per_md, by = c("player_id", "matchday_id")) |>
  mutate(minutes = coalesce(minutes, 0L)) |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(min_roll5 = slide_dbl(minutes, mean, .before = 4, .complete = FALSE)) |>
  ungroup() |>
  select(player_id, matchday_id, min_roll5)

saveRDS(min_full, here("data", "processed", "min_full.rds"))
message("min_full.rds: ", nrow(min_full), " rows | ", n_distinct(min_full$player_id), " players")

# Start rate: rolling mean of !is_substitute over last 5 appearances.
# 1.0 = started all 5; 0.0 = benched all 5. NA for a player's first match.
start_rate_roll <- player_md |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(start_rate5 = slide_dbl(as.numeric(!is_substitute), mean, .before = 4, .complete = FALSE)) |>
  ungroup() |>
  select(player_id, matchday_id, start_rate5)

player_form <- player_form |>
  left_join(min_full,     by = c("player_id", "matchday_id")) |>
  left_join(goals_roll,   by = c("player_id", "matchday_id")) |>
  left_join(assists_roll, by = c("player_id", "matchday_id")) |>
  left_join(yellow_roll,  by = c("player_id", "matchday_id")) |>
  left_join(cs_roll,         by = c("player_id", "matchday_id")) |>
  left_join(gc_roll,         by = c("player_id", "matchday_id")) |>
  left_join(start_rate_roll, by = c("player_id", "matchday_id")) |>
  left_join(goals_per_md,    by = c("player_id", "matchday_id"))

# ---- 3. Join pick rates from PDFs ----
pick_path <- here("data", "processed", "pick_rates.rds")

if (!file.exists(pick_path)) {
  message("pick_rates.rds missing — run 00_load_pick_rates.R first; pick_rate features will be NA")
  features <- player_form |>
    mutate(pick_rate = NA_real_, started_pdf = NA, hot_take = FALSE)
} else {
  pick_rates <- readRDS(pick_path)

  # API-sourced pick rates (from spider Step 5) already have player_id — join directly.
  # PDF-sourced pick rates (from 00_load_pick_rates.R) use player_name + team_name
  # and require fuzzy name matching (see block below).
  if ("player_id" %in% names(pick_rates)) {
    pick_matched <- pick_rates |>
      select(player_id, matchday_id, pick_rate) |>
      mutate(started_pdf = NA_integer_)
    message("Pick rates (API source): ", nrow(pick_matched), " rows | ",
            n_distinct(pick_matched$player_id), " players | ",
            n_distinct(pick_matched$matchday_id), " matchdays")
    features <- player_form |>
      left_join(pick_matched, by = c("player_id", "matchday_id")) |>
      mutate(hot_take = !is.na(pick_rate) & pick_rate <= 3.0)
  } else {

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
    "Freiburg",      "Sport-Club Freiburg",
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

  # Normalize names: German/Nordic romanization first (ä→ae not ä→a),
  # then TRANSLIT for remaining accents, then strip apostrophes and hyphens
  norm <- function(x) {
    x |>
      str_replace_all(c(
        "ä" = "ae", "Ä" = "ae", "ö" = "oe", "Ö" = "oe",
        "ü" = "ue", "Ü" = "ue", "ß" = "ss",
        "ø" = "oe", "Ø" = "oe", "æ" = "ae", "Æ" = "ae"
      )) |>
      iconv(from = "UTF-8", to = "ASCII//TRANSLIT") |>
      str_replace_all(c("'" = "", "-" = " ")) |>
      str_to_lower() |>
      str_squish()
  }

  # OCR / PDF spelling corrections (wrong → correct after norm)
  pdf_corrections <- tribble(
    ~wrong,          ~correct,
    "advullahu",     "avdullahu",
    "campell",       "campbell",
    "chukwiemeka",   "chukwuemeka",
    "el kannouss",   "el khannous",
    "gulasci",       "gulacsi",
    "illic",         "ilic",
    "kaminiski",     "kaminski",
    "mikelbrenchis", "mikelbrencis",
    "quedrago",      "ouedraogo",
    "viera",         "vieira"
  )

  # Five name keys per player: last_name, first+last, initial.last,
  # last word of last_name (Sambi Lokonga → lokonga),
  # last_name + " " + first_initial + "." (Conteh c. for Chukwuemeka Conteh)
  # str_squish on team_name handles stray tabs/spaces (e.g. "1. FC Köln\t")
  base_api <- player_md |>
    distinct(player_id, matchday_id, first_name, last_name, team_name) |>
    mutate(team_name = str_squish(team_name))

  api_keys <- bind_rows(
    base_api |> mutate(name_key = norm(last_name)),
    base_api |> mutate(name_key = norm(paste(first_name, last_name))),
    base_api |> mutate(name_key = paste0(str_to_lower(str_sub(first_name, 1, 1)),
                                          ".", norm(last_name))),
    base_api |> mutate(name_key = norm(word(last_name, -1))),
    base_api |> mutate(name_key = paste0(norm(last_name), " ",
                                          str_to_lower(str_sub(first_name, 1, 1)), "."))
  ) |>
    filter(name_key != "") |>
    distinct(player_id, matchday_id, team_name, name_key)

  pdf_keys <- pick_rates |>
    left_join(team_lookup, by = c("team_name" = "short")) |>
    mutate(
      name_norm = norm(player_name),
      team_full = coalesce(full, team_name)
    ) |>
    left_join(pdf_corrections, by = c("name_norm" = "wrong")) |>
    mutate(name_norm = coalesce(correct, name_norm)) |>
    select(-correct)

  # Step A: exact matching
  exact_full <- pdf_keys |>
    inner_join(api_keys,
               by = c("name_norm" = "name_key",
                      "matchday_id",
                      "team_full" = "team_name"))

  pick_matched <- exact_full |>
    distinct(player_id, matchday_id, pick_rate, started)

  # Step B: Jaro-Winkler fuzzy fallback for remaining unmatched rows
  # Matches within the same (team, matchday) only to minimise false positives
  if (!requireNamespace("stringdist", quietly = TRUE)) {
    message("Install 'stringdist' for fuzzy name matching: install.packages('stringdist')")
  } else {
    pdf_unmatched <- pdf_keys |>
      anti_join(exact_full, by = c("name_norm", "matchday_id", "team_full"))

    api_last <- base_api |>
      mutate(name_key = norm(last_name)) |>
      select(player_id, matchday_id, team_name, name_key)

    fuzzy_hits <- pdf_unmatched |>
      select(matchday_id, team_full, name_norm, pick_rate, started) |>
      inner_join(api_last, by = c("matchday_id", "team_full" = "team_name"),
                 relationship = "many-to-many") |>
      mutate(dist = stringdist::stringdist(name_norm, name_key, method = "jw")) |>
      group_by(matchday_id, team_full, name_norm) |>
      slice_min(dist, n = 1, with_ties = FALSE) |>
      ungroup() |>
      filter(dist > 0, dist < 0.15, nchar(name_norm) >= 4)

    if (nrow(fuzzy_hits) > 0) {
      message("\nFuzzy matches (", nrow(fuzzy_hits), " additional rows):")
      fuzzy_hits |>
        distinct(team_full, name_norm, name_key, dist) |>
        arrange(dist) |>
        print(n = 40)

      pick_matched <- bind_rows(
        pick_matched,
        fuzzy_hits |> distinct(player_id, matchday_id, pick_rate, started)
      ) |> distinct(player_id, matchday_id, pick_rate, started)
    }
  }

  n_total   <- nrow(pdf_keys)
  n_matched <- nrow(pick_matched)
  pct_miss  <- round((n_total - n_matched) / n_total * 100, 1)
  message("\nPick rate matching: ", n_matched, "/", n_total,
          " rows matched (", pct_miss, "% unmatched)")
  if (pct_miss > 10)
    warning("High unmatched rate — check team_lookup and player name formats in PDFs")

  features <- player_form |>
    left_join(pick_matched |> rename(started_pdf = started),
              by = c("player_id", "matchday_id")) |>
    mutate(hot_take = !is.na(pick_rate) & pick_rate <= 3.0)
  } # end PDF branch
}

# ---- 4. Pick-rate temporal features ----
# Computed after the pick_rates join so they work regardless of whether
# pick_rates.rds exists. Features depending on pick_rate will be NA when
# pick_rate is NA.
consecutive_true <- function(x) {
  result <- integer(length(x))
  count  <- 0L
  for (i in seq_along(x)) {
    count     <- if (isTRUE(x[i])) count + 1L else 0L
    result[i] <- count
  }
  result
}

features <- features |>
  arrange(player_id, matchday_id) |>
  group_by(player_id) |>
  mutate(
    started_lag1    = as.integer(coalesce(lag(started_pdf), FALSE)),
    pr_lag1         = lag(pick_rate),          # % units (0-100)
    pr_lag2         = lag(pick_rate, 2),
    pr_velocity     = pr_lag1 - pr_lag2,       # % pts per MD; negative = crowd losing interest
    n_sub3pct       = consecutive_true(!is.na(pick_rate) & pick_rate <= 3),
    pick_rate_roll5 = slide_dbl(pick_rate, mean, .before = 4, .complete = FALSE, na.rm = TRUE),
    hot_take_rate5  = slide_dbl(as.numeric(hot_take), mean, .before = 4, .complete = FALSE),
    goals_lag1      = lag(goals_md),           # goals scored last MD
    min_trend       = min_roll5 - lag(min_roll5, 2)  # 2-MD change in playing time
  ) |>
  ungroup()

# ---- 5. Fixture features (home advantage) ----
ff_path <- here("data", "processed", "fixture_features.rds")
if (file.exists(ff_path)) {
  fixture_features <- readRDS(ff_path)
  features <- features |>
    left_join(
      fixture_features |> select(matchday_id, team_name = team, home_flag = is_home),
      by = c("matchday_id", "team_name")
    )
} else {
  features <- features |> mutate(home_flag = NA)
  message("fixture_features.rds missing — home_flag set to NA; run 00b_fetch_fixtures.R first")
}

saveRDS(features, here("data", "processed", "features.rds"))
message("features.rds saved: ",
        nrow(features), " rows | ",
        n_distinct(features$player_id), " players | ",
        n_distinct(features$matchday_id), " matchdays")
