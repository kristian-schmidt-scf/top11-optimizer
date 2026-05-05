library(curl)
library(jsonlite)
library(purrr)
library(dplyr)
library(slider)
library(here)

# Season 9 constants
MD_OFFSET  <- 75L   # matchday_id = BL_Spieltag + MD_OFFSET
BL_WK_MIN  <- 18L   # first BL Spieltag in Season 9 (Rückrunde start, Jan 2026)
NEXT_MD_ID <- 108L  # upcoming matchday

# ---- 1. Derive team GA from all_players.rds ----
# No external data source: actual goals conceded per game are in the spider data.
# Column kept as `xga` / `xga_roll5` for downstream compatibility.
# Swap for true xG if a reliable scrape-free source becomes available.
players <- readRDS(here("data", "processed", "all_players.rds"))

# All unique team-game combinations (includes 0-0 games with no "Tore" rows)
all_team_games <- players |>
  mutate(team_name = stringr::str_squish(team_name)) |>
  distinct(matchday_id, game_id, team_id, team_name)

# Goals per team per game — left join ensures 0-0 games get goals = 0
team_goals <- all_team_games |>
  left_join(
    players |>
      filter(metric_label == "Tore") |>
      group_by(matchday_id, game_id, team_id) |>
      summarise(goals = sum(value, na.rm = TRUE), .groups = "drop"),
    by = c("matchday_id", "game_id", "team_id")
  ) |>
  mutate(goals = coalesce(goals, 0L))

# Self-join: each team's GA = opponent's goals in the same game
# game_id is unique per match so joining on matchday_id + game_id avoids fan-out
team_ga <- team_goals |>
  inner_join(
    team_goals |> select(matchday_id, game_id, opp_id = team_id, opponent = team_name, ga = goals),
    by = c("matchday_id", "game_id"),
    relationship = "many-to-many"
  ) |>
  filter(team_id != opp_id) |>
  select(matchday_id, team = team_name, opponent, ga)

message("team_ga: ", nrow(team_ga), " rows | ",
        n_distinct(team_ga$matchday_id), " matchdays | ",
        n_distinct(team_ga$team), " teams")

# Season 9 Rückrunde: matchday_id 93-106
played <- team_ga |> filter(matchday_id >= (BL_WK_MIN + MD_OFFSET))
message("Season 9 Rückrunde rows: ", nrow(played), " (expect 14 MDs x 18 team-rows = 252)")

# ---- 2. Rolling GA over last 5 games ----
team_xga <- played |>
  arrange(team, matchday_id) |>
  group_by(team) |>
  mutate(
    xga       = ga,
    xga_roll5 = slide_dbl(ga, mean, .before = 4, .complete = FALSE)
  ) |>
  ungroup()

saveRDS(team_xga, here("data", "processed", "team_xga.rds"))
message("\nteam_xga.rds: ", nrow(team_xga), " rows | ", n_distinct(team_xga$team), " teams")

# ---- 3. Historical fixture features (matchdays 93-106) ----
# is_home not available from spider data — set NA; enrich later via matchups API
hist_fixture_features <- team_xga |>
  select(matchday_id, team, opponent) |>
  left_join(
    team_xga |> select(matchday_id, team, opp_xga_roll5 = xga_roll5),
    by = c("matchday_id", "opponent" = "team")
  ) |>
  mutate(is_home = as.logical(NA)) |>
  select(matchday_id, team, is_home, opp_xga_roll5)

# ---- 4. Upcoming matchday fixture features ----
# Fetch fixtures live from the API — no need to update a hardcoded tribble each week.
auth_file <- here("R", "auth.R")
if (!file.exists(auth_file)) stop("R/auth.R not found — copy auth.R.example and add credentials.")
source(auth_file)

h_fix <- new_handle()
handle_setopt(h_fix, cookie = COOKIE_HEADER,
              useragent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36")
handle_setheaders(h_fix,
  "accept"           = "application/json",
  "origin"           = "https://game.manager-united.de",
  "referer"          = "https://game.manager-united.de/",
  "x-requested-with" = "XMLHttpRequest",
  "x-xsrf-token"     = XSRF_TOKEN
)

matchups_url <- paste0("https://api.manager-united.de/api/v1/matchups?matchday_id=", NEXT_MD_ID)
resp_raw <- curl_fetch_memory(matchups_url, handle = h_fix)
if (resp_raw$status_code != 200)
  stop("Matchups API returned ", resp_raw$status_code, " for MD", NEXT_MD_ID,
       " — check auth.R credentials.")

matchups <- fromJSON(rawToChar(resp_raw$content), simplifyVector = FALSE)

next_md_fixtures <- map_dfr(matchups$games, function(g) {
  tibble(
    home_team = stringr::str_squish(g$home_team$name),
    away_team = stringr::str_squish(g$away_team$name)
  )
})

message("\nMD", NEXT_MD_ID, " fixtures fetched from API (", nrow(next_md_fixtures), " games):")
print(next_md_fixtures)

known_teams <- unique(team_xga$team)
api_teams   <- unique(c(next_md_fixtures$home_team, next_md_fixtures$away_team))
unmatched   <- setdiff(api_teams, known_teams)
if (length(unmatched) > 0)
  warning("API team names not in team_xga (name mismatch) — fix in 00b_fetch_fixtures.R:\n  ",
          paste(unmatched, collapse = "\n  "))

last_xga <- team_xga |>
  group_by(team) |>
  slice_max(matchday_id, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(team, opp_xga_roll5 = xga_roll5)

next_md_fixture_features <- bind_rows(
  next_md_fixtures |> transmute(matchday_id = NEXT_MD_ID, team = home_team, opponent = away_team, is_home = TRUE),
  next_md_fixtures |> transmute(matchday_id = NEXT_MD_ID, team = away_team, opponent = home_team, is_home = FALSE)
) |>
  left_join(last_xga |> rename(opponent = team), by = "opponent") |>
  select(matchday_id, team, is_home, opp_xga_roll5)

# ---- 5. Save ----
fixture_features <- bind_rows(hist_fixture_features, next_md_fixture_features)

saveRDS(fixture_features, here("data", "processed", "fixture_features.rds"))
message("\nfixture_features.rds: ", nrow(fixture_features), " rows | ",
        n_distinct(fixture_features$matchday_id), " matchdays")

# Sanity: every matchday should have exactly 18 team rows (9 games x 2 sides)
counts <- fixture_features |>
  filter(!is.na(opp_xga_roll5)) |>
  count(matchday_id)
low <- filter(counts, n < 18)
if (nrow(low) > 0) {
  message("\nWARNING - matchdays with <18 team rows:")
  print(low)
}
