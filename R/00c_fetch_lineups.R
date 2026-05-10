library(dplyr)
library(stringr)
library(purrr)
library(here)
library(jsonlite)
library(curl)

# ---- Config ----
NEXT_MD     <- 108L
ESPN_LEAGUE <- "ger.1"          # ESPN slug for Bundesliga
ESPN_BASE   <- "https://site.api.espn.com/apis/site/v2/sports/soccer"
DAYS_AHEAD  <- 10L              # scan this many days forward for fixtures

# ---- Helper: fetch + parse ESPN JSON ----
espn_get <- function(url) {
  resp <- curl::curl_fetch_memory(url)
  if (resp$status_code != 200L)
    stop("ESPN API status ", resp$status_code, " for: ", url)
  jsonlite::fromJSON(rawToChar(resp$content), simplifyVector = FALSE)
}

null_to_na <- function(x, default = NA_character_) if (is.null(x)) default else x

# ---- 1. Load our player pool ----
players_long <- readRDS(here("data", "processed", "all_players.rds"))

player_pool <- players_long |>
  mutate(team_name = str_squish(team_name)) |>
  distinct(player_id, first_name, last_name, team_name, position)

message("Player pool: ", nrow(player_pool), " unique players")

# ---- 2. Fetch upcoming Bundesliga fixtures from ESPN scoreboard ----
message("\nFetching Bundesliga scoreboard from ESPN (next ", DAYS_AHEAD, " days)...")

all_events <- list()
for (d in format(seq(Sys.Date(), Sys.Date() + DAYS_AHEAD, by = "day"), "%Y%m%d")) {
  url <- sprintf("%s/%s/scoreboard?dates=%s&limit=20", ESPN_BASE, ESPN_LEAGUE, d)
  sb  <- tryCatch(espn_get(url), error = function(e) NULL)
  if (!is.null(sb) && length(sb$events) > 0)
    all_events <- c(all_events, sb$events)
}

if (length(all_events) == 0)
  stop("No Bundesliga events found in the next ", DAYS_AHEAD, " days from ESPN. ",
       "Check that the league slug '", ESPN_LEAGUE, "' is correct.")

# Deduplicate (same event can appear on multiple date queries)
all_events <- all_events[!duplicated(map_chr(all_events, "id"))]
message("Found ", length(all_events), " unique events")

events_df <- map_dfr(all_events, function(ev) {
  tibble(
    event_id   = ev$id,
    name       = null_to_na(ev$name),
    date       = null_to_na(ev$date),
    match_date = as.Date(str_sub(null_to_na(ev$date), 1, 10)),
    status     = null_to_na(ev$status$type$name),
    completed  = isTRUE(ev$status$type$completed)
  )
})

message("Events:")
print(events_df |> select(event_id, name, date, status, completed))

# --- Matchday filter ---
# Only fetch games that haven't kicked off yet. Remove the !completed filter
# temporarily if you need to test against a finished game.
upcoming_events <- events_df |> filter(!completed)

if (nrow(upcoming_events) == 0)
  stop("No upcoming events found.")

# Restrict to the nearest matchday only (min date), so we don't ping
# game summaries for fixtures that are 7+ days away.
nearest_date    <- min(upcoming_events$match_date, na.rm = TRUE)
upcoming_events <- upcoming_events |> filter(match_date == nearest_date)
message("\nNearest matchday date: ", nearest_date,
        " — ", nrow(upcoming_events), " game(s)")

event_ids <- unique(upcoming_events$event_id)
message("Fetching lineups for event IDs: ", paste(event_ids, collapse = ", "))

# ---- 3. Fetch confirmed lineups from ESPN summary endpoint ----
# Lineups appear in the 'rosters' field ~60-75 min before kickoff.
lineup_rows <- list()

for (eid in event_ids) {
  url     <- sprintf("%s/%s/summary?event=%s", ESPN_BASE, ESPN_LEAGUE, eid)
  summary <- tryCatch(espn_get(url), error = function(e) {
    message("  Could not fetch summary for event ", eid, ": ", conditionMessage(e))
    NULL
  })
  
  if (is.null(summary) || is.null(summary$rosters) || length(summary$rosters) == 0) next
  
  for (roster in summary$rosters) {
    team_name_espn <- null_to_na(roster$team$displayName)
    if (length(roster$roster) == 0) next
    
    for (entry in roster$roster) {
      lineup_rows <- c(lineup_rows, list(tibble(
        event_id    = eid,
        espn_team   = team_name_espn,
        player_name = null_to_na(entry$athlete$displayName),
        starter     = isTRUE(entry$starter)
      )))
    }
  }
}

if (length(lineup_rows) == 0)
  stop("No lineup data returned from ESPN — lineups may not be published yet.\n",
       "ESPN typically publishes lineups 60-75 minutes before kickoff.\n",
       "Try again closer to kickoff.")

lineups_raw <- bind_rows(lineup_rows)
message("\nTotal player-game rows from ESPN: ", nrow(lineups_raw))
message("Columns: ", paste(names(lineups_raw), collapse = ", "))

starters_raw <- lineups_raw |>
  filter(starter) |>
  transmute(
    espn_name = str_squish(player_name),
    espn_team = str_squish(espn_team)
  )

message("Confirmed starters scraped: ", nrow(starters_raw),
        " (expected ~", length(event_ids) * 22, " for ", length(event_ids), " game(s))")

# ---- 4. Team name mapping: ESPN → our API names ----
espn_team_lookup <- tribble(
  ~espn,                         ~api,
  "Bayern Munich",               "FC Bayern München",
  "Borussia Dortmund",           "Borussia Dortmund",
  "Bayer Leverkusen",            "Bayer 04 Leverkusen",
  "VfB Stuttgart",               "VfB Stuttgart",
  "Stuttgart",                   "VfB Stuttgart",
  "Eintracht Frankfurt",         "Eintracht Frankfurt",
  "RB Leipzig",                  "RB Leipzig",
  "TSG Hoffenheim",              "TSG Hoffenheim",
  "Hoffenheim",                  "TSG Hoffenheim",
  "SC Freiburg",                 "Sport-Club Freiburg",
  "Freiburg",                    "Sport-Club Freiburg",
  "VfL Wolfsburg",               "VfL Wolfsburg",
  "Wolfsburg",                   "VfL Wolfsburg",
  "Borussia Monchengladbach",    "Borussia Mönchengladbach",
  "Borussia Mönchengladbach",    "Borussia Mönchengladbach",
  "B. Mönchengladbach",          "Borussia Mönchengladbach",
  "1. FC Koln",                  "1. FC Köln",
  "1. FC Köln",                  "1. FC Köln",
  "FC Cologne",                  "1. FC Köln",   
  "Hamburg SV",                  "Hamburger SV",
  "Hamburger SV",                "Hamburger SV",
  "HSV",                         "Hamburger SV",
  "1. FC Heidenheim",            "1. FC Heidenheim 1846",
  "Heidenheim",                  "1. FC Heidenheim 1846",
  "Werder Bremen",               "SV Werder Bremen",
  "1. FSV Mainz 05",             "1. FSV Mainz 05",
  "Mainz",                       "1. FSV Mainz 05",
  "FC Augsburg",                 "FC Augsburg",
  "Augsburg",                    "FC Augsburg",
  "1. FC Union Berlin",          "1. FC Union Berlin",
  "Union Berlin",                "1. FC Union Berlin",
  "FC St. Pauli",                "FC St. Pauli",
  "St. Pauli",                   "FC St. Pauli"
)

unmapped_teams <- setdiff(
  na.omit(unique(starters_raw$espn_team)),
  espn_team_lookup$espn
)
if (length(unmapped_teams) > 0)
  warning("ESPN team names not in espn_team_lookup — add entries:\n  ",
          paste(unmapped_teams, collapse = "\n  "))

# ---- 5. Name normalisation ----
norm <- function(x) {
  x |>
    str_replace_all(c(
      "ä" = "ae", "Ä" = "ae",
      "ö" = "oe", "Ö" = "oe",
      "ü" = "ue", "Ü" = "ue",
      "ß" = "ss",
      "ø" = "oe", "Ø" = "oe",
      "æ" = "ae", "Æ" = "ae"
    )) |>
    iconv(from = "UTF-8", to = "ASCII//TRANSLIT") |>
    str_replace_all(c("'" = "", "-" = " ")) |>
    str_to_lower() |>
    str_squish()
}

# Some API last names carry a disambiguation prefix (e.g. "N.Schlotterbeck").
# Strip it so "nico schlotterbeck" matches Nico, not Keven.
strip_prefix <- function(x) str_remove(x, "^[A-Za-z]\\.")

# Build name keys per player in our pool
api_keys <- bind_rows(
  player_pool |> mutate(name_key = norm(last_name)),
  player_pool |> mutate(name_key = norm(paste(first_name, last_name))),
  player_pool |> mutate(name_key = paste0(str_to_lower(str_sub(first_name, 1, 1)),
                                          ".", norm(last_name))),
  player_pool |> mutate(name_key = norm(word(last_name, -1))),
  player_pool |> mutate(name_key = paste0(norm(last_name), " ",
                                          str_to_lower(str_sub(first_name, 1, 1)), ".")),
  # Full name with prefix stripped — "nico schlotterbeck" matches Nico not Keven
  player_pool |> mutate(name_key = norm(paste(first_name, strip_prefix(last_name))))
) |>
  filter(!is.na(name_key), name_key != "") |>
  distinct(player_id, team_name, name_key)

# ---- 6. Match ESPN starters → player_id ----
espn_keys <- starters_raw |>
  left_join(espn_team_lookup, by = c("espn_team" = "espn")) |>
  mutate(
    api_team  = coalesce(api, espn_team),
    name_norm = norm(espn_name)
  )

# Step A: exact match on (name_key, team_name)
exact_matches <- espn_keys |>
  inner_join(api_keys, by = c("name_norm" = "name_key", "api_team" = "team_name")) |>
  distinct(espn_name, api_team, player_id)

# Step A2: first-token match — handles players stored by a single name/nickname
# e.g. ESPN "Jobe Bellingham" → first token "jobe" matches last_name = "Jobe"
first_token_matches <- espn_keys |>
  anti_join(exact_matches, by = c("espn_name", "api_team")) |>
  mutate(name_first = word(name_norm, 1)) |>
  inner_join(api_keys, by = c("name_first" = "name_key", "api_team" = "team_name")) |>
  distinct(espn_name, api_team, player_id)

exact_matches <- bind_rows(exact_matches, first_token_matches) |>
  distinct(espn_name, api_team, player_id)

# Step A3: last-word match — handles multi-word ESPN names like "Eric Anders Smith"
# where the last token "smith" matches last_name key "smith"
last_word_matches <- espn_keys |>
  anti_join(exact_matches, by = c("espn_name", "api_team")) |>
  mutate(name_last = word(name_norm, -1)) |>
  inner_join(api_keys, by = c("name_last" = "name_key", "api_team" = "team_name")) |>
  distinct(espn_name, api_team, player_id)

exact_matches <- bind_rows(exact_matches, last_word_matches) |>
  distinct(espn_name, api_team, player_id)

message("\nExact name matches: ", nrow(exact_matches), "/", nrow(starters_raw))

# Step B: Jaro-Winkler fuzzy fallback for unmatched rows
unmatched_espn <- espn_keys |>
  anti_join(exact_matches, by = c("espn_name", "api_team"))

fuzzy_matches <- tibble(espn_name = character(), api_team = character(), player_id = integer())

if (nrow(unmatched_espn) > 0) {
  if (!requireNamespace("stringdist", quietly = TRUE)) {
    message("Install 'stringdist' for fuzzy name matching: install.packages('stringdist')")
  } else {
    api_last <- player_pool |>
      mutate(name_key = norm(last_name)) |>
      select(player_id, team_name, name_key)
    
    fuzzy_candidates <- unmatched_espn |>
      select(espn_name, api_team, name_norm) |>
      mutate(name_last = word(name_norm, -1)) |>
      inner_join(api_last, by = c("api_team" = "team_name"),
                 relationship = "many-to-many")

    fuzzy_hits <- fuzzy_candidates |>
      mutate(dist = stringdist::stringdist(name_last, name_key, method = "jw")) |>
      group_by(api_team, name_norm) |>
      slice_min(dist, n = 1, with_ties = FALSE) |>
      ungroup() |>
      filter(dist < 0.18, nchar(name_last) >= 3)
    
    if (nrow(fuzzy_hits) > 0) {
      message("Fuzzy matches (", nrow(fuzzy_hits), " additional):")
      fuzzy_hits |>
        select(api_team, espn_name, name_key, dist) |>
        arrange(dist) |>
        print(n = 40)
      
      fuzzy_matches <- fuzzy_hits |>
        distinct(espn_name, api_team, player_id)
    }
  }
}

all_matches <- bind_rows(exact_matches, fuzzy_matches) |>
  distinct(espn_name, api_team, player_id)

n_total   <- nrow(starters_raw)
n_matched <- nrow(all_matches)
pct_miss  <- round((n_total - n_matched) / n_total * 100, 1)
message("\nMatching summary: ", n_matched, "/", n_total, " starters matched (",
        pct_miss, "% unmatched)")

if (pct_miss > 20)
  warning("High unmatched rate (", pct_miss, "%). Check:\n",
          "  1. espn_team_lookup entries (print unique(starters_raw$espn_team))\n",
          "  2. New players not yet in all_players.rds")

unmatched_final <- espn_keys |>
  anti_join(all_matches, by = c("espn_name", "api_team"))
if (nrow(unmatched_final) > 0) {
  message("Unmatched starters (", nrow(unmatched_final), "):")
  print(unmatched_final |> select(espn_team, espn_name, api_team, name_norm))
}

# ---- 7. Save output ----
confirmed_starters <- all_matches |>
  mutate(matchday_id = NEXT_MD, confirmed_starter = TRUE) |>
  select(matchday_id, player_id, confirmed_starter)

out_path <- here("data", "processed", paste0("confirmed_starters_MD", NEXT_MD, ".rds"))
saveRDS(confirmed_starters, out_path)
message("\nSaved: ", out_path)
message("Confirmed starters: ", nrow(confirmed_starters),
" | Unique teams with lineups: ", n_distinct(all_matches$api_team),                         
"\n  ", paste(sort(unique(all_matches$api_team)), collapse = " | "))  
pool_size <- n_distinct(player_pool$player_id)
pct_cov   <- round(nrow(confirmed_starters) / pool_size * 100, 1)
message("Coverage: ", nrow(confirmed_starters), "/", pool_size,
        " players in pool (", pct_cov, "% — expect ~", length(event_ids) * 22,
        " starters for ", length(event_ids), " game(s) with lineups confirmed)")

