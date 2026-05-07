library(dplyr)
library(stringr)
library(here)
library(worldfootballR)

# ---- Config ----
NEXT_MD    <- 108L
MD_OFFSET  <- 75L          # matchday_id = BL_Spieltag + MD_OFFSET
BL_SPIELTAG <- NEXT_MD - MD_OFFSET   # 108 - 75 = 33

# ---- 1. Load our player pool ----
# Use all known player-matchday rows to build the largest possible name key table.
players_long <- readRDS(here("data", "processed", "all_players.rds"))

player_pool <- players_long |>
  mutate(team_name = str_squish(team_name)) |>
  distinct(player_id, first_name, last_name, team_name, position)

message("Player pool: ", nrow(player_pool), " unique players")

# ---- 2. Fetch FotMob match IDs for the upcoming matchday ----
message("\nFetching Bundesliga match schedule from FotMob (league_id = 54)...")
bl_matches <- tryCatch(
  fotmob_get_league_matches(league_id = 54L),
  error = function(e) {
    stop("fotmob_get_league_matches() failed: ", conditionMessage(e),
         "\nCheck that worldfootballR is up to date: install.packages('worldfootballR')")
  }
)

message("Columns returned by fotmob_get_league_matches(): ", paste(names(bl_matches), collapse = ", "))
message("Total rows: ", nrow(bl_matches))

# Filter to upcoming matchday — FotMob uses 'round' for the matchday number.
# Adjust the filter if your version of worldfootballR uses a different column name.
round_col <- intersect(c("round", "round_id", "week"), names(bl_matches))[1]
if (is.na(round_col))
  stop("Cannot find a round/matchday column in fotmob_get_league_matches() output. ",
       "Columns available: ", paste(names(bl_matches), collapse = ", "))

message("Using '", round_col, "' to filter to Spieltag ", BL_SPIELTAG)

upcoming <- bl_matches |>
  filter(.data[[round_col]] == BL_SPIELTAG)

if (nrow(upcoming) == 0) {
  # Try numeric coercion in case round comes back as character
  upcoming <- bl_matches |>
    filter(as.integer(.data[[round_col]]) == BL_SPIELTAG)
}

if (nrow(upcoming) == 0)
  stop("No FotMob matches found for Spieltag ", BL_SPIELTAG,
       " — check the round_col filter and the fotmob_get_league_matches() output above.\n",
       "Available rounds: ", paste(sort(unique(bl_matches[[round_col]])), collapse = ", "))

# Grab the match ID column (may be 'id' or 'match_id')
id_col <- intersect(c("id", "match_id"), names(upcoming))[1]
match_ids <- unique(upcoming[[id_col]])
message("Found ", length(match_ids), " matches for Spieltag ", BL_SPIELTAG,
        " (match IDs: ", paste(match_ids, collapse = ", "), ")")

# ---- 3. Fetch confirmed lineups ----
message("\nFetching lineups from FotMob...")
lineups_raw <- tryCatch(
  fotmob_get_match_lineups(match_id = match_ids),
  error = function(e) {
    stop("fotmob_get_match_lineups() failed: ", conditionMessage(e))
  }
)

if (is.null(lineups_raw) || nrow(lineups_raw) == 0) {
  message("\nNo lineup data returned — lineups may not be available yet.")
  message("FotMob typically publishes lineups 60-75 minutes before kickoff.")
  message("Try again closer to kickoff.")
  quit(save = "no", status = 0)
}

message("Columns returned by fotmob_get_match_lineups(): ",
        paste(names(lineups_raw), collapse = ", "))
message("Total rows: ", nrow(lineups_raw))

# ---- 4. Extract confirmed starters ----
# Identify the 'starting XI' flag column. worldfootballR may use 'starting_eleven'
# or 'starter', and the player/team name columns may vary by version.
starter_col <- intersect(c("starting_eleven", "starter", "is_starter"), names(lineups_raw))[1]
pname_col   <- intersect(c("player_name", "name", "player_full_name"), names(lineups_raw))[1]
tname_col   <- intersect(c("team_name", "squad"), names(lineups_raw))[1]

if (is.na(starter_col))
  stop("Cannot find a starting XI flag column. Available: ", paste(names(lineups_raw), collapse = ", "))
if (is.na(pname_col))
  stop("Cannot find a player name column. Available: ", paste(names(lineups_raw), collapse = ", "))

message("Using starter_col='", starter_col, "' | pname_col='", pname_col,
        "' | tname_col='", if (is.na(tname_col)) "(none)" else tname_col, "'")

# Build a clean starters table
if (is.na(tname_col)) {
  starters_raw <- lineups_raw |>
    filter(.data[[starter_col]] == TRUE) |>
    transmute(
      fotmob_name = str_squish(.data[[pname_col]]),
      fotmob_team = NA_character_
    )
} else {
  starters_raw <- lineups_raw |>
    filter(.data[[starter_col]] == TRUE) |>
    transmute(
      fotmob_name = str_squish(.data[[pname_col]]),
      fotmob_team = str_squish(.data[[tname_col]])
    )
}

message("Confirmed starters scraped: ", nrow(starters_raw),
        " (expected ~", length(match_ids) * 22, " starters for ", length(match_ids), " games)")

# ---- 5. Team name mapping: FotMob → our API names ----
fotmob_team_lookup <- tribble(
  ~fotmob,                     ~api,
  "Bayern Munich",             "FC Bayern München",
  "Borussia Dortmund",         "Borussia Dortmund",
  "Bayer Leverkusen",          "Bayer 04 Leverkusen",
  "Stuttgart",                 "VfB Stuttgart",
  "Eintracht Frankfurt",       "Eintracht Frankfurt",
  "RB Leipzig",                "RB Leipzig",
  "TSG Hoffenheim",            "TSG Hoffenheim",
  "Hoffenheim",                "TSG Hoffenheim",
  "SC Freiburg",               "Sport-Club Freiburg",
  "Freiburg",                  "Sport-Club Freiburg",
  "VfL Wolfsburg",             "VfL Wolfsburg",
  "Wolfsburg",                 "VfL Wolfsburg",
  "B. Mönchengladbach",        "Borussia Mönchengladbach",
  "Borussia Mönchengladbach",  "Borussia Mönchengladbach",
  "1. FC Köln",                "1. FC Köln",
  "Köln",                      "1. FC Köln",
  "Hamburger SV",              "Hamburger SV",
  "HSV",                       "Hamburger SV",
  "1. FC Heidenheim",          "1. FC Heidenheim 1846",
  "Heidenheim",                "1. FC Heidenheim 1846",
  "Werder Bremen",             "SV Werder Bremen",
  "1. FSV Mainz 05",           "1. FSV Mainz 05",
  "Mainz",                     "1. FSV Mainz 05",
  "FC Augsburg",               "FC Augsburg",
  "Augsburg",                  "FC Augsburg",
  "1. FC Union Berlin",        "1. FC Union Berlin",
  "Union Berlin",              "1. FC Union Berlin",
  "FC St. Pauli",              "FC St. Pauli",
  "St. Pauli",                 "FC St. Pauli"
)

unmapped_teams <- setdiff(
  na.omit(unique(starters_raw$fotmob_team)),
  fotmob_team_lookup$fotmob
)
if (length(unmapped_teams) > 0)
  warning("FotMob team names not in fotmob_team_lookup — add entries:\n  ",
          paste(unmapped_teams, collapse = "\n  "))

# ---- 6. Name normalisation ----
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

# Build five name keys per player in our pool (matching strategy from 02_features.R)
api_keys <- bind_rows(
  player_pool |> mutate(name_key = norm(last_name)),
  player_pool |> mutate(name_key = norm(paste(first_name, last_name))),
  player_pool |> mutate(name_key = paste0(str_to_lower(str_sub(first_name, 1, 1)),
                                           ".", norm(last_name))),
  player_pool |> mutate(name_key = norm(word(last_name, -1))),
  player_pool |> mutate(name_key = paste0(norm(last_name), " ",
                                           str_to_lower(str_sub(first_name, 1, 1)), "."))
) |>
  filter(name_key != "") |>
  distinct(player_id, team_name, name_key)

# ---- 7. Match FotMob starters → player_id ----
fotmob_keys <- starters_raw |>
  left_join(fotmob_team_lookup, by = c("fotmob_team" = "fotmob")) |>
  mutate(
    api_team  = coalesce(api, fotmob_team),
    name_norm = norm(fotmob_name)
  )

# Step A: exact match on (name_key, team_name)
if (!is.na(tname_col)) {
  exact_matches <- fotmob_keys |>
    inner_join(api_keys,
               by = c("name_norm" = "name_key", "api_team" = "team_name")) |>
    distinct(fotmob_name, api_team, player_id)
} else {
  # No team column: match on name only (higher false-positive risk)
  exact_matches <- fotmob_keys |>
    inner_join(api_keys |> select(player_id, team_name, name_key),
               by = c("name_norm" = "name_key")) |>
    distinct(fotmob_name, api_team = team_name, player_id)
}

message("\nExact name matches: ", nrow(exact_matches), "/", nrow(starters_raw))

# Step B: Jaro-Winkler fuzzy fallback for remaining unmatched rows
unmatched_fotmob <- fotmob_keys |>
  anti_join(exact_matches, by = c("fotmob_name", "api_team"))

fuzzy_matches <- tibble(fotmob_name = character(), api_team = character(), player_id = integer())

if (nrow(unmatched_fotmob) > 0) {
  if (!requireNamespace("stringdist", quietly = TRUE)) {
    message("Install 'stringdist' for fuzzy name matching: install.packages('stringdist')")
  } else {
    api_last <- player_pool |>
      mutate(name_key = norm(last_name)) |>
      select(player_id, team_name, name_key)

    fuzzy_candidates <- if (!is.na(tname_col)) {
      unmatched_fotmob |>
        select(fotmob_name, api_team, name_norm) |>
        inner_join(api_last, by = c("api_team" = "team_name"),
                   relationship = "many-to-many")
    } else {
      unmatched_fotmob |>
        select(fotmob_name, api_team, name_norm) |>
        cross_join(api_last |> select(player_id, team_name, name_key)) |>
        rename(api_team = team_name)
    }

    fuzzy_hits <- fuzzy_candidates |>
      mutate(dist = stringdist::stringdist(name_norm, name_key, method = "jw")) |>
      group_by(api_team, name_norm) |>
      slice_min(dist, n = 1, with_ties = FALSE) |>
      ungroup() |>
      filter(dist < 0.18, nchar(name_norm) >= 3)

    if (nrow(fuzzy_hits) > 0) {
      message("Fuzzy matches (", nrow(fuzzy_hits), " additional):")
      fuzzy_hits |>
        select(api_team, fotmob_name, name_key, dist) |>
        arrange(dist) |>
        print(n = 40)

      fuzzy_matches <- fuzzy_hits |>
        distinct(fotmob_name, api_team, player_id)
    }
  }
}

all_matches <- bind_rows(exact_matches, fuzzy_matches) |>
  distinct(fotmob_name, api_team, player_id)

n_total   <- nrow(starters_raw)
n_matched <- nrow(all_matches)
pct_miss  <- round((n_total - n_matched) / n_total * 100, 1)
message("\nMatching summary: ", n_matched, "/", n_total, " starters matched (",
        pct_miss, "% unmatched)")

if (pct_miss > 20)
  warning("High unmatched rate (", pct_miss, "%). Check:\n",
          "  1. fotmob_team_lookup entries above\n",
          "  2. Column names from fotmob_get_match_lineups() output\n",
          "  3. New players not yet in all_players.rds")

unmatched_final <- fotmob_keys |>
  anti_join(all_matches, by = c("fotmob_name", "api_team"))
if (nrow(unmatched_final) > 0) {
  message("Unmatched starters (", nrow(unmatched_final), "):")
  print(unmatched_final |> select(fotmob_team, fotmob_name, api_team, name_norm))
}

# ---- 8. Save output ----
confirmed_starters <- all_matches |>
  mutate(matchday_id = NEXT_MD, confirmed_starter = TRUE) |>
  select(matchday_id, player_id, confirmed_starter)

out_path <- here("data", "processed", paste0("confirmed_starters_MD", NEXT_MD, ".rds"))
saveRDS(confirmed_starters, out_path)
message("\nSaved: ", out_path)
message("Confirmed starters: ", nrow(confirmed_starters),
        " | Unique teams with lineups: ",
        n_distinct(all_matches$api_team))

# Coverage check against player pool
pool_size <- n_distinct(player_pool$player_id)
pct_cov   <- round(nrow(confirmed_starters) / pool_size * 100, 1)
message("Coverage: ", nrow(confirmed_starters), "/", pool_size,
        " players in pool (", pct_cov, "% — expect ~", length(match_ids) * 11 ,
        " starters for ", length(match_ids), " games with lineups confirmed)")
