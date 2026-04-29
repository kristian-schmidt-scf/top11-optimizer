library(pdftools)
library(dplyr)
library(stringr)
library(purrr)
library(here)

# Spieltag 01 → matchday_id 93, ..., Spieltag 14 → matchday_id 106
spieltag_to_matchday <- function(n) 92L + as.integer(n)

# Team names as they appear in the PDFs — multi-word names listed first
# so regex alternation matches them before any prefix could match
TEAMS <- c(
  "Union Berlin", "St\\. Pauli",
  "Bayern", "Dortmund", "Leverkusen", "Stuttgart", "Frankfurt",
  "Leipzig", "Hoffenheim", "Freiburg", "Wolfsburg", "Gladbach",
  "Köln", "HSV", "Heidenheim", "Bremen", "Mainz", "Augsburg"
)
team_re <- paste(TEAMS, collapse = "|")

# Row pattern: <team> <player (lazy)> <G|D|M|F> <ja|nein> <pick_rate_gesamt%>
# The lazy (.+?) correctly handles multi-word player names because the position
# character must be followed by \s+(ja|nein) — this disambiguates against
# uppercase letters that might appear inside player names.
ROW_RE <- paste0(
  "^(", team_re, ")\\s+",
  "(.+?)\\s+",
  "(G|D|M|F)\\s+",
  "(ja|nein)\\s+",
  "(?:\\d+\\s+)?",           # optional minutes column (added in Spieltag 12+)
  "([0-9]+[.,][0-9]+%)"      # pick rate: dot or comma decimal (format varies by version)
)

parse_pdf <- function(path) {
  spieltag   <- as.integer(str_extract(basename(path), "(?<=Spieltag)\\d+"))
  matchday_id <- spieltag_to_matchday(spieltag)

  lines <- pdf_text(path) |>
    map(~ str_split(.x, "\n")[[1]]) |>
    unlist() |>
    str_squish() |>
    keep(~ nchar(.x) > 0)

  result <- map_dfr(lines, function(line) {
    m <- str_match(line, ROW_RE)
    if (is.na(m[1, 1])) return(NULL)
    tibble(
      spieltag_number = spieltag,
      matchday_id     = matchday_id,
      team_name       = m[1, 2],
      player_name     = m[1, 3],
      position        = m[1, 4],
      started         = m[1, 5] == "ja",
      pick_rate       = as.numeric(str_replace(str_remove(m[1, 6], "%"), ",", "."))
    )
  })

  if (nrow(result) == 0) {
    message("  *** 0 rows parsed from Spieltag ", spieltag, " — sample lines:")
    team_lines <- keep(lines, ~ str_detect(.x, paste0("^(", team_re, ")\\s+")))
    if (length(team_lines) == 0) {
      message("    (no lines starting with a team name found)")
      message("    First 5 non-empty lines:")
      walk(head(lines, 5), ~ message("    | ", .x))
    } else {
      walk(head(team_lines, 5), ~ message("    | ", .x))
    }
  }

  result
}

pdf_files <- list.files(here("data", "raw"), pattern = "^Top11.*\\.pdf$", full.names = TRUE)
message("Found ", length(pdf_files), " PDF files")

pick_rates <- map_dfr(pdf_files, ~ {
  message("  Parsing: ", basename(.x))
  parse_pdf(.x)
}) |>
  arrange(matchday_id, team_name, player_name)

out <- here("data", "processed", "pick_rates.rds")
saveRDS(pick_rates, out)
message("\nSaved: ", out)
message("Rows: ",       nrow(pick_rates),
        " | Matchdays: ", n_distinct(pick_rates$matchday_id),
        " | Unique player names: ", n_distinct(pick_rates$player_name))

# Sanity check: flag any matchday with suspiciously few rows
low_counts <- pick_rates |>
  count(matchday_id, spieltag_number) |>
  filter(n < 100)
if (nrow(low_counts) > 0) {
  message("WARNING — low row count for:")
  print(low_counts)
} else {
  message("Row counts look OK")
}
