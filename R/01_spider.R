library(curl)
library(jsonlite)
library(purrr)
library(dplyr)

`%||%` <- function(a, b) if (!is.null(a)) a else b

# ---- Auth (sourced from untracked file) ----
# Copy R/auth.R.example -> R/auth.R and fill in your session credentials.
auth_file <- here::here("R", "auth.R")
if (!file.exists(auth_file)) stop("R/auth.R not found — copy auth.R.example and add credentials.")
source(auth_file)

BASE           <- "https://api.manager-united.de/api/v1"
CHECKPOINT_DIR <- here::here("data", "raw", "checkpoints")
dir.create(CHECKPOINT_DIR, recursive = TRUE, showWarnings = FALSE)

# ---- Persistent curl handle ----
# COOKIE_HEADER is a raw cookie string from auth.R — no encoding occurs here,
# so Base64 values with %3D stay intact (httr's set_cookies() would double-encode them).
# XSRF-TOKEN rotates on every response; set_headers()/sync_xsrf() keep it current.
h <- new_handle()
handle_setopt(h,
  cookie    = COOKIE_HEADER,
  useragent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"
)

# handle_setheaders() replaces ALL headers on each call, so sync_xsrf() must
# always pass the full set — not just x-xsrf-token — or the others are dropped.
HEADERS_BASE <- c(
  "accept"           = "application/json",
  "origin"           = "https://game.manager-united.de",
  "referer"          = "https://game.manager-united.de/",
  "x-requested-with" = "XMLHttpRequest"
)

set_headers <- function(xsrf) {
  do.call(handle_setheaders, c(list(h), as.list(HEADERS_BASE), list("x-xsrf-token" = xsrf)))
}

set_headers(XSRF_TOKEN)

sync_xsrf <- function() {
  jar  <- handle_cookies(h)
  xsrf <- jar$value[jar$name == "XSRF-TOKEN"]
  if (length(xsrf) == 1 && nchar(xsrf) > 0)
    set_headers(xsrf)
}

build_url <- function(url, query) {
  if (is.null(query) || length(query) == 0) return(url)
  qs <- paste(names(query), vapply(query, as.character, character(1)),
              sep = "=", collapse = "&")
  paste0(url, "?", qs)
}

# ---- HTTP helper ----
api_get <- function(url, query = NULL) {
  full_url <- build_url(url, query)
  resp <- tryCatch(
    curl_fetch_memory(full_url, handle = h),
    error = function(e) { message("  CURL ERROR: ", conditionMessage(e)); NULL }
  )
  if (is.null(resp)) return(NULL)
  sync_xsrf()

  hdr     <- rawToChar(resp$headers)
  is_json <- grepl("application/json", hdr, ignore.case = TRUE)

  if (resp$status_code == 200 && is_json) {
    fromJSON(rawToChar(resp$content), simplifyVector = FALSE)
  } else if (resp$status_code == 200) {
    message("AUTH EXPIRED (HTML returned with 200) — stopping. Refresh cookies and re-run.")
    "AUTH_EXPIRED"
  } else if (resp$status_code == 404) {
    NULL  # no stats for this player/matchday — skip silently
  } else {
    message("  FAILED ", resp$status_code, " : ", full_url)
    NULL
  }
}

# ---- Seasons to scrape ----
# Season 9 = BL 2025/26 Rückrunde (MDs 93–107).
# Set to NULL to auto-probe IDs 1–20 and discover valid seasons.
SEASONS <- c(9L)

# ---- Step 1: fetch matchday IDs ----
if (is.null(SEASONS)) {
  message("SEASONS not set — probing IDs 1–20 to discover valid seasons...")
  SEASONS <- keep(1:20, function(s) {
    raw <- api_get(paste0(BASE, "/seasons/", s, "/matchdays"))
    if (identical(raw, "AUTH_EXPIRED") || is.null(raw) ||
        is.null(raw$matchdays) || length(raw$matchdays) == 0) return(FALSE)
    message("  Season ", s, " found: ", length(raw$matchdays), " matchdays")
    TRUE
  })
  message("Valid seasons: ", paste(SEASONS, collapse = ", "),
          " — set SEASONS explicitly next run to skip probing.")
}

matchday_ids <- unlist(map(SEASONS, function(s) {
  raw <- api_get(paste0(BASE, "/seasons/", s, "/matchdays"))
  if (identical(raw, "AUTH_EXPIRED") || is.null(raw)) {
    message("Could not fetch matchdays for season ", s, " — skipping.")
    return(integer(0))
  }
  ids <- map_int(raw$matchdays, ~ .x$id)
  message("Season ", s, ": ", length(ids), " matchdays (IDs ",
          min(ids), "–", max(ids), ")")
  ids
}))
matchday_ids <- sort(unique(matchday_ids))
message("Total matchdays across seasons: ", length(matchday_ids))

if (length(matchday_ids) == 0)
  stop("No matchdays fetched — refresh cookies first.")

# ---- Step 2: skip already-checkpointed matchdays ----
completed <- list.files(CHECKPOINT_DIR, pattern = "^md_\\d+\\.rds$") |>
  sub("md_(\\d+)\\.rds", "\\1", x = _) |>
  as.integer()

remaining <- sort(setdiff(matchday_ids, completed))
message("Already completed: ", length(completed), " | Remaining: ", length(remaining))

# ---- Step 3: scrape remaining matchdays ----
for (md_id in remaining) {
  message("\n=== Matchday ", md_id, " ===")
  md_stats    <- list()
  auth_failed <- FALSE

  matchups <- api_get(paste0(BASE, "/matchups"), query = list(matchday_id = md_id))
  if (identical(matchups, "AUTH_EXPIRED")) break
  if (is.null(matchups)) next

  for (game in matchups$games) {
    if (auth_failed) break
    game_id <- game$game_id
    teams <- list(
      list(team_id = game$home_team$id, team_name = trimws(game$home_team$name)),
      list(team_id = game$away_team$id, team_name = trimws(game$away_team$name))
    )

    for (team in teams) {
      if (auth_failed) break

      lineup <- api_get(
        paste0(BASE, "/matchups/team-lineup"),
        query = list(team_id = team$team_id, game_id = game_id)
      )
      if (identical(lineup, "AUTH_EXPIRED")) { auth_failed <- TRUE; break }
      if (is.null(lineup)) next

      for (p in lineup$players) {
        stats <- api_get(
          paste0(BASE, "/players/profile/matchday"),
          query = list(player_id = p$player_id, matchday_id = md_id)
        )
        if (identical(stats, "AUTH_EXPIRED")) { auth_failed <- TRUE; break }
        if (is.null(stats)) next

        breakdown  <- stats$breakdown
        types_seen <- map_chr(breakdown, ~ .x$type %||% "NA")

        if ("metric" %in% types_seen) {
          # Full metric breakdown (Season 9+): one row per stat
          metrics <- keep(breakdown, ~ .x$type == "metric")
          total   <- keep(breakdown, ~ .x$type == "totalpoints")
          rows <- map_dfr(metrics, ~ tibble(
            matchday_id   = md_id,
            game_id       = game_id,
            player_id     = stats$player$id,
            first_name    = stats$player$first_name,
            last_name     = stats$player$last_name,
            position      = stats$player$position,
            team_id       = team$team_id,
            team_name     = team$team_name,
            is_substitute = p$is_substitute,
            metric_id     = .x$rating_metric_id,
            metric_label  = .x$label,
            value         = .x$value,
            pp            = .x$pp,
            points        = .x$points,
            total_points  = if (length(total) > 0) total[[1]]$value else NA_real_
          ))
        } else {
          # Multiplier-only summary (Season 7): back-calculate raw_points
          # by dividing out any applied multipliers (e.g. hot-take ×1.5).
          # Saves one synthetic row per player; raw_points = sum(points)
          # in 02_features.R will still work correctly.
          total_item  <- keep(breakdown, ~ .x$type == "totalpoints")
          total_pts   <- if (length(total_item) > 0) total_item[[1]]$value else NA_real_
          applied     <- keep(breakdown, ~ .x$type == "multiplier" && isTRUE(.x$applied))
          divisor     <- if (length(applied) > 0) prod(map_dbl(applied, ~ .x$multiplier)) else 1.0
          rows <- tibble(
            matchday_id   = md_id,
            game_id       = game_id,
            player_id     = stats$player$id,
            first_name    = stats$player$first_name,
            last_name     = stats$player$last_name,
            position      = stats$player$position,
            team_id       = team$team_id,
            team_name     = team$team_name,
            is_substitute = p$is_substitute,
            metric_id     = NA_integer_,
            metric_label  = NA_character_,
            value         = NA_real_,
            pp            = NA_real_,
            points        = if (!is.na(total_pts)) total_pts / divisor else NA_real_,
            total_points  = total_pts
          )
        }

        md_stats <- c(md_stats, list(rows))
        Sys.sleep(0.3)
      }
      message("  Game ", game_id, " | ", team$team_name, ": ", length(lineup$players), " players")
    }
  }

  if (length(md_stats) > 0) {
    saveRDS(
      bind_rows(md_stats),
      file.path(CHECKPOINT_DIR, paste0("md_", md_id, ".rds"))
    )
    message("  Checkpoint saved: md_", md_id, ".rds")
  }

  if (auth_failed) {
    message("AUTH EXPIRED — stopping. Refresh cookies and re-run.")
    break
  }
}

# ---- Step 4: combine checkpoints ----
checkpoint_files <- list.files(CHECKPOINT_DIR, pattern = "^md_\\d+\\.rds$", full.names = TRUE)

if (length(checkpoint_files) > 0) {
  df <- map(checkpoint_files, readRDS) |> bind_rows()
  out_rds <- here::here("data", "processed", "all_players.rds")
  out_csv <- here::here("data", "processed", "all_players.csv")
  saveRDS(df, out_rds)
  write.csv(df, out_csv, row.names = FALSE)
  message("\nDone. Rows: ", nrow(df),
          " | Players: ", n_distinct(df$player_id),
          " | Matchdays: ", n_distinct(df$matchday_id))
} else {
  message("No checkpoints found — nothing to combine.")
}

# ---- Step 5: fetch per-matchday pick rates ----
# One API call per player returns their full pick rate history for the season.
# Checkpoints per player so re-runs skip already-fetched players.
#
# NOTE: Verify response structure on first run — see parse_pickrate_response() below.
# Expected: list with $pickrates, each element having $matchday_id and $pick_rate.
# Adjust the parser if the actual structure differs.

PICKRATE_DIR <- here::here("data", "raw", "checkpoints")  # reuse same dir, different prefix

parse_pickrate_response <- function(resp, player_id) {
  # Handles the most likely response shapes. Add a message() + return(NULL) if
  # neither branch matches so you can inspect the raw structure on first run.
  entries <- resp$pickrates %||% resp$data %||% resp

  if (!is.list(entries) || length(entries) == 0) return(NULL)

  map_dfr(entries, function(e) {
    tibble(
      player_id   = player_id,
      matchday_id = e$matchday_id %||% e$matchdayId %||% NA_integer_,
      pick_rate   = e$pick_rate   %||% e$pickRate   %||% e$rate %||% NA_real_
    )
  }) |>
    filter(!is.na(matchday_id), !is.na(pick_rate))
}

all_players_rds <- here::here("data", "processed", "all_players.rds")
if (!file.exists(all_players_rds)) {
  message("Step 5 skipped — all_players.rds not found. Run Steps 1–4 first.")
} else {
  player_ids <- readRDS(all_players_rds) |> distinct(player_id) |> pull(player_id)

  fetched_players <- list.files(PICKRATE_DIR, pattern = "^pr_\\d+\\.rds$") |>
    sub("pr_(\\d+)\\.rds", "\\1", x = _) |>
    as.integer()

  remaining_players <- setdiff(player_ids, fetched_players)
  message("\nStep 5 — Pick rates | Already fetched: ", length(fetched_players),
          " | Remaining: ", length(remaining_players))

  pr_auth_failed <- FALSE
  for (pid in remaining_players) {
    if (pr_auth_failed) break

    resp <- api_get(paste0(BASE, "/players/profile/pickrate"),
                    query = list(player_id = pid, season_id = 8))

    if (identical(resp, "AUTH_EXPIRED")) {
      pr_auth_failed <- TRUE
      message("AUTH EXPIRED during pick rate fetch — refresh cookies and re-run.")
      break
    }
    if (is.null(resp)) next

    rows <- parse_pickrate_response(resp, pid)
    if (!is.null(rows) && nrow(rows) > 0) {
      saveRDS(rows, file.path(PICKRATE_DIR, paste0("pr_", pid, ".rds")))
    }

    Sys.sleep(0.2)
  }

  # Combine pick rate checkpoints
  pr_files <- list.files(PICKRATE_DIR, pattern = "^pr_\\d+\\.rds$", full.names = TRUE)
  if (length(pr_files) > 0) {
    pick_rates <- map(pr_files, readRDS) |> bind_rows()
    saveRDS(pick_rates, here::here("data", "processed", "pick_rates.rds"))
    message("Pick rates saved. Rows: ", nrow(pick_rates),
            " | Players: ", n_distinct(pick_rates$player_id),
            " | Matchdays: ", n_distinct(pick_rates$matchday_id))
  } else {
    message("No pick rate checkpoints found.")
  }
}
