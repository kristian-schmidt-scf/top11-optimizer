library(dplyr)
library(here)
library(ompr)
library(ompr.roi)
library(ROI.plugin.glpk)

# ---- 1. Find past matchdays with lineup files ----
lineup_files <- list.files(here("output"), pattern = "^lineup_MD\\d+\\.csv$")
if (length(lineup_files) == 0) stop("No lineup CSV files found in output/")

past_mds <- sort(as.integer(sub("lineup_MD(\\d+)\\.csv", "\\1", lineup_files)))

features <- readRDS(here("data", "processed", "features.rds"))
played_mds <- features |>
  filter(!is.na(raw_points)) |>
  pull(matchday_id) |>
  unique()

mds_to_analyze <- intersect(past_mds, played_mds)

if (length(mds_to_analyze) == 0)
  stop("No completed matchdays with saved lineups. Run the spider for past MDs first.")

message("Analyzing regret for MD(s): ", paste(mds_to_analyze, collapse = ", "))

# ---- 2. Ex-post ILP: same formation constraints as 04_optimizer.R ----
solve_expost <- function(pool, eff_pts) {
  n       <- nrow(pool)
  team_of <- as.integer(factor(pool$team_name))
  n_teams <- max(team_of)
  pos_G   <- which(pool$position == "G")
  pos_D   <- which(pool$position == "D")
  pos_M   <- which(pool$position == "M")
  pos_F   <- which(pool$position == "F")

  model <- MIPModel() |>
    add_variable(x[i],    i = 1:n, type = "binary") |>
    add_variable(capt[i], i = 1:n, type = "binary") |>
    set_objective(
      sum_expr(colwise(eff_pts[i])       * x[i],    i = 1:n) +
      sum_expr(colwise(0.5 * eff_pts[i]) * capt[i], i = 1:n),
      "max"
    ) |>
    add_constraint(sum_expr(x[i],    i = 1:n) == 11L) |>
    add_constraint(sum_expr(capt[i], i = 1:n) == 1L)  |>
    add_constraint(capt[i] <= x[i], i = 1:n) |>
    add_constraint(sum_expr(x[i], i = pos_G) == 1L) |>
    add_constraint(sum_expr(x[i], i = pos_D) >= 3L) |>
    add_constraint(sum_expr(x[i], i = pos_D) <= 5L) |>
    add_constraint(sum_expr(x[i], i = pos_M) >= 3L) |>
    add_constraint(sum_expr(x[i], i = pos_M) <= 6L) |>
    add_constraint(sum_expr(x[i], i = pos_F) >= 1L) |>
    add_constraint(sum_expr(x[i], i = pos_F) <= 3L)

  for (t in seq_len(n_teams)) {
    idx   <- which(team_of == t)
    model <- add_constraint(model, sum_expr(x[i], i = idx) <= 1L)
  }

  sol      <- solve_model(model, with_ROI(solver = "glpk", verbose = FALSE))
  sel_idx  <- get_solution(sol, x[i])    |> filter(value > 0.5) |> pull(i)
  capt_idx <- get_solution(sol, capt[i]) |> filter(value > 0.5) |> pull(i)
  list(sel = sel_idx, capt = capt_idx[1])
}

# Score a lineup: sum of effective pts + 0.5 × captain's eff_pts.
# eff_pts already includes the hot-take ×1.5 multiplier where applicable.
score_lineup <- function(player_ids, captain_id, pts_lookup) {
  sel_pts  <- pts_lookup$eff_pts[pts_lookup$player_id %in% player_ids]
  capt_pts <- pts_lookup$eff_pts[pts_lookup$player_id == captain_id]
  sum(sel_pts, na.rm = TRUE) + 0.5 * coalesce(capt_pts[1], 0)
}

# ---- 3. Analyze each matchday ----
regret_list <- lapply(mds_to_analyze, function(md) {
  message("\n--- MD", md, " ---")

  # Load lineup CSV
  lineup_csv <- read.csv(here("output", paste0("lineup_MD", md, ".csv")),
                          stringsAsFactors = FALSE)

  # Load HSHT predictions (full player pool with pred_pts_mean etc.)
  hsht_path <- here("data", "processed", paste0("hsht_MD", md, ".rds"))
  if (!file.exists(hsht_path)) { message("  No HSHT file — skipping"); return(NULL) }
  hsht <- readRDS(hsht_path)

  # Actuals for this MD (left_join so non-appeared players get actual_pts = 0)
  actuals <- features |>
    filter(matchday_id == md) |>
    select(player_id, actual_pts = raw_points, actual_pick_rate = pick_rate) |>
    distinct(player_id, .keep_all = TRUE)

  if (nrow(actuals) == 0) { message("  No actuals — skipping"); return(NULL) }

  # Build player pool: all HSHT candidates with actual pts (0 if didn't appear)
  pool <- hsht |>
    left_join(actuals, by = "player_id") |>
    mutate(
      actual_pts       = coalesce(actual_pts, 0),
      eff_pts          = actual_pts *
                         if_else(!is.na(actual_pick_rate) & actual_pick_rate <= 3, 1.5, 1.0)
    ) |>
    arrange(player_id)

  # Identify model baseline player_ids
  # New lineup files have player_id; fall back to name-match for older files.
  baseline_csv <- lineup_csv |> filter(lineup == "baseline")

  if ("player_id" %in% names(baseline_csv)) {
    baseline_ids <- baseline_csv$player_id
    captain_id   <- baseline_csv$player_id[as.logical(baseline_csv$captain)][1]
  } else {
    pool_nm <- pool |> mutate(name_key = paste(first_name, last_name))
    bl_nm   <- baseline_csv |> mutate(name_key = paste(trimws(first_name), trimws(last_name)))
    baseline_ids <- pool_nm$player_id[pool_nm$name_key %in% bl_nm$name_key]
    capt_name    <- bl_nm$name_key[as.logical(bl_nm$captain)][1]
    captain_id   <- pool_nm$player_id[pool_nm$name_key == capt_name][1]
  }

  if (length(baseline_ids) < 11) {
    message("  Matched only ", length(baseline_ids), "/11 baseline players — skipping")
    return(NULL)
  }

  # Score model lineup with actual points
  pts_lookup   <- pool |> select(player_id, eff_pts)
  model_score  <- score_lineup(baseline_ids, captain_id, pts_lookup)

  # Ex-post optimal
  message("  Running ex-post ILP...")
  opt <- tryCatch(
    solve_expost(pool, pool$eff_pts),
    error = function(e) { message("  ILP error: ", e$message); NULL }
  )
  if (is.null(opt)) return(NULL)

  opt_ids       <- pool$player_id[opt$sel]
  opt_captain   <- pool$player_id[opt$capt]
  optimal_score <- score_lineup(opt_ids, opt_captain, pts_lookup)

  message("  Model: ", round(model_score, 1), " pts | Optimal: ", round(optimal_score, 1),
          " pts | Regret: ", round(optimal_score - model_score, 1), " pts")

  # Per-player detail: model lineup + optimal-only players
  model_players <- pool |>
    filter(player_id %in% baseline_ids) |>
    mutate(
      is_model_captain   = player_id == captain_id,
      in_model           = TRUE,
      in_optimal         = player_id %in% opt_ids,
      is_optimal_captain = player_id == opt_captain
    )

  opt_only <- pool |>
    filter(player_id %in% opt_ids, !player_id %in% baseline_ids) |>
    mutate(
      is_model_captain   = FALSE,
      in_model           = FALSE,
      in_optimal         = TRUE,
      is_optimal_captain = player_id == opt_captain
    )

  player_detail <- bind_rows(model_players, opt_only) |>
    select(player_id, first_name, last_name, position, team_name,
           pred_pts_mean, actual_pts, actual_pick_rate, eff_pts,
           in_model, in_optimal, is_model_captain, is_optimal_captain) |>
    mutate(matchday_id = md) |>
    arrange(desc(eff_pts))

  list(
    summary = tibble(
      matchday_id   = md,
      model_score   = round(model_score,   1),
      optimal_score = round(optimal_score, 1),
      regret        = round(optimal_score - model_score, 1),
      n_shared      = length(intersect(baseline_ids, opt_ids)),
      model_ht      = sum(
        pool$actual_pick_rate[pool$player_id %in% baseline_ids] <= 3,
        na.rm = TRUE
      ),
      optimal_ht    = sum(
        pool$actual_pick_rate[pool$player_id %in% opt_ids] <= 3,
        na.rm = TRUE
      )
    ),
    players = player_detail
  )
})

# ---- 4. Bind and save ----
regret_list <- Filter(Negate(is.null), regret_list)
if (length(regret_list) == 0) stop("No regret data computed.")

regret_history <- list(
  summary = bind_rows(lapply(regret_list, `[[`, "summary")),
  players = bind_rows(lapply(regret_list, `[[`, "players"))
)

out_path <- here("data", "processed", "regret_history.rds")
saveRDS(regret_history, out_path)
message("\nSaved: ", out_path)

# ---- 5. Print summary ----
cat("\n=== REGRET SUMMARY ===\n")
print(regret_history$summary, n = 30)

cat("\n=== PLAYERS IN OPTIMAL BUT NOT IN MODEL LINEUP ===\n")
regret_history$players |>
  filter(!in_model) |>
  select(matchday_id, first_name, last_name, position, team_name,
         pred_pts_mean, actual_pts, actual_pick_rate, eff_pts,
         is_optimal_captain) |>
  arrange(matchday_id, desc(eff_pts)) |>
  print(n = 30)
