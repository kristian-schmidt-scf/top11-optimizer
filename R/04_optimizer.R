library(dplyr)
library(here)
library(ompr)
library(ompr.roi)
library(ROI.plugin.glpk)

# ---- Config ----
NEXT_MD <- 108L
# Weight on pred_pts_mean vs hsht_score in the HSHT objective.
# 1.0 = pure expected points, 0.0 = pure hot-take hunting.
ALPHA <- 0.7
# Captain pick-rate penalty: captain_score = pred_pts_mean * (1 - CAPTAIN_ALPHA * pick_rate).
# 1.0 = full penalty (deprioritise popular captains), 0.0 = legacy (pure pred_pts_mean).
CAPTAIN_ALPHA <- 1.0
# Number of posterior draws for the simulation optimizer.
# 200 is fast (~2–4 min); 500 gives more stable inclusion probabilities.
N_SIM <- 200L

# ---- 1. Load HSHT predictions ----
hsht_path <- here("data", "processed", paste0("hsht_MD", NEXT_MD, ".rds"))
d <- readRDS(hsht_path) |>
  arrange(player_id) |>
  filter(!is.na(pred_pts_mean), !is.na(hsht_score))

n       <- nrow(d)
team_of <- as.integer(factor(d$team_name))
n_teams <- max(team_of)
pos_G   <- which(d$position == "G")
pos_D   <- which(d$position == "D")
pos_M   <- which(d$position == "M")
pos_F   <- which(d$position == "F")

message("MD", NEXT_MD, " | Players: ", n, " | Teams: ", n_teams,
        " | G:", length(pos_G), " D:", length(pos_D),
        " M:", length(pos_M), " F:", length(pos_F))

# ---- 1b. Confirmed starters (optional — run 00c_fetch_lineups.R first) ----
# bench_mult = 0 for players whose team sheet is confirmed and they're not starting.
# bench_mult = 1 for confirmed starters and anyone whose team hasn't released lineups.
starters_path <- here("data", "processed", paste0("confirmed_starters_MD", NEXT_MD, ".rds"))
bench_mult    <- rep(1.0, n)

if (file.exists(starters_path)) {
  confirmed_df <- readRDS(starters_path)

  # Which teams have confirmed lineups (derived from starters file via player pool)
  teams_confirmed <- d |>
    filter(player_id %in% confirmed_df$player_id) |>
    distinct(team_name) |>
    pull(team_name)

  d <- d |>
    select(-any_of("confirmed_starter")) |>
    left_join(confirmed_df |> select(player_id, confirmed_starter), by = "player_id") |>
    mutate(
      confirmed_starter = case_when(
        !is.na(confirmed_starter)        ~ confirmed_starter,   # in starters file = TRUE
        team_name %in% teams_confirmed   ~ FALSE,               # team known, not listed = bench
        TRUE                             ~ NA                   # lineup not yet released
      )
    )

  bench_mult <- ifelse(!is.na(d$confirmed_starter) & !d$confirmed_starter, 0.0, 1.0)

  n_start  <- sum(!is.na(d$confirmed_starter) &  d$confirmed_starter)
  n_bench  <- sum(!is.na(d$confirmed_starter) & !d$confirmed_starter)
  n_unkn   <- sum(is.na(d$confirmed_starter))
  message("Lineup data loaded: ", n_start, " confirmed starters | ",
          n_bench, " benched | ", n_unkn, " unknown (", length(teams_confirmed),
          " teams confirmed)")
} else {
  d <- d |> mutate(confirmed_starter = NA_logical_)
  message("No confirmed starters file — run 00c_fetch_lineups.R to enable bench filtering.")
}

# ---- 2. ILP helpers ----

# Core solver: returns raw selection/captain index vectors.
# Used by both the named lineup wrapper and the simulation loop.
solve_lineup_idx <- function(obj_scores, captain_scores) {
  model <- MIPModel() |>
    add_variable(x[i],    i = 1:n, type = "binary") |>
    add_variable(capt[i], i = 1:n, type = "binary") |>
    set_objective(
      sum_expr(colwise(obj_scores[i])          * x[i],    i = 1:n) +
      sum_expr(colwise(0.5 * captain_scores[i]) * capt[i], i = 1:n),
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

  sol <- solve_model(model, with_ROI(solver = "glpk", verbose = FALSE))
  if (sol$status != "optimal" && sol$status != "success")
    stop("Solver returned '", sol$status, "'")

  sel_idx  <- get_solution(sol, x[i])    |> filter(value > 0.5) |> pull(i)
  capt_idx <- get_solution(sol, capt[i]) |> filter(value > 0.5) |> pull(i)
  list(sel = sel_idx, capt = capt_idx[1])
}

# Wrapper: calls solve_lineup_idx and returns a formatted player dataframe.
solve_lineup <- function(obj_scores, captain_scores, label) {
  result  <- solve_lineup_idx(obj_scores, captain_scores)
  d[result$sel, ] |>
    mutate(
      captain = result$sel %in% result$capt,
      lineup  = label
    ) |>
    arrange(match(position, c("G", "D", "M", "F")), desc(pred_pts_mean))
}

# ---- 3. Run both optimizations ----
pts       <- d$pred_pts_mean * bench_mult
composite <- (ALPHA * d$pred_pts_mean + (1 - ALPHA) * d$hsht_score) * bench_mult

# Captain score penalises popular players: even if pred_pts is high, captaining
# a player the whole field will also captain offers no relative advantage.
captain_pts <- pmax(d$pred_pts_mean * (1 - CAPTAIN_ALPHA * d$pred_pick_rate / 100), 0) * bench_mult

message("\nSolving baseline lineup (objective: pred_pts_mean)...")
baseline <- solve_lineup(pts, captain_pts, "baseline")

message("Solving HSHT lineup (objective: ", ALPHA, "*pts + ", round(1 - ALPHA, 1), "*hsht)...")
hsht_lineup <- solve_lineup(composite, captain_pts, "hsht")

# ---- 4. Simulation optimizer ----
# Load posterior draw matrices saved by 03_model_pickrate.R and 03_model_points.R.
# Each is list(player_ids, draws) where draws is [n_draws × n_players].
sim_pr_path  <- here("data", "processed", paste0("epred_pr_MD",  NEXT_MD, ".rds"))
sim_pts_path <- here("data", "processed", paste0("epred_pts_MD", NEXT_MD, ".rds"))

if (file.exists(sim_pr_path) && file.exists(sim_pts_path)) {
  message("\nLoading posterior draw matrices...")
  epred_pr  <- readRDS(sim_pr_path)
  epred_pts <- readRDS(sim_pts_path)

  # Map each player in d to its column index in the draw matrices.
  # Players missing from a matrix (shouldn't happen, but just in case) get NA.
  pr_col  <- match(d$player_id, epred_pr$player_ids)
  pts_col <- match(d$player_id, epred_pts$player_ids)

  n_draws <- min(nrow(epred_pr$draws), nrow(epred_pts$draws))
  set.seed(42)
  sim_draw_idx <- sample(seq_len(n_draws), min(N_SIM, n_draws))

  inclusion_counts <- integer(n)
  captain_counts   <- integer(n)
  n_ok <- 0L

  message("Running ", length(sim_draw_idx), " simulation draws (this takes a few minutes)...")
  for (k in seq_along(sim_draw_idx)) {
    if (k %% 50 == 0) message("  ", k, "/", length(sim_draw_idx), " draws complete")

    dk    <- sim_draw_idx[k]
    pts_k <- epred_pts$draws[dk, pts_col]
    pr_k  <- epred_pr$draws[dk,  pr_col]   # [0, 1] scale (beta regression mu)

    # Neutral fallback for any player not in a model's newdata
    pts_k[is.na(pts_k)] <- 0
    pr_k[is.na(pr_k)]   <- 0.10

    # Apply confirmed bench penalty to each draw
    pts_k   <- pts_k * bench_mult

    p_ht_k  <- as.numeric(pr_k <= 0.03)
    hsht_k  <- pts_k * p_ht_k * 1.5
    obj_k   <- ALPHA * pts_k + (1 - ALPHA) * hsht_k
    capt_k  <- pmax(pts_k * (1 - CAPTAIN_ALPHA * pr_k), 0)

    tryCatch({
      sol <- solve_lineup_idx(obj_k, capt_k)
      inclusion_counts[sol$sel]  <- inclusion_counts[sol$sel]  + 1L
      captain_counts[sol$capt]   <- captain_counts[sol$capt]   + 1L
      n_ok <- n_ok + 1L
    }, error = function(e) NULL)
  }

  message("  Completed ", n_ok, "/", length(sim_draw_idx), " draws successfully")

  inclusion_prob <- round(inclusion_counts / max(n_ok, 1), 4)
  captain_prob   <- round(captain_counts   / max(n_ok, 1), 4)

  # Attach to player pool so they flow into hsht.rds and output CSV
  d <- d |> mutate(inclusion_prob = inclusion_prob, captain_prob = captain_prob)

  # Consensus lineup: ILP on inclusion_prob (selection) + captain_prob (armband)
  message("Solving simulation consensus lineup...")
  sim_lineup <- solve_lineup(inclusion_prob, captain_prob, "sim")

} else {
  message("\nPosterior draw files not found — re-run 03_model_pickrate.R and ",
          "03_model_points.R to generate epred matrices, then re-run this script.")
  sim_lineup <- NULL
  d <- d |> mutate(inclusion_prob = NA_real_, captain_prob = NA_real_)
}

# ---- 5. Pretty-print helper ----
print_lineup <- function(lp, title) {
  capt_row   <- lp[lp$captain, ]
  pos_counts <- table(lp$position)
  formation  <- paste(pos_counts[c("D","M","F")], collapse = "-")
  total_pred <- sum(lp$pred_pts_mean) + 0.5 * capt_row$pred_pts_mean

  cat("\n", strrep("=", 70), "\n", sep = "")
  cat(" ", title, "\n")
  cat(" Formation: ", formation,
      " | Pred total (w/ captain): ", round(total_pred, 1), " pts\n", sep = "")
  cat(strrep("=", 70), "\n", sep = "")

  lp |>
    mutate(
      flag  = paste0(if_else(captain, "[C]", "   "),
                     if_else(p_hot_take >= 0.5, "[HT]", "    ")),
      name  = paste(first_name, last_name),
      ppred = round(pred_pts_mean, 1),
      ppr   = paste0(round(pred_pick_rate, 1), "%"),
      pht   = paste0(round(p_hot_take * 100, 0), "%"),
      hsht  = round(hsht_score, 1)
    ) |>
    select(flag, Pos = position, Name = name, Club = team_name,
           `E[pts]` = ppred, `pick%` = ppr, `P(HT)` = pht, `HSHT` = hsht) |>
    print(n = 11, right = FALSE)
}

print_lineup(baseline,    paste("BASELINE — Spieltag", NEXT_MD))
print_lineup(hsht_lineup, paste("HSHT     — Spieltag", NEXT_MD, "(alpha =", ALPHA, ")"))
if (!is.null(sim_lineup))
  print_lineup(sim_lineup,  paste("SIM      — Spieltag", NEXT_MD, "(N =", N_SIM, "draws)"))

# ---- 5. Overlap summary ----
baseline_ids    <- baseline$player_id
hsht_ids        <- hsht_lineup$player_id
shared          <- intersect(baseline_ids, hsht_ids)
baseline_only   <- setdiff(baseline_ids, hsht_ids)
hsht_only       <- setdiff(hsht_ids, baseline_ids)

cat("\n--- Lineup diff ---\n")
cat("Shared:       ", length(shared), "players\n")
if (length(baseline_only) > 0) {
  out_names <- d |> filter(player_id %in% baseline_only) |>
    mutate(name = paste(first_name, last_name)) |> pull(name)
  cat("Baseline only:", paste(out_names, collapse = ", "), "\n")
}
if (length(hsht_only) > 0) {
  in_names <- d |> filter(player_id %in% hsht_only) |>
    mutate(name = paste(first_name, last_name)) |> pull(name)
  cat("HSHT only:    ", paste(in_names, collapse = ", "), "\n")
}

capt_base <- baseline    |> filter(captain) |> mutate(n = paste(first_name, last_name)) |> pull(n)
capt_hsht <- hsht_lineup |> filter(captain) |> mutate(n = paste(first_name, last_name)) |> pull(n)
cat("Captain (baseline):", capt_base, "\n")
cat("Captain (HSHT):    ", capt_hsht, "\n")

# ---- 8. Save output ----
dir.create(here("output"), showWarnings = FALSE, recursive = TRUE)

lineups_to_save <- list(baseline, hsht_lineup)
if (!is.null(sim_lineup)) lineups_to_save <- c(lineups_to_save, list(sim_lineup))

out <- bind_rows(lineups_to_save) |>
  select(lineup, captain, player_id, position, first_name, last_name, team_name,
         pred_pts_mean, pred_pts_lo80, pred_pts_hi80,
         pred_pick_rate, p_hot_take, hsht_score, captain_value, market_edge,
         matchday_id)

out_path <- here("output", paste0("lineup_MD", NEXT_MD, ".csv"))
write.csv(out, out_path, row.names = FALSE)
message("\nSaved: ", out_path)

# Re-save hsht with inclusion_prob and captain_prob appended
saveRDS(d, hsht_path)
message("Updated hsht file with inclusion_prob + captain_prob")
