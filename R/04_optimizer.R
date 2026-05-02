library(dplyr)
library(here)
library(ompr)
library(ompr.roi)
library(ROI.plugin.glpk)

# ---- Config ----
NEXT_MD <- 107L
# Weight on pred_pts_mean vs hsht_score in the HSHT objective.
# 1.0 = pure expected points, 0.0 = pure hot-take hunting.
ALPHA <- 0.7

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

# ---- 2. ILP helper ----
# obj_scores:  length-n selection objective per player
# capt_bonus:  length-n incremental value of assigning captain to each player
# label:       name for output column
solve_lineup <- function(obj_scores, capt_bonus, label) {

  model <- MIPModel() |>
    add_variable(x[i],    i = 1:n, type = "binary") |>
    add_variable(capt[i], i = 1:n, type = "binary") |>
    # Objective: selection value + incremental captain bonus
    set_objective(
      sum_expr(colwise(obj_scores[i]) * x[i],          i = 1:n) +
        sum_expr(colwise(capt_bonus[i]) * capt[i],     i = 1:n),
      "max"
    ) |>
    add_constraint(sum_expr(x[i],    i = 1:n) == 11L) |>
    add_constraint(sum_expr(capt[i], i = 1:n) == 1L)  |>
    # captain must be one of the selected players
    add_constraint(capt[i] <= x[i], i = 1:n) |>
    # formation bounds: G=1, D∈[3,5], M∈[3,6], F∈[1,3]
    add_constraint(sum_expr(x[i], i = pos_G) == 1L) |>
    add_constraint(sum_expr(x[i], i = pos_D) >= 3L) |>
    add_constraint(sum_expr(x[i], i = pos_D) <= 5L) |>
    add_constraint(sum_expr(x[i], i = pos_M) >= 3L) |>
    add_constraint(sum_expr(x[i], i = pos_M) <= 6L) |>
    add_constraint(sum_expr(x[i], i = pos_F) >= 1L) |>
    add_constraint(sum_expr(x[i], i = pos_F) <= 3L)

  # max 1 player per club (18 clubs)
  for (t in seq_len(n_teams)) {
    idx   <- which(team_of == t)
    model <- add_constraint(model, sum_expr(x[i], i = idx) <= 1L)
  }

  sol <- solve_model(model, with_ROI(solver = "glpk", verbose = FALSE))

  if (sol$status != "optimal" && sol$status != "success") {
    stop("Solver returned '", sol$status, "' for lineup: ", label)
  }

  sel_idx  <- get_solution(sol, x[i])    |> filter(value > 0.5) |> pull(i)
  capt_idx <- get_solution(sol, capt[i]) |> filter(value > 0.5) |> pull(i)

  d[sel_idx, ] |>
    mutate(
      captain = sel_idx %in% capt_idx,
      lineup  = label
    ) |>
    arrange(match(position, c("G", "D", "M", "F")), desc(pred_pts_mean))
}

# ---- 3. Run both optimizations ----
# True EV per player: E[pts] = raw_pts × (1 + 0.5 × P(hot-take))
# Incremental captain bonus: the extra expected value from the ×1.5 captain
# multiplier, accounting for the possibility the player is also a hot-take
# (×1.5 × 1.5 = ×2.25 total when both apply):
#   E[pts | captain] - E[pts | selected] = raw_pts × (0.5 + 0.25 × P(hot-take))
pts_ev     <- d$pred_pts_mean * (1 + 0.5 * d$p_hot_take)
capt_bonus <- d$pred_pts_mean * (0.5 + 0.25 * d$p_hot_take)

# HSHT composite uses raw pred_pts_mean (not pts_ev) so hot-take probability
# isn't counted twice alongside hsht_score.
composite <- ALPHA * d$pred_pts_mean + (1 - ALPHA) * d$hsht_score

message("\nSolving baseline lineup (objective: true EV = pts × (1 + 0.5 × P(HT)))...")
baseline <- solve_lineup(pts_ev, capt_bonus, "baseline")

message("Solving HSHT lineup (objective: ", ALPHA, "*pts + ", round(1 - ALPHA, 1), "*hsht)...")
hsht_lineup <- solve_lineup(composite, capt_bonus, "hsht")

# ---- 4. Pretty-print helper ----
print_lineup <- function(lp, title) {
  capt_row   <- lp[lp$captain, ]
  pos_counts <- table(lp$position)
  formation  <- paste(pos_counts[c("D","M","F")], collapse = "-")
  total_pred <- sum(lp$pred_pts_mean * (1 + 0.5 * lp$p_hot_take)) +
               capt_row$pred_pts_mean * (0.5 + 0.25 * capt_row$p_hot_take)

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

# ---- 6. Save output ----
dir.create(here("output"), showWarnings = FALSE, recursive = TRUE)

out <- bind_rows(baseline, hsht_lineup) |>
  select(lineup, captain, position, first_name, last_name, team_name,
         pred_pts_mean, pred_pts_lo80, pred_pts_hi80,
         pred_pick_rate, p_hot_take, hsht_score, captain_value, market_edge,
         matchday_id)

out_path <- here("output", paste0("lineup_MD", NEXT_MD, ".csv"))
write.csv(out, out_path, row.names = FALSE)
message("\nSaved: ", out_path)
