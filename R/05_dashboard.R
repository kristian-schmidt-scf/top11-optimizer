library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(DT)
library(here)

has_ggrepel <- requireNamespace("ggrepel", quietly = TRUE)

# ---- Helpers ----

available_mds <- function() {
  files <- list.files(here("data", "processed"), pattern = "^hsht_MD\\d+\\.rds$")
  as.integer(sub("hsht_MD(\\d+)\\.rds", "\\1", files))
}

load_hsht <- function(md) {
  path <- here("data", "processed", paste0("hsht_MD", md, ".rds"))
  if (!file.exists(path)) return(NULL)
  readRDS(path)
}

load_lineup <- function(md) {
  path <- here("output", paste0("lineup_MD", md, ".csv"))
  if (!file.exists(path)) return(NULL)
  read.csv(path, stringsAsFactors = FALSE)
}

load_pr <- function(md) {
  path <- here("data", "processed", paste0("pred_pick_rate_MD", md, ".rds"))
  if (!file.exists(path)) return(NULL)
  readRDS(path)
}

load_regret <- function() {
  path <- here("data", "processed", "regret_history.rds")
  if (!file.exists(path)) return(NULL)
  readRDS(path)
}

load_starters <- function(md) {
  path <- here("data", "processed", paste0("confirmed_starters_MD", md, ".rds"))
  if (!file.exists(path)) return(NULL)
  readRDS(path)
}

load_calib_data <- function() {
  feat_path <- here("data", "processed", "features.rds")
  if (!file.exists(feat_path)) return(NULL)

  pr_files  <- list.files(here("data", "processed"),
                           pattern  = "^pred_pick_rate_MD\\d+\\.rds$",
                           full.names = TRUE)
  pts_files <- list.files(here("data", "processed"),
                           pattern  = "^pred_points_MD\\d+\\.rds$",
                           full.names = TRUE)

  if (length(pr_files) == 0 && length(pts_files) == 0) return(NULL)

  actuals <- readRDS(feat_path) |>
    select(player_id, matchday_id,
           actual_pick_rate = pick_rate,
           actual_raw_pts   = raw_points) |>
    distinct(player_id, matchday_id, .keep_all = TRUE)

  pr_calib <- if (length(pr_files) > 0) {
    bind_rows(lapply(pr_files, readRDS)) |>
      inner_join(actuals |> select(player_id, matchday_id, actual_pick_rate),
                 by = c("player_id", "matchday_id")) |>
      filter(!is.na(actual_pick_rate))
  } else NULL

  pts_calib <- if (length(pts_files) > 0) {
    bind_rows(lapply(pts_files, readRDS)) |>
      inner_join(actuals |> select(player_id, matchday_id, actual_raw_pts),
                 by = c("player_id", "matchday_id")) |>
      filter(!is.na(actual_raw_pts))
  } else NULL

  if (is.null(pr_calib) && is.null(pts_calib)) return(NULL)
  list(pr = pr_calib, pts = pts_calib)
}

no_data_plot <- function(msg = "No calibration data yet.\nRun predictions for a past matchday first.") {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg,
             color = "grey60", size = 4.5, hjust = 0.5, vjust = 0.5) +
    theme_void()
}

# ---- Pitch plot ----
# Positions for 11 players on a schematic pitch (x=0-1 left→right, y=0-1 bottom→top).
# Returns a data frame with x/y columns based on position and slot index within position.
pitch_positions <- function(lineup_df) {
  pos_order <- c("G", "D", "M", "F")

  lineup_df <- lineup_df |>
    filter(!is.na(position)) |>
    mutate(position = factor(position, levels = pos_order)) |>
    arrange(position, desc(pred_pts_mean))

  x_map <- c(G = 0.10, D = 0.30, M = 0.55, F = 0.80)

  result <- lineup_df |>
    group_by(position) |>
    mutate(
      slot = row_number(),
      n    = n(),
      x    = x_map[as.character(position)],
      y    = (slot - 0.5) / n
    ) |>
    ungroup()

  result
}

draw_pitch <- function(lineup_df) {
  if (is.null(lineup_df) || nrow(lineup_df) == 0) return(ggplot())

  pts <- pitch_positions(lineup_df) |>
    mutate(
      label     = paste0(
        if_else(captain, "★ ", ""),
        sub("^(\\S+) ", "\\1\n", paste(first_name, last_name))
      ),
      fill_col  = case_when(
        captain        ~ "#FFD700",
        p_hot_take >= 0.5 ~ "#4CAF50",
        TRUE           ~ "#FFFFFF"
      ),
      text_col  = if_else(captain | p_hot_take >= 0.5, "#000000", "#333333"),
      ht_label  = if_else(p_hot_take >= 0.5,
                          paste0("P(HT)=", round(p_hot_take * 100), "%"),
                          "")
    )

  ggplot(pts) +
    # Pitch background
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
             fill = "#2E7D32", color = "#1B5E20", linewidth = 1.5) +
    # Centre line
    annotate("segment", x = 0.5, xend = 0.5, y = 0, yend = 1,
             color = "white", linewidth = 0.6, linetype = "solid") +
    # Penalty areas (left & right)
    annotate("rect", xmin = 0, xmax = 0.17, ymin = 0.2, ymax = 0.8,
             fill = NA, color = "white", linewidth = 0.5) +
    annotate("rect", xmin = 0.83, xmax = 1, ymin = 0.2, ymax = 0.8,
             fill = NA, color = "white", linewidth = 0.5) +
    # Goal areas (small box)
    annotate("rect", xmin = 0, xmax = 0.06, ymin = 0.35, ymax = 0.65,
             fill = NA, color = "white", linewidth = 0.4) +
    annotate("rect", xmin = 0.94, xmax = 1, ymin = 0.35, ymax = 0.65,
             fill = NA, color = "white", linewidth = 0.4) +
    # Centre circle (approximate with path)
    annotate("path",
             x = 0.5 + 0.10 * cos(seq(0, 2 * pi, length.out = 100)),
             y = 0.5 + 0.14 * sin(seq(0, 2 * pi, length.out = 100)),
             color = "white", linewidth = 0.5) +
    # Players — outer ring sized by P(HT)
    geom_point(aes(x = x, y = y, size = p_hot_take),
               shape = 21, fill = "white", color = "#388E3C", stroke = 1.2,
               alpha = 0.5) +
    # Player labels — use ggrepel to avoid overlap if available
    (if (has_ggrepel)
      ggrepel::geom_label_repel(aes(x = x, y = y, label = label,
                                    fill = fill_col, color = text_col),
                                size = 3, label.padding = unit(0.25, "lines"),
                                label.r = unit(0.15, "lines"), fontface = "bold",
                                max.overlaps = Inf, seed = 42,
                                min.segment.length = 0.2, box.padding = 0.3)
    else
      geom_label(aes(x = x, y = y, label = label,
                     fill = fill_col, color = text_col),
                 size = 3, label.padding = unit(0.25, "lines"),
                 label.r = unit(0.15, "lines"), fontface = "bold")
    ) +
    # P(HT) badge underneath hot-take players
    geom_text(aes(x = x, y = y - 0.06, label = ht_label),
              size = 2.5, color = "#A5D6A7", fontface = "italic") +
    scale_fill_identity() +
    scale_color_identity() +
    scale_size_continuous(range = c(0, 12), limits = c(0, 1), guide = "none") +
    coord_cartesian(xlim = c(-0.02, 1.02), ylim = c(-0.05, 1.05)) +
    theme_void() +
    theme(plot.background = element_rect(fill = "#1B5E20", color = NA),
          plot.margin     = margin(0, 0, 0, 0))
}

# ---- UI ----

mds <- sort(available_mds(), decreasing = TRUE)
md_choices <- setNames(mds, paste("Spieltag", mds))

ui <- page_navbar(
  title = tagList(
    "Top 11 Optimizer",
    tags$small(class = "ms-2 opacity-75 fs-6 fw-normal",
               textOutput("nav_md_label", inline = TRUE))
  ),
  theme = bs_theme(bootswatch = "darkly", base_font = font_google("Inter")),

  # CSS: smaller value-box text + loading progress bar
  header = tags$head(tags$style(HTML("
    .value-box-value { font-size: 1.1rem !important; line-height: 1.3; }
    body.shiny-busy::after {
      content: '';
      display: block;
      position: fixed;
      top: 0; left: 0; right: 0; height: 3px;
      background: linear-gradient(90deg, #FFD700, #4CAF50);
      animation: loading-pulse 0.9s ease-in-out infinite alternate;
      z-index: 10000;
    }
    @keyframes loading-pulse { from { opacity: 0.3; } to { opacity: 1; } }
  "))),

  # Global matchday selector in navbar
  nav_spacer(),
  nav_item(
    selectInput("md", label = NULL, choices = md_choices,
                selected = mds[1], width = "160px")
  ),

  # ---- Tab 1: Lineup ----
  nav_panel(
    title = "Lineup",
    icon  = icon("users"),
    layout_columns(
      col_widths = c(6, 6),

      # Baseline lineup
      tagList(
        layout_columns(
          col_widths = c(6, 6),
          value_box("Formation",   textOutput("base_formation"), showcase = icon("futbol")),
          value_box("Pred. Total", textOutput("base_total"),     showcase = icon("chart-line"))
        ),
        layout_columns(
          col_widths = c(6, 6),
          value_box("Captain",     textOutput("base_captain"),   showcase = icon("star")),
          value_box("Hot-takes",   textOutput("base_ht_count"),  showcase = icon("fire"))
        ),
        card(
          card_header("Baseline Lineup"),
          div(style = "height:420px; position:relative;",
              plotOutput("pitch_base", height = "420px")),
          div(style = "max-height:280px; overflow-y:auto;",
              tableOutput("table_base")),
          full_screen = TRUE
        )
      ),

      # HSHT lineup
      tagList(
        layout_columns(
          col_widths = c(6, 6),
          value_box("Formation",   textOutput("hsht_formation"), showcase = icon("futbol")),
          value_box("Pred. Total", textOutput("hsht_total"),     showcase = icon("chart-line"))
        ),
        layout_columns(
          col_widths = c(6, 6),
          value_box("Captain",     textOutput("hsht_captain"),   showcase = icon("star")),
          value_box("Hot-takes",   textOutput("hsht_ht_count"),  showcase = icon("fire"))
        ),
        card(
          card_header("HSHT Lineup"),
          div(style = "height:420px; position:relative;",
              plotOutput("pitch_hsht", height = "420px")),
          div(style = "max-height:280px; overflow-y:auto;",
              tableOutput("table_hsht")),
          full_screen = TRUE
        )
      )
    )
  ),

  # ---- Tab 2: Shortlist ----
  nav_panel(
    title = "Shortlist",
    icon  = icon("table"),
    layout_sidebar(
      sidebar = sidebar(
        checkboxGroupInput("pos_filter", "Position",
                           choices  = c("G", "D", "M", "F"),
                           selected = c("G", "D", "M", "F")),
        selectizeInput("team_filter", "Club",
                       choices  = NULL, multiple = TRUE,
                       options  = list(placeholder = "All clubs")),
        sliderInput("min_pts",  "Min E[pts]",  min = 0, max = 10, value = 0, step = 0.5),
        sliderInput("min_pht",  "Min P(HT) %", min = 0, max = 100, value = 0, step = 5),
        width = "220px"
      ),
      card(
        card_header("All players — predicted for selected matchday"),
        DTOutput("shortlist_table")
      )
    )
  ),

  # ---- Tab 2b: Surprise Starters ----
  nav_panel(
    title = "Surprise Starters",
    icon  = icon("bolt"),
    card(
      card_header("Confirmed starters with P(HT) ≥ 30%"),
      DTOutput("surprise_starters_table")
    )
  ),

  # ---- Tab 3: Diagnostics ----
  nav_panel(
    title = "Diagnostics",
    icon  = icon("chart-bar"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Pick Rate: Predicted vs Last Observed"),
        plotOutput("diag_scatter", height = "350px")
      ),
      card(
        card_header("P(Hot-Take) Distribution"),
        plotOutput("diag_pht_hist", height = "350px")
      )
    ),
    card(
      card_header("Player Pick Rate History"),
      layout_columns(
        col_widths = c(2, 4, 2, 4),
        selectizeInput("diag_player",  "Player 1", choices = NULL),
        plotOutput("diag_player_history",  height = "280px"),
        selectizeInput("diag_player2", "Player 2 (compare)", choices = NULL),
        plotOutput("diag_player_history2", height = "280px")
      )
    )
  ),

  # ---- Tab 4: Regret ----
  nav_panel(
    title = "Regret",
    icon  = icon("scale-balanced"),

    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("MDs analyzed",  textOutput("regret_n_mds"),      showcase = icon("calendar")),
      value_box("Avg regret",    textOutput("regret_avg_regret"),  showcase = icon("triangle-exclamation")),
      value_box("Avg model pts", textOutput("regret_avg_model"),   showcase = icon("chart-line")),
      value_box("Avg shared",    textOutput("regret_avg_shared"),  showcase = icon("users"))
    ),

    card(
      card_header("Matchday Summary"),
      DTOutput("regret_summary_table")
    ),

    card(
      card_header("Player Detail"),
      layout_columns(
        col_widths = c(3, 9),
        selectInput("regret_md", "Matchday", choices = NULL),
        DTOutput("regret_player_table")
      )
    )
  ),

  # ---- Tab 5: Calibration ----
  nav_panel(
    title = "Calibration",
    icon  = icon("bullseye"),

    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("MDs calibrated", textOutput("calib_n_mds"),   showcase = icon("calendar")),
      value_box("PR RMSE",        textOutput("calib_pr_rmse"), showcase = icon("chart-line")),
      value_box("Points CI cov.", textOutput("calib_pts_cov"), showcase = icon("bullseye")),
      value_box("HT precision",   textOutput("calib_ht_prec"), showcase = icon("fire"))
    ),

    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Pick Rate: Predicted vs Actual (log scale)"),
        plotOutput("calib_pr_scatter", height = "350px")
      ),
      card(
        card_header("Hot-Take Model: Reliability Diagram"),
        plotOutput("calib_reliability", height = "350px")
      )
    ),

    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Points: Predicted vs Actual (played players only)"),
        plotOutput("calib_pts_scatter", height = "350px")
      ),
      card(
        card_header("Points Model: 80% CI Coverage by Position"),
        plotOutput("calib_pts_coverage", height = "350px")
      )
    )
  )
)

# ---- Player history helper ----

player_history_plot <- function(player_id_str, pr) {
  if (is.null(pr) || is.null(player_id_str) || player_id_str == "")
    return(ggplot() + theme_void())

  sel_id <- suppressWarnings(as.integer(player_id_str))
  if (is.na(sel_id)) return(ggplot() + theme_void())

  sel <- pr |> filter(player_id == sel_id)
  if (nrow(sel) == 0)
    return(ggplot() + theme_void() + labs(title = "Player not found"))

  player_name <- paste(sel$first_name[1], sel$last_name[1])

  feat_path <- here("data", "processed", "features.rds")
  hist_df   <- NULL
  if (file.exists(feat_path)) {
    hist_df <- readRDS(feat_path) |>
      filter(player_id == sel_id, !is.na(pick_rate)) |>
      select(matchday_id, pick_rate)
  }

  p <- ggplot() +
    geom_hline(yintercept = 3, linetype = "dotted", color = "#4CAF50", linewidth = 0.7) +
    labs(title = paste("Pick rate —", player_name), x = "Spieltag", y = "Pick rate (%)") +
    theme_minimal(base_size = 12)

  if (!is.null(hist_df) && nrow(hist_df) > 0) {
    p <- p +
      geom_line(data  = hist_df, aes(x = matchday_id, y = pick_rate),
                color = "#90CAF9", linewidth = 1) +
      geom_point(data = hist_df, aes(x = matchday_id, y = pick_rate),
                 color = "#90CAF9", size = 2)
  } else {
    p <- p +
      annotate("text", x = -Inf, y = Inf,
               label = "No history — run 02_features.R to populate features.rds",
               color = "grey60", size = 3.5, hjust = -0.05, vjust = 1.5)
  }

  pred_md <- sel$matchday_id[1]
  p +
    geom_errorbar(data = sel,
                  aes(x = pred_md, ymin = pred_pr_lo80, ymax = pred_pr_hi80),
                  color = "#FFD700", width = 0.5, linewidth = 1) +
    geom_point(data = sel, aes(x = pred_md, y = pred_pick_rate),
               color = "#FFD700", size = 3, shape = 18) +
    annotate("text", x = pred_md, y = sel$pred_pick_rate[1] + 0.5,
             label = paste0("pred: ", round(sel$pred_pick_rate[1], 1), "%"),
             color = "#FFD700", size = 3.5, hjust = 0.5)
}

# ---- Server ----

server <- function(input, output, session) {

  # Reactive data loaders
  r_hsht     <- reactive({ load_hsht(input$md) })
  r_lineup   <- reactive({ load_lineup(input$md) })
  r_pr       <- reactive({ load_pr(input$md) })
  r_starters <- reactive({ load_starters(input$md) })

  # Dynamic matchday label in navbar title
  output$nav_md_label <- renderText({ paste0("MD ", input$md) })

  # Populate player selectors from HSHT data
  observe({
    d <- r_hsht()
    if (is.null(d)) return()
    choices <- setNames(d$player_id,
                        paste(d$first_name, d$last_name, "-", d$team_name))
    updateSelectizeInput(session, "diag_player",  choices = choices, server = TRUE)
    updateSelectizeInput(session, "diag_player2", choices = c("(none)" = "", choices),
                         server = TRUE)
    updateSelectizeInput(session, "team_filter",
                         choices = sort(unique(d$team_name)), server = TRUE)
  })

  # ---- Lineup helpers ----
  lineup_subset <- function(lp_type) {
    lp <- r_lineup()
    if (is.null(lp)) return(NULL)
    lp |> filter(lineup == lp_type) |>
      mutate(captain = as.logical(captain))
  }

  formation_str <- function(lp) {
    if (is.null(lp)) return("—")
    cnt <- table(lp$position)
    paste(cnt[c("D","M","F")], collapse = "-")
  }

  pred_total <- function(lp) {
    if (is.null(lp)) return("—")
    ev <- sum(lp$pred_pts_mean * (1 + 0.5 * lp$p_hot_take), na.rm = TRUE) +
          0.5 * lp$pred_pts_mean[lp$captain][1]
    paste0(round(ev, 1), " pts")
  }

  captain_name <- function(lp) {
    if (is.null(lp)) return("—")
    r <- lp[lp$captain, ]
    if (nrow(r) == 0) return("—")
    paste(r$first_name[1], r$last_name[1])
  }

  ht_count <- function(lp) {
    if (is.null(lp)) return("—")
    as.character(sum(lp$p_hot_take >= 0.5, na.rm = TRUE))
  }

  # ---- Value boxes ----
  output$base_formation <- renderText({ formation_str(lineup_subset("baseline")) })
  output$base_total     <- renderText({ pred_total(lineup_subset("baseline")) })
  output$base_captain   <- renderText({ captain_name(lineup_subset("baseline")) })
  output$base_ht_count  <- renderText({ ht_count(lineup_subset("baseline")) })

  output$hsht_formation <- renderText({ formation_str(lineup_subset("hsht")) })
  output$hsht_total     <- renderText({ pred_total(lineup_subset("hsht")) })
  output$hsht_captain   <- renderText({ captain_name(lineup_subset("hsht")) })
  output$hsht_ht_count  <- renderText({ ht_count(lineup_subset("hsht")) })

  # ---- Pitch plots ----
  output$pitch_base <- renderPlot({
    draw_pitch(lineup_subset("baseline"))
  }, height = 420, bg = "#1B5E20")

  output$pitch_hsht <- renderPlot({
    draw_pitch(lineup_subset("hsht"))
  }, height = 420, bg = "#1B5E20")

  # ---- Lineup tables ----
  lineup_table <- function(lp) {
    if (is.null(lp)) return(NULL)
    lp |>
      mutate(
        Name   = paste0(if_else(captain, "★ ", ""), first_name, " ", last_name),
        `E[pts]` = round(pred_pts_mean, 1),
        `pick%`  = paste0(round(pred_pick_rate, 1), "%"),
        `P(HT)`  = paste0(round(p_hot_take * 100, 0), "%"),
        HSHT     = round(hsht_score, 1)
      ) |>
      select(Pos = position, Name, Club = team_name,
             `E[pts]`, `pick%`, `P(HT)`, HSHT)
  }

  output$table_base <- renderTable({ lineup_table(lineup_subset("baseline")) },
                                    striped = TRUE, hover = TRUE, align = "l")
  output$table_hsht <- renderTable({ lineup_table(lineup_subset("hsht")) },
                                    striped = TRUE, hover = TRUE, align = "l")

  # ---- Surprise starters table ----
  output$surprise_starters_table <- renderDT({
    starters <- r_starters()
    d        <- r_hsht()

    if (is.null(starters) || is.null(d)) return(
      datatable(
        data.frame(Message = "No confirmed starters loaded — run 00c_fetch_lineups.R first."),
        rownames = FALSE, options = list(dom = "t")
      )
    )

    df <- d |>
      filter(player_id %in% starters$player_id, p_hot_take >= 0.3) |>
      mutate(
        Name    = paste(first_name, last_name),
        `E[pts]`  = round(pred_pts_mean, 1),
        `pick%`   = round(pred_pick_rate, 1),
        `P(HT)`   = round(p_hot_take, 3),
        HSHT      = round(hsht_score, 1),
        `mkt edge` = round(market_edge, 2)
      ) |>
      arrange(desc(p_hot_take)) |>
      select(Pos = position, Name, Club = team_name,
             `E[pts]`, `pick%`, `P(HT)`, HSHT, `mkt edge`)

    if (nrow(df) == 0) return(
      datatable(
        data.frame(Message = "No confirmed starters with P(HT) ≥ 30% for this matchday."),
        rownames = FALSE, options = list(dom = "t")
      )
    )

    datatable(
      df,
      rownames = FALSE,
      options  = list(dom = "t", pageLength = 30, order = list(list(5, "desc")))
    ) |>
      formatStyle(
        "P(HT)",
        backgroundColor = styleInterval(
          c(0.3, 0.5, 0.8),
          c("transparent", "#FFF9C4", "#A5D6A7", "#2E7D32")
        ),
        color = styleInterval(c(0.8), c("inherit", "white"))
      ) |>
      formatStyle(
        "E[pts]",
        background         = styleColorBar(range(df$`E[pts]`, na.rm = TRUE), "#90CAF9"),
        backgroundSize     = "100% 90%",
        backgroundRepeat   = "no-repeat",
        backgroundPosition = "center"
      )
  })

  # ---- Shortlist table ----
  shortlist_data <- reactive({
    d  <- r_hsht()
    pr <- r_pr()
    if (is.null(d)) return(NULL)

    out <- d |>
      filter(position %in% input$pos_filter,
             pred_pts_mean >= input$min_pts,
             p_hot_take    >= input$min_pht / 100,
             if (length(input$team_filter) > 0) team_name %in% input$team_filter else TRUE)

    if (!is.null(pr)) {
      out <- out |>
        left_join(pr |> select(player_id, matchday_id, pred_pr_lo80, pred_pr_hi80),
                  by = c("player_id", "matchday_id"))
    }

    has_pr_ci <- "pred_pr_lo80" %in% names(out)
    if (!has_pr_ci) {
      out <- out |> mutate(pred_pr_lo80 = NA_real_, pred_pr_hi80 = NA_real_)
    }

    # confirmed_starter: the optimizer bakes this into hsht_MD{N}.rds when it runs with
    # a starters file (TRUE = starter, FALSE = benched, NA = lineup not yet released).
    # Use that value directly when it has non-NA entries. Fall back to joining from the
    # starters file only if the column is absent or still all-NA (optimizer ran before
    # 00c_fetch_lineups.R was executed).
    if (!("confirmed_starter" %in% names(out))) {
      out <- out |> mutate(confirmed_starter = as.logical(NA))
    }

    if (!any(!is.na(out$confirmed_starter))) {
      starters <- r_starters()
      if (!is.null(starters)) {
        teams_confirmed <- d |>
          filter(player_id %in% starters$player_id) |>
          distinct(team_name) |>
          pull(team_name)
        out <- out |>
          select(-confirmed_starter) |>
          left_join(starters |> select(player_id, confirmed_starter), by = "player_id") |>
          mutate(
            confirmed_starter = case_when(
              !is.na(confirmed_starter)      ~ confirmed_starter,
              team_name %in% teams_confirmed ~ FALSE,
              TRUE                           ~ as.logical(NA)
            )
          )
      }
    }

    has_sim <- "inclusion_prob" %in% names(out)

    out |>
      mutate(
        Name       = paste(first_name, last_name),
        `E[pts]`   = round(pred_pts_mean, 1),
        `lo80`     = round(pred_pts_lo80, 1),
        `hi80`     = round(pred_pts_hi80, 1),
        `pick%`    = round(pred_pick_rate, 1),
        `pick CI`  = if_else(
          !is.na(pred_pr_lo80),
          paste0("[", round(pred_pr_lo80, 1), "–", round(pred_pr_hi80, 1), "]"),
          NA_character_
        ),
        `P(HT)`    = round(p_hot_take, 3),
        `HSHT`     = round(hsht_score, 1),
        `mkt edge` = round(market_edge, 2),
        `inc%`     = if (has_sim) round(coalesce(inclusion_prob, 0) * 100, 1) else NA_real_,
        `capt%`    = if (has_sim) round(coalesce(captain_prob,   0) * 100, 1) else NA_real_,
        Starter    = case_when(
          confirmed_starter %in% TRUE  ~ "✓",
          confirmed_starter %in% FALSE ~ "—",
          TRUE                         ~ "?"
        )
      ) |>
      arrange(desc(`E[pts]`)) |>
      select(Pos = position, Name, Club = team_name, Starter,
             `E[pts]`, lo80, hi80, `pick%`, `pick CI`,
             `P(HT)`, HSHT, `mkt edge`,
             any_of(c("inc%", "capt%")))
  })

  output$shortlist_table <- renderDT({
    df <- shortlist_data()
    if (is.null(df)) return(
      datatable(data.frame(Message = "No data for this matchday — run the model pipeline first."),
                rownames = FALSE, options = list(dom = "t"))
    )

    suppressWarnings(datatable(
      df,
      rownames   = FALSE,
      extensions = "Buttons",
      options    = list(
        dom        = "Bfrtip",
        buttons    = c("csv", "excel"),
        pageLength = 30,
        order      = list(list(4, "desc")),
        columnDefs = list(
          list(width = "55px",  targets = c(0, 3)),        # Pos, Starter
          list(width = "70px",  targets = c(7, 8, 9, 10)), # pick%, pick CI, P(HT), HSHT
          list(width = "80px",  targets = c(4, 5, 6))      # E[pts], lo80, hi80
        )
      ),
      filter = "top"
    )) |>
      formatStyle(
        "P(HT)",
        backgroundColor = styleInterval(
          c(0.3, 0.5, 0.8),
          c("transparent", "#FFF9C4", "#A5D6A7", "#2E7D32")
        ),
        color = styleInterval(
          c(0.8),
          c("inherit", "white")
        )
      ) |>
      formatStyle(
        "E[pts]",
        background = styleColorBar(range(df$`E[pts]`, na.rm = TRUE), "#90CAF9"),
        backgroundSize  = "100% 90%",
        backgroundRepeat = "no-repeat",
        backgroundPosition = "center"
      ) |>
      formatStyle(
        "Starter",
        textAlign       = "center",
        color = styleEqual(c("✓", "—", "?"), c("#4CAF50", "#888888", "#FFD700")),
        fontWeight = styleEqual("✓", "bold")
      )
  })

  # ---- Regret ----

  r_regret <- reactive({ load_regret() })

  observe({
    d <- r_regret()
    if (is.null(d)) return()
    mds <- sort(unique(d$summary$matchday_id), decreasing = TRUE)
    updateSelectInput(session, "regret_md",
                      choices  = setNames(mds, paste("Spieltag", mds)),
                      selected = mds[1])
  })

  output$regret_n_mds <- renderText({
    d <- r_regret(); if (is.null(d)) return("0")
    as.character(nrow(d$summary))
  })

  output$regret_avg_regret <- renderText({
    d <- r_regret(); if (is.null(d)) return("—")
    paste0(round(mean(d$summary$regret), 1), " pts")
  })

  output$regret_avg_model <- renderText({
    d <- r_regret(); if (is.null(d)) return("—")
    paste0(round(mean(d$summary$model_score), 1), " pts")
  })

  output$regret_avg_shared <- renderText({
    d <- r_regret(); if (is.null(d)) return("—")
    paste0(round(mean(d$summary$n_shared), 1), " / 11")
  })

  output$regret_summary_table <- renderDT({
    d <- r_regret()
    if (is.null(d)) return(datatable(data.frame(Message = "Run 06_regret.R first.")))

    df <- d$summary |>
      rename(
        MD             = matchday_id,
        `Model pts`    = model_score,
        `Optimal pts`  = optimal_score,
        `Regret`       = regret,
        `Shared`       = n_shared,
        `Model HTs`    = model_ht,
        `Optimal HTs`  = optimal_ht
      )

    datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 30)) |>
      formatStyle("Regret",
                  color = styleInterval(0, c("inherit", "#E53935")),
                  fontWeight = "bold")
  })

  output$regret_player_table <- renderDT({
    d <- r_regret()
    req(input$regret_md)
    if (is.null(d)) return(datatable(data.frame()))

    md_sel <- as.integer(input$regret_md)
    df <- d$players |>
      filter(matchday_id == md_sel) |>
      mutate(
        Name    = paste0(
          if_else(is_model_captain,   "[MC] ", ""),
          if_else(is_optimal_captain, "[OC] ", ""),
          first_name, " ", last_name
        ),
        Status  = case_when(
          in_model & in_optimal ~ "Both",
          in_model              ~ "Model only",
          TRUE                  ~ "Optimal only"
        ),
        `pick%` = round(actual_pick_rate, 1),
        `E[pts] (pred)` = round(pred_pts_mean, 1),
        `Actual pts`    = round(actual_pts, 1),
        `Eff pts`       = round(eff_pts, 1)
      ) |>
      select(Status, Pos = position, Name, Club = team_name,
             `E[pts] (pred)`, `Actual pts`, `pick%`, `Eff pts`) |>
      arrange(factor(Status, levels = c("Both", "Optimal only", "Model only")),
              desc(`Eff pts`))

    datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 25)) |>
      formatStyle("Status",
                  backgroundColor = styleEqual(
                    c("Both", "Optimal only", "Model only"),
                    c("transparent", "#A5D6A740", "#E5393540")
                  ))
  })

  # ---- Calibration ----

  r_calib <- reactive({ load_calib_data() })

  pos_colors <- c(G = "#FFD700", D = "#90CAF9", M = "#A5D6A7", F = "#FF8A65")

  output$calib_n_mds <- renderText({
    d <- r_calib()
    if (is.null(d)) return("0")
    mds <- unique(c(
      if (!is.null(d$pr))  d$pr$matchday_id  else integer(0),
      if (!is.null(d$pts)) d$pts$matchday_id else integer(0)
    ))
    as.character(length(mds))
  })

  output$calib_pr_rmse <- renderText({
    d <- r_calib()
    if (is.null(d) || is.null(d$pr) || nrow(d$pr) == 0) return("—")
    rmse <- sqrt(mean((d$pr$pred_pick_rate - d$pr$actual_pick_rate)^2, na.rm = TRUE))
    paste0(round(rmse, 1), " pp")
  })

  output$calib_pts_cov <- renderText({
    d <- r_calib()
    if (is.null(d) || is.null(d$pts) || nrow(d$pts) == 0) return("—")
    cov <- mean(d$pts$actual_raw_pts >= d$pts$pred_pts_lo80 &
                d$pts$actual_raw_pts <= d$pts$pred_pts_hi80, na.rm = TRUE)
    paste0(round(cov * 100, 0), "%")
  })

  output$calib_ht_prec <- renderText({
    d <- r_calib()
    if (is.null(d) || is.null(d$pr) || nrow(d$pr) == 0) return("—")
    flagged <- d$pr |> filter(p_hot_take >= 0.5)
    if (nrow(flagged) == 0) return("—")
    prec <- mean(flagged$actual_pick_rate <= 3, na.rm = TRUE)
    paste0(round(prec * 100, 0), "%")
  })

  output$calib_pr_scatter <- renderPlot({
    d <- r_calib()
    if (is.null(d) || is.null(d$pr) || nrow(d$pr) == 0) return(no_data_plot())

    d$pr |>
      filter(actual_pick_rate > 0, pred_pick_rate > 0) |>
      ggplot(aes(x = actual_pick_rate, y = pred_pick_rate, color = position)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
      geom_hline(yintercept = 3, linetype = "dotted", color = "#4CAF50", linewidth = 0.7) +
      geom_vline(xintercept = 3, linetype = "dotted", color = "#4CAF50", linewidth = 0.7) +
      geom_point(alpha = 0.45, size = 2.5) +
      scale_x_log10(labels = \(x) paste0(x, "%")) +
      scale_y_log10(labels = \(x) paste0(x, "%")) +
      scale_color_manual(values = pos_colors, name = "Position") +
      labs(x = "Actual pick rate", y = "Predicted pick rate") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top")
  })

  output$calib_reliability <- renderPlot({
    d <- r_calib()
    if (is.null(d) || is.null(d$pr) || nrow(d$pr) == 0) return(no_data_plot())

    rel_df <- d$pr |>
      mutate(bin = cut(p_hot_take, breaks = seq(0, 1, by = 0.1),
                       include.lowest = TRUE, right = FALSE)) |>
      group_by(bin) |>
      summarise(mid     = mean(p_hot_take),
                frac_ht = mean(actual_pick_rate <= 3, na.rm = TRUE),
                n       = n(),
                .groups = "drop") |>
      filter(!is.na(bin))

    ggplot(rel_df, aes(x = mid, y = frac_ht)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
      geom_line(color = "#FFD700", linewidth = 1) +
      geom_point(aes(size = n), color = "#FFD700") +
      scale_x_continuous(limits = c(0, 1),
                         labels = \(x) paste0(x * 100, "%")) +
      scale_y_continuous(limits = c(0, 1),
                         labels = \(x) paste0(x * 100, "%")) +
      scale_size_continuous(name = "n players", range = c(2, 8)) +
      labs(x = "Predicted P(hot-take)",
           y = "Actual fraction with pick rate ≤ 3%") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "right")
  })

  output$calib_pts_scatter <- renderPlot({
    d <- r_calib()
    if (is.null(d) || is.null(d$pts) || nrow(d$pts) == 0) return(no_data_plot())

    d$pts |>
      filter(actual_raw_pts > 0) |>
      ggplot(aes(x = actual_raw_pts, y = pred_pts_mean, color = position)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
      geom_point(alpha = 0.45, size = 2.5) +
      geom_smooth(aes(group = 1), method = "loess", se = FALSE,
                  color = "white", linewidth = 0.8, formula = y ~ x) +
      facet_wrap(~ position, nrow = 1) +
      scale_color_manual(values = pos_colors) +
      labs(x = "Actual raw points", y = "Predicted E[pts]") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")
  })

  output$calib_pts_coverage <- renderPlot({
    d <- r_calib()
    if (is.null(d) || is.null(d$pts) || nrow(d$pts) == 0) return(no_data_plot())

    cov_df <- d$pts |>
      mutate(covered = actual_raw_pts >= pred_pts_lo80 & actual_raw_pts <= pred_pts_hi80) |>
      group_by(position) |>
      summarise(coverage = mean(covered, na.rm = TRUE),
                n        = n(),
                .groups  = "drop") |>
      mutate(label = paste0(round(coverage * 100, 0), "%\n(n=", n, ")"))

    ggplot(cov_df, aes(x = position, y = coverage, fill = position)) +
      geom_col(alpha = 0.8) +
      geom_text(aes(label = label), vjust = -0.3, color = "white", size = 4) +
      geom_hline(yintercept = 0.80, linetype = "dashed", color = "#E53935", linewidth = 1) +
      scale_fill_manual(values = pos_colors) +
      scale_y_continuous(limits = c(0, 1.2),
                         labels = \(x) paste0(x * 100, "%")) +
      labs(x = NULL, y = "Coverage rate",
           subtitle = "Dashed = target 80%") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")
  })

  # ---- Diagnostics ----

  output$diag_scatter <- renderPlot({
    pr <- r_pr()
    if (is.null(pr)) return(ggplot() + theme_void() + labs(title = "No data"))

    pr |>
      filter(!is.na(pick_rate_last), !is.na(pred_pick_rate)) |>
      mutate(ht = p_hot_take >= 0.5) |>
      ggplot(aes(x = pick_rate_last, y = pred_pick_rate,
                 color = ht, alpha = p_hot_take)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
      geom_hline(yintercept = 3, linetype = "dotted", color = "#4CAF50", linewidth = 0.7) +
      geom_vline(xintercept = 3, linetype = "dotted", color = "#4CAF50", linewidth = 0.7) +
      geom_point(size = 2) +
      scale_color_manual(values = c(`FALSE` = "#90CAF9", `TRUE` = "#4CAF50"),
                         labels = c("P(HT)<50%", "Hot-take"), name = NULL) +
      scale_alpha_continuous(range = c(0.3, 1), guide = "none") +
      coord_cartesian(xlim = c(0, 20), ylim = c(0, 20)) +
      labs(x = "Last observed pick rate (%)", y = "Predicted pick rate (%)",
           caption = "Clipped to ≤20% — outliers excluded for readability") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top")
  })

  output$diag_pht_hist <- renderPlot({
    pr <- r_pr()
    if (is.null(pr)) return(ggplot() + theme_void() + labs(title = "No data"))

    ggplot(pr, aes(x = p_hot_take)) +
      geom_histogram(aes(fill = after_stat(x) >= 0.5),
                     bins = 30, color = "white", linewidth = 0.3) +
      geom_vline(xintercept = 0.5, linetype = "dashed", color = "#4CAF50") +
      scale_fill_manual(values = c(`FALSE` = "#90CAF9", `TRUE` = "#4CAF50"),
                        labels = c("P(HT)<50%", "Hot-take"), name = NULL) +
      scale_x_continuous(labels = scales::percent) +
      labs(x = "P(Hot-take)", y = "Players") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top")
  })

  output$diag_player_history <- renderPlot({
    req(input$diag_player)
    player_history_plot(input$diag_player, r_pr())
  }, height = 280)

  output$diag_player_history2 <- renderPlot({
    req(input$diag_player2)
    if (input$diag_player2 == "") return(ggplot() + theme_void())
    player_history_plot(input$diag_player2, r_pr())
  }, height = 280)
}

shinyApp(ui = ui, server = server)
