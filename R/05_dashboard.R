library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(DT)
library(here)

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
    # Player labels
    geom_label(aes(x = x, y = y, label = label,
                   fill = fill_col, color = text_col),
               size = 3, label.padding = unit(0.25, "lines"),
               label.r = unit(0.15, "lines"), fontface = "bold") +
    # P(HT) badge underneath hot-take players
    geom_text(aes(x = x, y = y - 0.06, label = ht_label),
              size = 2.5, color = "#A5D6A7", fontface = "italic") +
    scale_fill_identity() +
    scale_color_identity() +
    scale_size_continuous(range = c(0, 12), limits = c(0, 1), guide = "none") +
    coord_cartesian(xlim = c(-0.02, 1.02), ylim = c(-0.05, 1.05)) +
    theme_void() +
    theme(plot.background = element_rect(fill = "#1B5E20", color = NA))
}

# ---- UI ----

mds <- sort(available_mds(), decreasing = TRUE)
md_choices <- setNames(mds, paste("Spieltag", mds))

ui <- page_navbar(
  title = "Top 11 Optimizer",
  theme = bs_theme(bootswatch = "darkly", base_font = font_google("Inter")),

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
          tableOutput("table_base"),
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
          tableOutput("table_hsht"),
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
        col_widths = c(3, 9),
        selectizeInput("diag_player", "Select player", choices = NULL),
        plotOutput("diag_player_history", height = "300px")
      )
    )
  )
)

# ---- Server ----

server <- function(input, output, session) {

  # Reactive data loaders
  r_hsht   <- reactive({ load_hsht(input$md) })
  r_lineup <- reactive({ load_lineup(input$md) })
  r_pr     <- reactive({ load_pr(input$md) })

  # Populate player selector from HSHT data
  observe({
    d <- r_hsht()
    if (is.null(d)) return()
    choices <- setNames(d$player_id,
                        paste(d$first_name, d$last_name, "-", d$team_name))
    updateSelectizeInput(session, "diag_player", choices = choices,
                         server = TRUE)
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

  # ---- Shortlist table ----
  shortlist_data <- reactive({
    d  <- r_hsht()
    pr <- r_pr()
    if (is.null(d)) return(NULL)

    out <- d |>
      filter(position %in% input$pos_filter,
             pred_pts_mean >= input$min_pts,
             p_hot_take    >= input$min_pht / 100)

    if (!is.null(pr)) {
      out <- out |>
        left_join(pr |> select(player_id, matchday_id, pred_pr_lo80, pred_pr_hi80),
                  by = c("player_id", "matchday_id"))
    }

    has_pr_ci <- "pred_pr_lo80" %in% names(out)
    if (!has_pr_ci) {
      out <- out |> mutate(pred_pr_lo80 = NA_real_, pred_pr_hi80 = NA_real_)
    }

    out |>
      mutate(
        Name       = paste(first_name, last_name),
        `E[pts]`   = round(pred_pts_mean, 1),
        `lo80`     = round(pred_pts_lo80, 1),
        `hi80`     = round(pred_pts_hi80, 1),
        `pick%`    = round(pred_pick_rate, 1),
        `pr lo80`  = round(pred_pr_lo80, 1),
        `pr hi80`  = round(pred_pr_hi80, 1),
        `P(HT)`    = round(p_hot_take, 3),
        `HSHT`     = round(hsht_score, 1),
        `mkt edge` = round(market_edge, 2)
      ) |>
      arrange(desc(`E[pts]`)) |>
      select(Pos = position, Name, Club = team_name,
             `E[pts]`, lo80, hi80, `pick%`, `pr lo80`, `pr hi80`,
             `P(HT)`, HSHT, `mkt edge`)
  })

  output$shortlist_table <- renderDT({
    df <- shortlist_data()
    if (is.null(df)) return(datatable(data.frame()))

    datatable(
      df,
      rownames   = FALSE,
      extensions = "Buttons",
      options    = list(
        dom        = "Bfrtip",
        buttons    = c("csv", "excel"),
        pageLength = 30,
        order      = list(list(3, "desc"))
      ),
      filter = "top"
    ) |>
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
      )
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
      labs(x = "Last observed pick rate (%)", y = "Predicted pick rate (%)") +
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
    pr <- r_pr()
    if (is.null(pr)) return(ggplot() + theme_void())

    sel_id <- as.integer(input$diag_player)
    sel    <- pr |> filter(player_id == sel_id)
    if (nrow(sel) == 0) return(ggplot() + theme_void() + labs(title = "Player not found"))

    player_name <- paste(sel$first_name[1], sel$last_name[1])

    # Historical pick rates from features if available
    feat_path <- here("data", "processed", "features.rds")
    hist_df   <- NULL
    if (file.exists(feat_path)) {
      hist_df <- readRDS(feat_path) |>
        filter(player_id == sel_id, !is.na(pick_rate)) |>
        select(matchday_id, pick_rate)
    }

    p <- ggplot() +
      geom_hline(yintercept = 3, linetype = "dotted", color = "#4CAF50", linewidth = 0.7) +
      labs(title  = paste("Pick rate history —", player_name),
           x = "Spieltag", y = "Pick rate (%)") +
      theme_minimal(base_size = 13)

    if (!is.null(hist_df) && nrow(hist_df) > 0) {
      p <- p +
        geom_line(data = hist_df, aes(x = matchday_id, y = pick_rate),
                  color = "#90CAF9", linewidth = 1) +
        geom_point(data = hist_df, aes(x = matchday_id, y = pick_rate),
                   color = "#90CAF9", size = 2)
    }

    # Prediction point with 80% CI
    pred_md <- sel$matchday_id[1]
    p <- p +
      geom_errorbar(data = sel,
                    aes(x = pred_md,
                        ymin = pred_pr_lo80, ymax = pred_pr_hi80),
                    color = "#FFD700", width = 0.5, linewidth = 1) +
      geom_point(data = sel, aes(x = pred_md, y = pred_pick_rate),
                 color = "#FFD700", size = 3, shape = 18) +
      annotate("text", x = pred_md, y = sel$pred_pick_rate[1] + 0.5,
               label = paste0("pred: ", round(sel$pred_pick_rate[1], 1), "%"),
               color = "#FFD700", size = 3.5, hjust = 0.5)

    p
  })
}

shinyApp(ui = ui, server = server)
