# MLB Payroll vs Win-Loss % Shiny App

library(shiny)
library(baseballr)
library(ggplot2)
library(dplyr)
library(scales)
library(mlbplotR)

# ── Helper: fetch & merge data ────────────────────────────────────────────────

load_data <- function() {
  
  # --- Standings via MLB Stats API -------------------------------------------
  # Fetch AL (103) and NL (114) separately; comma-separated league_id not supported.
  # standings_raw contains list-columns (nested JSON); extract scalar fields with
  # [[ ]] before any join to avoid Cartesian explosions.
  division_map <- c(
    "200" = "AL West",  "201" = "AL East",  "202" = "AL Central",
    "203" = "NL West",  "204" = "NL East",  "205" = "NL Central"
  )

  yr <- as.integer(format(Sys.Date(), "%Y"))
  standings_raw <- bind_rows(
    mlb_standings(season = yr, standings_type = "regularSeason", league_id = 103),
    mlb_standings(season = yr, standings_type = "regularSeason", league_id = 104)
  )

  # Extract only the scalar columns we need into a plain tibble
  standings <- tibble(
    team_id       = as.integer(standings_raw[["team_records_team_id"]]),
    wins          = as.integer(standings_raw[["team_records_wins"]]),
    losses        = as.integer(standings_raw[["team_records_losses"]]),
    win_pct       = as.numeric(standings_raw[["team_records_winning_percentage"]]),
    division_name = division_map[as.character(standings_raw[["division_id"]])]
  )

  # Get team_abbr from mlbplotR by joining on numeric team_id
  team_lu <- load_mlb_teams() %>%
    filter(!is.na(team_id_num)) %>%
    select(team_abbr, team_id_num)

  standings <- standings %>%
    left_join(team_lu, by = c("team_id" = "team_id_num"))

  # --- Payroll via direct Spotrac scrape -------------------------------------
  # sptrc_league_payrolls() hardcodes column positions that no longer match
  # Spotrac's current table structure, so we scrape directly.
  spotrac_url  <- paste0("https://www.spotrac.com/mlb/payroll/", yr, "/")
  spotrac_tbl  <- rvest::read_html(spotrac_url) %>%
    rvest::html_elements("table") %>%
    .[[1]] %>%
    rvest::html_table() %>%
    janitor::clean_names()

  payroll <- spotrac_tbl %>%
    filter(!is.na(rank), rank > 0) %>%
    transmute(
      # team cell: "ABB\nFull Team Name\t..." — first token before \n is abbr
      team_abbr = trimws(gsub("\n.*", "", team)),
      payroll_m = as.numeric(gsub("[$,]", "", total_payroll_allocations)) / 1e6
    ) %>%
    filter(!is.na(payroll_m), nchar(team_abbr) > 0) %>%
    # Spotrac uses ARI/CHW; mlbplotR canonical abbrs are AZ/CWS
    mutate(team_abbr = recode(team_abbr, ARI = "AZ", CHW = "CWS"))

  # --- Merge standings + payroll on team_abbr ---------------------------------
  merged <- standings %>%
    inner_join(
      payroll %>% select(team_abbr, payroll_m),
      by = "team_abbr"
    ) %>%
    filter(!is.na(payroll_m), !is.na(win_pct))

  merged
}

# ── UI ────────────────────────────────────────────────────────────────────────

ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Bebas+Neue&family=IBM+Plex+Mono:wght@400;600&display=swap');

      body {
        background-color: #0d1117;
        color: #e6edf3;
        font-family: 'IBM Plex Mono', monospace;
        margin: 0;
        padding: 20px 30px;
      }
      h2 {
        font-family: 'Bebas Neue', sans-serif;
        font-size: 2.6rem;
        letter-spacing: 0.08em;
        color: #f0f6fc;
        margin-bottom: 0;
      }
      .subtitle {
        color: #8b949e;
        font-size: 0.78rem;
        margin-top: 4px;
        margin-bottom: 24px;
        letter-spacing: 0.04em;
      }
      .well {
        background-color: #161b22;
        border: 1px solid #30363d;
        border-radius: 8px;
        padding: 18px;
      }
      .btn-primary {
        background-color: #238636;
        border-color: #238636;
        font-family: 'IBM Plex Mono', monospace;
        font-size: 0.82rem;
        letter-spacing: 0.04em;
        padding: 8px 20px;
        border-radius: 6px;
      }
      .btn-primary:hover { background-color: #2ea043; border-color: #2ea043; }
      #status_msg {
        font-size: 0.78rem;
        color: #8b949e;
        margin-top: 10px;
        min-height: 18px;
      }
      .lm-box {
        background-color: #161b22;
        border: 1px solid #30363d;
        border-radius: 8px;
        padding: 16px 20px;
        margin-top: 20px;
      }
      .lm-box h4 {
        font-family: 'Bebas Neue', sans-serif;
        font-size: 2rem;
        letter-spacing: 0.06em;
        color: #58a6ff;
        margin-top: 0;
        margin-bottom: 12px;
      }
      pre {
        background-color: #0d1117 !important;
        border: 1px solid #30363d;
        color: #c9d1d9;
        font-family: 'IBM Plex Mono', monospace;
        font-size: 1.1rem;
        border-radius: 6px;
        padding: 14px;
        overflow-x: auto;
        white-space: pre-wrap;
      }
      .stat-row {
        display: flex;
        gap: 20px;
        margin-bottom: 14px;
        flex-wrap: wrap;
      }
      .stat-chip {
        background: #21262d;
        border: 1px solid #30363d;
        border-radius: 20px;
        padding: 8px 18px;
        font-size: 1.1rem;
        color: #c9d1d9;
      }
      .stat-chip span { color: #58a6ff; font-weight: 600; }
      .plot-container {
        background: #161b22;
        border: 1px solid #30363d;
        border-radius: 8px;
        padding: 4px;
      }
    "))
  ),

  h2("MLB PAYROLL vs WIN-LOSS %"),
  div(class = "subtitle",
      paste0("Live data via baseballr  ·  ", format(Sys.Date(), "%B %d, %Y"))),

  fluidRow(
    column(3,
      div(class = "well",
        selectInput("season_yr", "Season",
                    choices = 2021:as.integer(format(Sys.Date(), "%Y")),
                    selected = as.integer(format(Sys.Date(), "%Y"))),
        checkboxGroupInput("divisions", "Show Divisions",
          choices = c("AL East","AL Central","AL West",
                      "NL East","NL Central","NL West"),
          selected = c("AL East","AL Central","AL West",
                       "NL East","NL Central","NL West")),
        actionButton("refresh", "↻  Refresh Data", class = "btn-primary"),
        div(id = "status_msg", textOutput("status"))
      )
    ),
    column(9,
      div(class = "plot-container",
        plotOutput("payroll_plot", height = "500px")
      ),
      div(class = "lm-box",
        h4("Linear Model: Win% ~ Payroll"),
        div(class = "stat-row",
          div(class = "stat-chip", "R²: ", tags$span(textOutput("r2", inline=TRUE))),
          div(class = "stat-chip", "p-value: ", tags$span(textOutput("pval", inline=TRUE))),
          div(class = "stat-chip", "n teams: ", tags$span(textOutput("nteams", inline=TRUE)))
        ),
        div(style = "color: #8b949e; font-size: 1rem; margin-bottom: 14px;",
          textOutput("r2_interp")
        ),
        verbatimTextOutput("lm_summary")
      )
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  rv <- reactiveValues(data = NULL, error = NULL, loading = FALSE)

  # Load on startup
  observe({
    rv$loading <- TRUE
    rv$error   <- NULL
    tryCatch({
      rv$data <- load_data()
    }, error = function(e) {
      msg <- paste(conditionMessage(e), collapse = " ")[[1]]
      message("[load_data error] ", msg)
      rv$error <- msg
    })
    rv$loading <- FALSE
  })

  # Reload on button press
  observeEvent(input$refresh, {
    rv$loading <- TRUE
    rv$error   <- NULL
    tryCatch({
      rv$data <- load_data()
    }, error = function(e) {
      msg <- paste(conditionMessage(e), collapse = " ")[[1]]
      message("[load_data error] ", msg)
      rv$error <- msg
    })
    rv$loading <- FALSE
  })

  output$status <- renderText({
    if (rv$loading) "Loading data…"
    else if (!is.null(rv$error)) paste("Error:", rv$error)
    else if (!is.null(rv$data)) paste(nrow(rv$data), "teams loaded")
    else ""
  })

  # Filtered data
  filtered <- reactive({
    req(rv$data)
    rv$data %>% filter(division_name %in% input$divisions)
  })

  # Linear model
  mod <- reactive({
    df <- filtered()
    req(nrow(df) >= 3)
    lm(win_pct ~ payroll_m, data = df)
  })

  # ── Plot ──────────────────────────────────────────────────────────────────
  output$payroll_plot <- renderPlot({
    tryCatch({
    df  <- filtered()
    fit <- mod()

    # Regression line data
    x_range <- range(df$payroll_m, na.rm = TRUE)
    pred_df  <- data.frame(payroll_m = seq(x_range[1], x_range[2], length.out = 120))
    pred_df$win_pct <- predict(fit, pred_df)

    ggplot(df, aes(x = payroll_m, y = win_pct)) +
      # Regression ribbon
      geom_ribbon(
        data = pred_df,
        aes(x = payroll_m, ymin = win_pct - 0.04, ymax = win_pct + 0.04),
        fill  = "#58a6ff",
        alpha = 0.12,
        inherit.aes = FALSE
      ) +
      # Regression line
      geom_line(
        data  = pred_df,
        aes(x = payroll_m, y = win_pct),
        color = "#58a6ff",
        linewidth = 1.1,
        linetype  = "solid",
        inherit.aes = FALSE
      ) +
      # Team logos  (mlbplotR)
      geom_mlb_logos(
        aes(team_abbr = team_abbr),
        width  = 0.055,
        alpha  = 0.92
      ) +
      scale_x_continuous(
        labels = label_dollar(prefix = "$", suffix = "M"),
        expand = expansion(mult = c(0.05, 0.05))
      ) +
      scale_y_continuous(
        labels = percent_format(accuracy = 1),
        limits = c(
          max(0,   min(df$win_pct, na.rm=TRUE) - 0.05),
          min(1.0, max(df$win_pct, na.rm=TRUE) + 0.06)
        )
      ) +
      labs(
        x = "Payroll (Millions of $)",
        y = "Win Percentage",
        title    = NULL,
        subtitle = NULL
      ) +
      theme_minimal(base_family = "mono") +
      theme(
        plot.background  = element_rect(fill = "#161b22", color = NA),
        panel.background = element_rect(fill = "#161b22", color = NA),
        panel.grid.major = element_line(color = "#21262d", linewidth = 0.5),
        panel.grid.minor = element_line(color = "#161b22", linewidth = 0.3),
        axis.text        = element_text(color = "#8b949e", size = 10),
        axis.title       = element_text(color = "#c9d1d9", size = 15),
        plot.margin      = margin(16, 20, 16, 20)
      )
    }, error = function(e) {
      plot(0, type = "n", xlim = c(0,1), ylim = c(0,1), axes = FALSE, xlab = "", ylab = "",
           bg = "#161b22")
      rect(par("usr")[1], par("usr")[3], par("usr")[2], par("usr")[4], col = "#161b22", border = NA)
      text(0.5, 0.5, paste("Plot error:\n", conditionMessage(e)),
           col = "#e06c75", cex = 1.1, family = "mono")
    })
  }, bg = "#161b22")

  # ── LM summary outputs ────────────────────────────────────────────────────
  output$r2 <- renderText({
    sprintf("%.3f", summary(mod())$r.squared)
  })

  output$r2_interp <- renderText({
    r2  <- summary(mod())$r.squared
    pct <- sprintf("%.1f%%", r2 * 100)
    paste0("Payroll explains ", pct, " of win% variance this season — ",
           if (r2 < 0.05) "essentially no relationship."
           else if (r2 < 0.15) "a very weak relationship."
           else if (r2 < 0.30) "a moderate relationship."
           else "a meaningful relationship.")
  })

  output$pval <- renderText({
    p <- summary(mod())$coefficients[2, 4]
    if (p < 0.001) "< 0.001" else sprintf("%.3f", p)
  })

  output$nteams <- renderText({
    nrow(filtered())
  })

  output$lm_summary <- renderPrint({
    summary(mod())
  })
}

shinyApp(ui, server)
