# MLB Payroll vs Win-Loss % — Shiny app
#
# Helper code lives in R/ (data.R, model.R, theme.R, plots.R) and is sourced
# automatically by Shiny. Styles live in www/styles.css.

library(shiny)
library(dplyr)
library(ggplot2)

# Completed seasons ship with the app, so startup does no network work.
HISTORY <- read_history()

# ── UI ────────────────────────────────────────────────────────────────────────

ui <- fluidPage(
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$title("MLB Payroll vs Win-Loss %")
  ),

  h2("MLB PAYROLL vs WIN-LOSS %"),
  div(
    class = "subtitle",
    sprintf("Standings via MLB Stats API · payroll via Spotrac · %s",
            format(Sys.Date(), "%B %d, %Y")),
    tags$span(" · "),
    tags$a(href = "https://github.com/ed-murphy/mlb-app", target = "_blank",
           rel = "noopener", "GitHub")
  ),

  fluidRow(
    column(
      3,
      div(
        class = "well",
        selectInput("season_yr", "Season",
                    choices  = available_seasons(),
                    selected = current_season()),
        radioButtons(
          "payroll_measure", "Payroll measure",
          choices = c("Dollars ($M)"        = "payroll_m",
                      "% of league average" = "payroll_pct_avg"),
          selected = "payroll_m"
        ),
        checkboxInput("log_x", "Log scale payroll", value = FALSE),
        actionButton("refresh", "↻  Refresh Data", class = "btn-primary"),
        div(id = "status_msg", uiOutput("status"))
      ),
      div(
        class = "card",
        h4("Read This First"),
        div(
          class = "note",
          "Payroll is Spotrac's total allocation, not cash actually paid out. ",
          "Thirty teams is a small sample: a single season's R² moves around ",
          "a lot, and a positive fit is not evidence that spending ",
          tags$em("causes"), " winning."
        )
      )
    ),

    column(
      9,
      tabsetPanel(
        id = "tabs",

        tabPanel(
          "Season",
          div(
            class = "plot-container hover-host",
            style = "margin-top:12px;",
            # Hover tooltips come from Shiny's own coordmap rather than an
            # interactive-graphics package, so this adds no new dependency.
            plotOutput(
              "payroll_plot", height = "480px",
              hover = hoverOpts("payroll_hover", delay = 60,
                                delayType = "debounce")
            ),
            uiOutput("payroll_hover_tip")
          ),
          div(
            class = "card",
            h4("Linear Model: Win% ~ Payroll"),
            div(class = "stat-row",
                div(class = "stat-chip", "R²: ",
                    tags$span(textOutput("r2", inline = TRUE))),
                div(class = "stat-chip", "p-value: ",
                    tags$span(textOutput("pval", inline = TRUE))),
                div(class = "stat-chip", "Spearman ρ: ",
                    tags$span(textOutput("rho", inline = TRUE))),
                div(class = "stat-chip", "n teams: ",
                    tags$span(textOutput("nteams", inline = TRUE)))),
            div(class = "note", textOutput("r2_interp")),
            verbatimTextOutput("lm_summary")
          )
        ),

        tabPanel(
          "Payroll Efficiency",
          div(class = "card",
              div(class = "note", textOutput("resid_blurb"))),
          div(class = "plot-container",
              plotOutput("resid_plot", height = "560px")),
          div(class = "card",
              h4("Full Table"),
              div(class = "table-wrap", uiOutput("resid_table")))
        ),

        tabPanel(
          "Across Seasons",
          div(class = "plot-container",
              style = "margin-top:12px;",
              plotOutput("trend_plot", height = "420px")),
          div(class = "card",
              h4("What This Shows"),
              div(class = "note", textOutput("trend_blurb")))
        )
      )
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  # One event source for both the season selector and the refresh button, so a
  # season change triggers exactly one load. See R/server_logic.R.
  season_data <- season_data_reactive(input, HISTORY)

  filtered <- reactive(usable_season(season_data()))

  measure <- reactive(input$payroll_measure %||% "payroll_m")

  fit <- reactive({
    df <- filtered()
    if (is.null(df)) return(NULL)
    fit_payroll_model(df, x = measure(), log_x = isTRUE(input$log_x))
  })

  stats_now <- reactive(model_stats(fit(), filtered(), x = measure()))

  output$status <- renderUI({
    res <- season_data()
    if (!isTRUE(res$ok)) {
      return(span(class = "status-error", paste("Error:", res$msg)))
    }
    if (is.null(filtered())) {
      return(span(sprintf("%s season has not started yet — no games played.",
                          input$season_yr)))
    }
    bundled <- !is.null(HISTORY) &&
      as.integer(input$season_yr) %in% HISTORY$season
    src <- if (bundled) "from bundled history" else "fetched live"
    span(sprintf("%d teams · %s", nrow(res$data), src))
  })

  # ── Season tab ────────────────────────────────────────────────────────────
  output$payroll_plot <- renderPlot(
    {
      res <- season_data()
      if (!isTRUE(res$ok)) {
        return(message_plot(paste0("Could not load data.\n\n", res$msg),
                            color = PAL$danger))
      }
      df <- filtered()
      if (is.null(df)) {
        return(message_plot(
          paste0("The ", input$season_yr, " season has not started yet.\n",
                 "Pick an earlier season.")
        ))
      }
      f <- fit()
      band <- prediction_band(f, df, x = measure(), log_x = isTRUE(input$log_x))
      plot_payroll_scatter(df, f, band, x = measure(),
                           log_x = isTRUE(input$log_x))
    },
    alt = reactive({
      st <- stats_now()
      if (is.null(st)) {
        return(paste("Scatter plot of payroll against win percentage;",
                     "no data loaded."))
      }
      sprintf(paste("Scatter plot of %s team payroll against win percentage,",
                    "one logo per team, with a fitted regression line and 95%%",
                    "confidence band. R squared is %.3f across %d teams."),
              input$season_yr, st$r_squared, st$n)
    })
  )

  output$payroll_hover_tip <- renderUI({
    df <- filtered()
    hover <- input$payroll_hover
    hit <- hover_target(df, hover, xvar = measure())
    if (is.null(hit)) return(NULL)

    # Flip the tooltip to the other side near the right edge so it cannot run
    # off the plot.
    left_pct <- hover$coords_css$x / hover$range$right * 100
    flip <- left_pct > 60
    pos <- sprintf(
      "left:%.0fpx; top:%.0fpx; transform: translate(%s, -50%%);",
      hover$coords_css$x, hover$coords_css$y,
      if (flip) "-105%" else "5%"
    )

    div(
      class = "hover-tip", style = pos,
      div(class = "hover-tip-team", hit$team_abbr),
      div(sprintf("%d-%d  (%.3f)", hit$wins, hit$losses, hit$win_pct)),
      div(sprintf("$%.1fM  ·  %.0f%% of avg", hit$payroll_m,
                  hit$payroll_pct_avg))
    )
  })

  output$r2 <- renderText({
    st <- stats_now()
    if (is.null(st)) "--" else sprintf("%.3f", st$r_squared)
  })
  output$pval <- renderText({
    st <- stats_now()
    if (is.null(st)) "--" else format_p(st$p_value)
  })
  output$rho <- renderText({
    st <- stats_now()
    if (is.null(st)) "--" else sprintf("%.3f", st$spearman_rho)
  })
  output$nteams <- renderText({
    st <- stats_now()
    if (is.null(st)) "--" else as.character(st$n)
  })

  output$r2_interp <- renderText({
    st <- stats_now()
    if (is.null(st)) return("Not enough data to fit a model.")
    sprintf(paste("Payroll explains %.1f%% of win%% variance in %s — %s",
                  "Rank correlation (Spearman ρ = %.2f, p %s) is shown",
                  "alongside R² because the relationship need not be linear."),
            st$r_squared * 100, input$season_yr,
            interpret_r2(st$r_squared), st$spearman_rho,
            format_p(st$spearman_p))
  })

  output$lm_summary <- renderPrint({
    f <- fit()
    if (is.null(f)) return(cat("No model — not enough data for this season."))
    summary(f)
  })

  # ── Efficiency tab ────────────────────────────────────────────────────────
  residuals_tbl <- reactive({
    df <- filtered()
    if (is.null(df)) return(NULL)
    payroll_residuals(fit(), df, x = measure())
  })

  output$resid_blurb <- renderText({
    r <- residuals_tbl()
    if (is.null(r) || nrow(r) == 0) return("No data for this season.")
    best <- r[1, ]
    worst <- r[nrow(r), ]
    sprintf(paste("Distance from the regression line, converted to wins.",
                  "In %s, %s beat its payroll prediction by %.0f wins",
                  "($%.2fM per win) and %s fell short by %.0f."),
            input$season_yr, best$team_abbr, best$wins_vs_expected,
            best$dollars_per_win, worst$team_abbr,
            abs(worst$wins_vs_expected))
  })

  output$resid_plot <- renderPlot(
    {
      r <- residuals_tbl()
      if (is.null(r)) return(message_plot("No data for this season."))
      plot_residuals(r)
    },
    alt = reactive({
      sprintf(paste("Diverging bar chart of every team's wins above or below",
                    "the payroll prediction for %s."), input$season_yr)
    })
  )

  output$resid_table <- renderUI({
    r <- residuals_tbl()
    if (is.null(r) || nrow(r) == 0) return(div(class = "note", "No data."))

    header <- tags$tr(lapply(
      c("Team", "W", "L", "Win%", "Payroll", "Predicted win%",
        "Wins vs expected", "$M per win"),
      tags$th
    ))

    rows <- lapply(seq_len(nrow(r)), function(i) {
      x <- r[i, ]
      cls <- if (x$wins_vs_expected >= 0) "pos" else "neg"
      tags$tr(
        tags$td(x$team_abbr),
        tags$td(x$wins), tags$td(x$losses),
        tags$td(sprintf("%.3f", x$win_pct)),
        tags$td(sprintf("$%.0fM", x$payroll_m)),
        tags$td(sprintf("%.3f", x$predicted)),
        tags$td(class = cls, sprintf("%+.1f", x$wins_vs_expected)),
        tags$td(sprintf("%.2f", x$dollars_per_win))
      )
    })

    tags$table(
      class = "mlb-table",
      tags$caption(class = "sr-only-text",
                   paste("Team payroll efficiency for", input$season_yr)),
      tags$thead(header), tags$tbody(rows)
    )
  })

  # ── Across-seasons tab ────────────────────────────────────────────────────
  # Built once per session (and on refresh); the bundled history makes this
  # cheap enough to compute on demand.
  all_seasons <- eventReactive(input$refresh, {
    withProgress(message = "Building season history…", value = 0.5, {
      load_all_seasons(history = HISTORY)
    })
  }, ignoreNULL = FALSE)

  trend <- reactive({
    season_trend(all_seasons(), x = "payroll_m", log_x = isTRUE(input$log_x))
  })

  output$trend_plot <- renderPlot(
    {
      plot_season_trend(trend(), highlight = as.integer(input$season_yr))
    },
    alt = reactive({
      tr <- trend()
      if (is.null(tr)) return("Bar chart of R squared by season; no data.")
      sprintf(paste("Bar chart of the payroll-to-win-percentage R squared for",
                    "each season from %d to %d, averaging %.2f."),
              min(tr$season), max(tr$season), mean(tr$r_squared, na.rm = TRUE))
    })
  )

  output$trend_blurb <- renderText({
    tr <- trend()
    if (is.null(tr) || nrow(tr) == 0) return("No season history available.")
    hi <- tr[which.max(tr$r_squared), ]
    lo <- tr[which.min(tr$r_squared), ]
    sig <- sum(tr$p_value < 0.05, na.rm = TRUE)
    sprintf(paste("Across %d seasons, payroll explains %.1f%% of win%%",
                  "variance on average, ranging from %.1f%% in %d to %.1f%%",
                  "in %d. The fit clears p < 0.05 in %d of %d seasons.",
                  "Payroll matters, but it is a minority of the story in",
                  "every season on record."),
            nrow(tr), mean(tr$r_squared) * 100,
            lo$r_squared * 100, lo$season,
            hi$r_squared * 100, hi$season,
            sig, nrow(tr))
  })
}

shinyApp(ui, server)
