# Reactive wiring that is worth testing on its own, kept out of app.R so it can
# be exercised with shiny::testServer() without standing up the whole UI.

#' Build the season-data reactive.
#'
#' Deliberately a single eventReactive over both triggers. The earlier version
#' paired a bare observe() (which took an implicit dependency on the season
#' input) with an observeEvent() on the same input, so every season change
#' fetched twice.
#'
#' @param input   The Shiny input object.
#' @param history Committed season history, or NULL to always fetch live.
#' @return A reactive returning list(ok = TRUE, data = <tbl>) or
#'   list(ok = FALSE, msg = <character>).
season_data_reactive <- function(input, history) {
  shiny::eventReactive(
    list(input$season_yr, input$refresh),
    {
      yr <- as.integer(input$season_yr)
      # Refresh should genuinely re-fetch the live season rather than
      # re-reading the bundled history.
      refreshed <- isTRUE(input$refresh > 0)
      hist <- if (refreshed && yr == current_season()) NULL else history

      shiny::withProgress(message = paste("Loading", yr, "…"), value = 0.4, {
        tryCatch(
          list(ok = TRUE, data = load_season(yr, history = hist)),
          error = function(e) list(ok = FALSE, msg = conditionMessage(e))
        )
      })
    },
    ignoreNULL = FALSE
  )
}

#' The single team nearest a hover position, or NULL when nothing is close.
#'
#' Split out of app.R so the hover behaviour can be tested without a browser.
#'
#' @param df    Season table.
#' @param hover A Shiny hover input (NULL when the pointer is off the plot).
#' @param xvar  Column plotted on the x axis.
#' @param threshold Maximum distance in pixels to count as a hit.
hover_target <- function(df, hover, xvar = "payroll_m", threshold = 26) {
  if (is.null(df) || is.null(hover)) return(NULL)

  hits <- shiny::nearPoints(
    as.data.frame(df), hover,
    xvar = xvar, yvar = "win_pct",
    threshold = threshold, maxpoints = 1
  )
  if (nrow(hits) == 0) return(NULL)
  hits[1, ]
}

#' Season table, or NULL when the load failed or no games have been played.
usable_season <- function(res) {
  if (!isTRUE(res$ok)) return(NULL)
  df <- res$data
  if (is.null(df) || nrow(df) == 0 || all(is.na(df$win_pct))) return(NULL)
  df
}
