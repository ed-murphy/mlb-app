#!/usr/bin/env Rscript
# Rebuild data/season_teams.csv, the committed history the app reads instead of
# scraping on every page load.
#
# Only completed seasons are written; the in-progress season is always fetched
# live by the app. Run from the project root:
#
#   Rscript data-raw/build_history.R          # completed seasons only
#   Rscript data-raw/build_history.R 2019     # rebuild a single season
#
# CI runs this each November to append the season that just ended.

suppressMessages({
  library(dplyr)
})

for (f in list.files("R", pattern = "[.][Rr]$", full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
last_complete <- current_season() - 1L
seasons <- if (length(args)) {
  as.integer(args)
} else {
  seq(FIRST_SEASON, last_complete)
}

existing <- read_history()

rows <- list()
for (yr in seasons) {
  message("[", yr, "] fetching…")
  got <- tryCatch({
    standings <- fetch_standings(yr)
    payroll   <- fetch_payroll(yr, timeout = 30, max_tries = 4)
    merge_season(standings, payroll, yr)
  }, error = function(e) {
    message("  ! failed: ", conditionMessage(e))
    NULL
  })

  if (!is.null(got)) {
    message("  ok: ", nrow(got), " teams, payroll $",
            sprintf("%.0f", min(got$payroll_m)), "M-$",
            sprintf("%.0f", max(got$payroll_m)), "M")
    rows[[as.character(yr)]] <- got
  }
  Sys.sleep(1)  # be polite to Spotrac
}

fresh <- bind_rows(rows)
if (nrow(fresh) == 0) {
  stop("No seasons fetched; refusing to write an empty history.")
}

combined <- if (is.null(existing)) {
  fresh
} else {
  # Newly fetched seasons replace whatever was previously stored for them.
  bind_rows(filter(existing, !season %in% unique(fresh$season)), fresh)
}

combined <- combined |>
  arrange(season, team_abbr) |>
  mutate(across(c(win_pct, payroll_m, payroll_pct_avg), \(v) round(v, 6)))

# Refuse to write an obviously broken file: every completed season should carry
# all 30 clubs.
short <- combined |> count(season) |> filter(n != 30)
if (nrow(short)) {
  warning("Seasons without 30 teams: ",
          paste(sprintf("%d (n=%d)", short$season, short$n), collapse = ", "))
}

dir.create("data", showWarnings = FALSE)
write.csv(combined, HISTORY_PATH, row.names = FALSE)

message("\nWrote ", HISTORY_PATH, ": ", nrow(combined), " rows, seasons ",
        min(combined$season), "-", max(combined$season))
