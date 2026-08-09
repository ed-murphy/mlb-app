#!/usr/bin/env Rscript
# Scrape canary: proves the live Spotrac + MLB Stats API path still works.
#
# The app's fragile dependency is Spotrac's HTML layout. This runs on a
# schedule so a layout change surfaces as a failed CI run rather than as a
# broken chart for whoever opens the app next.
#
#   Rscript tools/canary.R [season]

for (f in list.files("R", pattern = "[.][Rr]$", full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
yr <- if (length(args)) as.integer(args[1]) else current_season()

state <- new.env(parent = emptyenv())
state$problems <- character(0)
note <- function(...) state$problems <- c(state$problems, paste0(...))

message("Canary: checking season ", yr)

payroll <- tryCatch(
  fetch_payroll(yr, timeout = 30, max_tries = 4),
  error = function(e) {
    note("fetch_payroll(", yr, ") failed: ", conditionMessage(e))
    NULL
  }
)

if (!is.null(payroll)) {
  message("  payroll rows: ", nrow(payroll))
  if (nrow(payroll) != 30) {
    note("Expected 30 payroll rows, got ", nrow(payroll), ".")
  }
  if (any(payroll$payroll_m <= 0)) {
    note("Some teams have non-positive payroll.")
  }

  canon <- mlbplotR::load_mlb_teams()
  canon <- canon$team_abbr[!is.na(canon$team_id_num)]
  unknown <- setdiff(payroll$team_abbr, canon)
  if (length(unknown)) {
    note("Unrecognised team codes (crosswalk needs updating): ",
         paste(sort(unknown), collapse = ", "), ".")
  }
}

standings <- tryCatch(fetch_standings(yr), error = function(e) {
  note("fetch_standings(", yr, ") failed: ", conditionMessage(e))
  NULL
})

if (!is.null(standings)) {
  message("  standings rows: ", nrow(standings))
  if (nrow(standings) != 30) {
    note("Expected 30 standings rows, got ", nrow(standings), ".")
  }
}

if (!is.null(payroll) && !is.null(standings)) {
  merged <- withCallingHandlers(
    merge_season(standings, payroll, yr),
    warning = function(w) {
      note("merge_season warned: ", conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  message("  merged rows: ", nrow(merged))
  if (nrow(merged) != 30) {
    note("Merge produced ", nrow(merged), " rows, expected 30.")
  }
}

if (length(state$problems)) {
  message("\nCANARY FAILED:")
  for (p in state$problems) message("  - ", p)
  quit(status = 1)
}

message("\nCanary OK: ", yr, " fetches and merges to a full 30-team league.")
