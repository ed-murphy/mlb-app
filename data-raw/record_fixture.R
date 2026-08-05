#!/usr/bin/env Rscript
# Record the Spotrac payroll table as a test fixture.
#
# Only the <table> element is saved, since that is what parse_payroll_table()
# consumes. Re-record when Spotrac changes its markup and the canary fails:
#
#   Rscript data-raw/record_fixture.R 2024

for (f in list.files("R", pattern = "[.][Rr]$", full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
yr <- if (length(args)) as.integer(args[1]) else current_season() - 1L

url <- paste0("https://www.spotrac.com/mlb/payroll/", yr, "/")
message("Recording ", url)

tbl <- httr2::request(url) |>
  httr2::req_user_agent("mlb-app (https://github.com/ed-murphy/mlb-app)") |>
  httr2::req_timeout(30) |>
  httr2::req_retry(max_tries = 3) |>
  httr2::req_perform() |>
  httr2::resp_body_html() |>
  rvest::html_elements("table") |>
  (\(x) x[[1]])()

dest_dir <- "tests/testthat/fixtures"
dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
dest <- file.path(dest_dir, sprintf("spotrac-%d-table.html", yr))

xml2::write_html(tbl, dest)
message("Wrote ", dest, " (", round(file.size(dest) / 1024), " KB)")

# Confirm the fixture still parses to a full league.
# read_html() returns the document, so select the <table> before html_table();
# passing the document yields a *list* of tables.
parsed <- parse_payroll_table(
  rvest::html_table(rvest::html_element(rvest::read_html(dest), "table"))
)
message("Parsed ", nrow(parsed), " teams; payroll $",
        sprintf("%.0f", min(parsed$payroll_m)), "M-$",
        sprintf("%.0f", max(parsed$payroll_m)), "M")
