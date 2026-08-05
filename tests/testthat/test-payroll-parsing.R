test_that("the recorded Spotrac table parses to a full 30-team league", {
  parsed <- parse_payroll_table(read_fixture_table("spotrac-2024-table.html"))

  expect_equal(nrow(parsed), 30)
  expect_named(parsed, c("team_abbr", "payroll_m"))
  expect_true(all(parsed$payroll_m > 0))
  # The league-total footer row must not survive parsing.
  expect_lt(max(parsed$payroll_m), 1000)
})

test_that("parsed abbreviations are all canonical mlbplotR codes", {
  parsed <- parse_payroll_table(read_fixture_table("spotrac-2024-table.html"))
  canon <- mlbplotR::load_mlb_teams()
  canon <- canon$team_abbr[!is.na(canon$team_id_num)]

  expect_setequal(parsed$team_abbr, canon)
})

test_that("the crosswalk maps relocated franchises onto canonical codes", {
  # These are the codes that were silently dropped by the join before the
  # crosswalk existed: OAK affects every season through 2024, FLA 2008-2011.
  expect_equal(canonical_abbr("OAK"), "ATH")
  expect_equal(canonical_abbr("FLA"), "MIA")
  expect_equal(canonical_abbr("ARI"), "AZ")
  expect_equal(canonical_abbr("CHW"), "CWS")
  # Codes that already match are passed through untouched.
  expect_equal(canonical_abbr(c("NYY", "BOS")), c("NYY", "BOS"))
  expect_equal(canonical_abbr(character(0)), character(0))
})

test_that("a table missing the payroll column fails loudly", {
  bad <- data.frame(Rank = 1, Team = "NYY", Record = "94-68")
  expect_error(parse_payroll_table(bad), "missing expected column")
})

test_that("a table with no usable rows fails rather than returning empty", {
  empty <- data.frame(
    Team = "League Total",
    `Total Payroll Allocations` = "$5,000,000,000",
    check.names = FALSE
  )
  # "League Total" is not a 2-3 letter code, so nothing survives the filter.
  expect_error(parse_payroll_table(empty), "zero payroll rows")
})

test_that("payroll values are converted from dollars to millions", {
  one <- data.frame(
    Team = "NYY\n\t\tNYY",
    `Total Payroll Allocations` = "$315,866,982",
    check.names = FALSE
  )
  parsed <- parse_payroll_table(one)
  expect_equal(parsed$team_abbr, "NYY")
  expect_equal(parsed$payroll_m, 315.866982, tolerance = 1e-6)
})
