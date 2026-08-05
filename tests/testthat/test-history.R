test_that("the committed history covers every season with a full league", {
  h <- history_or_skip()

  per_season <- as.data.frame(table(h$season))
  expect_true(all(per_season$Freq == 30),
              info = paste("seasons without 30 teams:",
                           paste(per_season$Var1[per_season$Freq != 30],
                                 collapse = ", ")))

  expect_gte(min(h$season), FIRST_SEASON)
  # Only completed seasons belong in the committed file.
  expect_lt(max(h$season), current_season())
  # No gaps.
  expect_setequal(unique(h$season), seq(min(h$season), max(h$season)))
})

test_that("history values are in plausible ranges", {
  h <- history_or_skip()

  expect_true(all(h$payroll_m > 10 & h$payroll_m < 600))
  expect_true(all(h$win_pct > 0.2 & h$win_pct < 0.8))
  expect_true(all(h$wins + h$losses == h$games))
  expect_false(any(is.na(h$payroll_m)))
  expect_false(any(is.na(h$win_pct)))
})

test_that("history uses canonical team abbreviations only", {
  h <- history_or_skip()
  canon <- mlbplotR::load_mlb_teams()
  canon <- canon$team_abbr[!is.na(canon$team_id_num)]

  # Every season should carry the whole league under canonical codes; a stray
  # OAK or FLA here means the crosswalk regressed.
  expect_true(all(h$team_abbr %in% canon),
              info = paste("non-canonical:",
                           paste(setdiff(h$team_abbr, canon), collapse = ", ")))
})

test_that("payroll_pct_avg averages to 100 within each season", {
  h <- history_or_skip()
  means <- tapply(h$payroll_pct_avg, h$season, mean)
  expect_true(all(abs(means - 100) < 0.01))
})

test_that("load_season serves completed seasons from history without network", {
  h <- history_or_skip()
  yr <- max(h$season)

  # fetch_* would error if called; this passes only if the CSV path is used.
  local_stub("fetch_payroll", function(...) stop("network call attempted"))
  local_stub("fetch_standings", function(...) stop("network call attempted"))

  got <- load_season(yr, history = h)
  expect_equal(nrow(got), 30)
  expect_true(all(got$season == yr))
})

test_that("seasons before the Spotrac floor are rejected with a clear error", {
  expect_error(load_season(FIRST_SEASON - 1, history = NULL),
               "incomplete before")
})

test_that("available_seasons spans the floor to the current year", {
  seasons <- available_seasons(as.Date("2026-08-04"))
  expect_equal(max(seasons), 2026)
  expect_equal(min(seasons), FIRST_SEASON)
  # Newest first, for the dropdown.
  expect_equal(seasons[1], 2026)
})

test_that("merge_season warns when a team fails to match", {
  standings <- tibble::tibble(
    team_id = 1:3, wins = c(90L, 80L, 70L), losses = c(72L, 82L, 92L),
    team_abbr = c("NYY", "BOS", "ATH"), games = 162L,
    win_pct = c(90, 80, 70) / 162
  )
  payroll <- tibble::tibble(team_abbr = c("NYY", "BOS"),
                            payroll_m = c(300, 200))

  expect_warning(merged <- merge_season(standings, payroll, 2024), "ATH")
  expect_equal(nrow(merged), 2)
})

test_that("with_cache re-runs only after the ttl expires", {
  calls <- 0
  f <- function() {
    calls <<- calls + 1
    calls
  }
  key <- paste0("test-", as.integer(runif(1, 1, 1e6)))

  expect_equal(with_cache(key, ttl = 60, f), 1)
  expect_equal(with_cache(key, ttl = 60, f), 1)  # served from cache
  expect_equal(calls, 1)

  expect_equal(with_cache(key, ttl = -1, f), 2)  # expired, recomputed
  expect_equal(calls, 2)
})
