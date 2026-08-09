# A small deterministic season: win% is an exact linear function of payroll
# plus a known wobble, so the expected statistics can be reasoned about.
fake_season <- function(n = 30, slope = 0.0008, noise = 0) {
  payroll <- seq(60, 350, length.out = n)
  set.seed(42)
  wp <- 0.42 + slope * (payroll - mean(payroll)) +
    if (noise > 0) stats::rnorm(n, sd = noise) else 0
  tibble::tibble(
    season          = 2024L,
    team_abbr       = sprintf("T%02d", seq_len(n)),
    wins            = round(wp * 162),
    losses          = 162 - round(wp * 162),
    games           = 162L,
    win_pct         = wp,
    payroll_m       = payroll,
    payroll_pct_avg = payroll / mean(payroll) * 100
  )
}

test_that("a perfectly linear season yields R-squared of 1", {
  fit <- fit_payroll_model(fake_season())
  st  <- model_stats(fit, fake_season())

  expect_equal(st$r_squared, 1, tolerance = 1e-8)
  expect_equal(st$n, 30)
  expect_gt(st$slope, 0)
})

test_that("fitting needs at least three teams", {
  expect_null(fit_payroll_model(fake_season(n = 2)))
  expect_null(model_stats(NULL, fake_season(n = 2)))
})

test_that("the confidence band is a real interval, not a fixed-width ribbon", {
  df <- fake_season(noise = 0.04)
  fit <- fit_payroll_model(df)
  band <- prediction_band(fit, df)

  expect_true(all(band$band_lo < band$band_hi))
  expect_true(all(band$band_lo <= band$band_y & band$band_y <= band$band_hi))

  # A regression CI is narrowest at the mean of x and widens toward the
  # extremes. The old hardcoded +/-0.04 ribbon had constant width, which is
  # exactly what this guards against.
  width <- band$band_hi - band$band_lo
  middle <- width[round(length(width) / 2)]
  expect_lt(middle, width[1])
  expect_lt(middle, width[length(width)])
  expect_gt(stats::sd(width), 0)
})

test_that("the band spans the observed payroll range", {
  df <- fake_season()
  band <- prediction_band(fit_payroll_model(df), df)
  expect_equal(min(band$band_x), min(df$payroll_m))
  expect_equal(max(band$band_x), max(df$payroll_m))
})

test_that("residuals sum to zero and rank from best to worst", {
  df  <- fake_season(noise = 0.05)
  fit <- fit_payroll_model(df)
  res <- payroll_residuals(fit, df)

  expect_equal(nrow(res), nrow(df))
  # OLS residuals sum to zero; every team here played 162 games, so the
  # wins-scaled version sums to zero too.
  expect_equal(sum(res$wins_vs_expected), 0, tolerance = 1e-8)
  # Sorted descending, so the first row is the biggest overperformer.
  expect_true(!is.unsorted(rev(res$wins_vs_expected)))
  expect_true(all(res$dollars_per_win > 0))
})

test_that("model handles a season with no games played", {
  df <- fake_season()
  df$win_pct <- NA_real_
  expect_null(fit_payroll_model(df))
})

test_that("teams with non-positive payroll are dropped from the fit", {
  df <- fake_season()
  df$payroll_m[1] <- 0
  fit <- fit_payroll_model(df)
  expect_equal(nrow(stats::model.frame(fit)), nrow(df) - 1)
})

test_that("season_trend returns one row per season", {
  two <- dplyr::bind_rows(
    fake_season(noise = 0.04),
    dplyr::mutate(fake_season(noise = 0.06), season = 2023L)
  )
  tr <- season_trend(two)

  expect_equal(nrow(tr), 2)
  expect_setequal(tr$season, c(2023L, 2024L))
  expect_true(all(tr$r_squared >= 0 & tr$r_squared <= 1))
  expect_true(all(tr$n == 30))
})

test_that("interpret_r2 and format_p cover their boundaries", {
  expect_match(interpret_r2(0.01), "essentially no")
  expect_match(interpret_r2(0.10), "very weak")
  expect_match(interpret_r2(0.20), "moderate")
  expect_match(interpret_r2(0.50), "meaningful")
  expect_match(interpret_r2(NA_real_), "not enough data")

  expect_equal(format_p(0.0001), "< 0.001")
  expect_equal(format_p(0.037), "0.037")
  expect_equal(format_p(NA), "--")
})

test_that("interpret_rho covers its boundaries and handles sign", {
  expect_equal(interpret_rho(0.10), "barely")
  expect_equal(interpret_rho(0.30), "loosely")
  expect_equal(interpret_rho(0.50), "moderately")
  expect_equal(interpret_rho(0.70), "closely")
  expect_equal(interpret_rho(0.90), "very closely")
  expect_equal(interpret_rho(NA_real_), "indeterminately")

  # Strength, not direction: a strong negative reads as strong.
  expect_equal(interpret_rho(-0.85), "very closely")
})

test_that("format_p_label keeps the operator inside the label", {
  expect_equal(format_p_label(0.0001), "p < 0.001")
  expect_equal(format_p_label(0.037), "p = 0.037")
  expect_equal(format_p_label(NA), "p unavailable")
})
