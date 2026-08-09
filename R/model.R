# Statistics layer: the payroll -> win% model and the summaries derived from it.

#' Fit win% against payroll for a single season.
#'
#' @param df A season table from load_season().
#' @param x  Column holding the predictor.
fit_payroll_model <- function(df, x = "payroll_m") {
  stopifnot(x %in% names(df))
  d <- df[!is.na(df$win_pct) & !is.na(df[[x]]) & df[[x]] > 0, , drop = FALSE]
  if (nrow(d) < 3) return(NULL)

  d$.x <- d[[x]]
  stats::lm(win_pct ~ .x, data = d)
}

#' Scalar summaries of a fitted model, plus the rank correlation.
#'
#' Spearman is reported alongside Pearson because the relationship is plausibly
#' monotone without being linear, and because it is far less sensitive to the
#' one or two enormous payrolls that dominate a 30-point fit.
model_stats <- function(fit, df, x = "payroll_m") {
  if (is.null(fit)) return(NULL)
  s <- summary(fit)

  d <- stats::model.frame(fit)
  spearman <- suppressWarnings(
    stats::cor.test(d$.x, d$win_pct, method = "spearman")
  )

  list(
    r_squared    = s$r.squared,
    p_value      = s$coefficients[2, 4],
    slope        = stats::coef(fit)[[2]],
    n            = nrow(d),
    spearman_rho = unname(spearman$estimate),
    spearman_p   = spearman$p.value
  )
}

#' Prediction line with a real confidence band.
#'
#' The band is `predict(interval = "confidence")`, not a fixed-width ribbon --
#' it narrows where the data is dense and widens at the extremes, which is the
#' whole point of drawing it.
prediction_band <- function(fit, df, x = "payroll_m", n = 120, level = 0.95) {
  if (is.null(fit)) return(NULL)
  rng <- range(df[[x]][df[[x]] > 0], na.rm = TRUE)
  grid <- seq(rng[1], rng[2], length.out = n)

  ci <- stats::predict(fit, data.frame(.x = grid),
                       interval = "confidence", level = level)

  # Deliberately not named `fit`/`x`: these columns get referenced inside
  # aes(), where they would shadow the caller's arguments of the same name.
  data.frame(
    band_x  = grid,
    band_y  = ci[, "fit"],
    band_lo = ci[, "lwr"],
    band_hi = ci[, "upr"]
  )
}

#' Teams ranked by wins above or below what their payroll predicts.
#'
#' Residuals are the readable takeaway from the model: a team 0.06 above the
#' line won about 10 more games than its spending implied.
payroll_residuals <- function(fit, df, x = "payroll_m") {
  if (is.null(fit)) return(NULL)

  keep <- !is.na(df$win_pct) & !is.na(df[[x]]) & df[[x]] > 0
  d <- df[keep, , drop = FALSE]
  d$predicted <- stats::fitted(fit)
  d$residual  <- stats::residuals(fit)

  d$wins_vs_expected <- d$residual * d$games
  # Total payroll divided by wins actually delivered.
  d$dollars_per_win <- ifelse(d$wins > 0, d$payroll_m / d$wins, NA_real_)

  out <- d[order(-d$wins_vs_expected),
           c("team_abbr", "wins", "losses", "win_pct", "payroll_m",
             "predicted", "wins_vs_expected", "dollars_per_win")]
  tibble::as_tibble(out)
}

#' One row per season: how strongly payroll tracked winning that year.
#'
#' A single season's R-squared on 30 teams is noisy enough to flip sign-of-story
#' year to year; the trend across seasons is the more defensible claim.
season_trend <- function(all_seasons, x = "payroll_m") {
  if (is.null(all_seasons) || nrow(all_seasons) == 0) return(NULL)

  seasons <- sort(unique(all_seasons$season))
  rows <- lapply(seasons, function(yr) {
    d <- all_seasons[all_seasons$season == yr, , drop = FALSE]
    fit <- fit_payroll_model(d, x = x)
    st <- model_stats(fit, d, x = x)
    if (is.null(st)) return(NULL)
    data.frame(
      season       = yr,
      r_squared    = st$r_squared,
      p_value      = st$p_value,
      spearman_rho = st$spearman_rho,
      n            = st$n
    )
  })

  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(NULL)
  tibble::as_tibble(do.call(rbind, rows))
}

#' Plain-language reading of an R-squared value.
interpret_r2 <- function(r2) {
  if (is.na(r2)) return("not enough data to judge.")
  if (r2 < 0.05) "essentially no relationship."
  else if (r2 < 0.15) "a very weak relationship."
  else if (r2 < 0.30) "a moderate relationship."
  else "a meaningful relationship."
}

#' Plain-language reading of a Spearman rank correlation.
#'
#' Returns an adverb that reads naturally *before* the verb ("they <x> agree").
#' Placing it after produces "they agree barely", which is awkward.
#' Describes strength only, so a strong negative reads as strong.
interpret_rho <- function(rho) {
  if (is.na(rho)) return("indeterminately")
  a <- abs(rho)
  if (a < 0.2) "barely"
  else if (a < 0.4) "loosely"
  else if (a < 0.6) "moderately"
  else if (a < 0.8) "closely"
  else "very closely"
}

#' Format a p-value for display.
format_p <- function(p) {
  if (is.null(p) || is.na(p)) "--"
  else if (p < 0.001) "< 0.001"
  else sprintf("%.3f", p)
}

#' Format a p-value with its symbol, for use mid-sentence.
#'
#' "p 0.037" reads badly, and "p = < 0.001" is worse; the comparison operator
#' has to move inside.
format_p_label <- function(p) {
  if (is.null(p) || is.na(p)) "p unavailable"
  else if (p < 0.001) "p < 0.001"
  else sprintf("p = %.3f", p)
}
