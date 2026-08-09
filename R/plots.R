# Chart construction. Each function takes plain data and returns a ggplot, so
# the plots can be rendered and eyeballed outside a running Shiny session.

#' Axis label for whichever payroll measure is in use.
payroll_axis_label <- function(x, log_x = FALSE) {
  base <- if (x == "payroll_pct_avg") {
    "Payroll (% of league average)"
  } else {
    "Payroll (millions of $)"
  }
  if (log_x) paste0(base, " -- log scale") else base
}

#' Scatter of win% against payroll, with team logos and a real 95% CI band.
plot_payroll_scatter <- function(df, fit, band, x = "payroll_m",
                                 log_x = FALSE) {
  df$.x <- df[[x]]

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .x, y = win_pct))

  if (!is.null(band)) {
    p <- p +
      ggplot2::geom_ribbon(
        data = band,
        ggplot2::aes(x = band_x, ymin = band_lo, ymax = band_hi),
        fill = PAL$accent_mark, alpha = 0.15, inherit.aes = FALSE
      ) +
      ggplot2::geom_line(
        data = band,
        ggplot2::aes(x = band_x, y = band_y),
        color = PAL$accent_mark, linewidth = 0.9, inherit.aes = FALSE
      )
  }

  # A .500 reference makes over/under performance readable at a glance.
  p <- p +
    ggplot2::geom_hline(yintercept = 0.5, color = PAL$ink_muted,
                        linetype = "dashed", linewidth = 0.4, alpha = 0.5) +
    mlbplotR::geom_mlb_logos(
      ggplot2::aes(team_abbr = team_abbr), width = 0.055, alpha = 0.95
    ) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(x = payroll_axis_label(x, log_x), y = "Win percentage") +
    theme_mlb()

  x_labels <- if (x == "payroll_pct_avg") {
    scales::label_number(suffix = "%")
  } else {
    scales::label_dollar(suffix = "M")
  }

  p + if (log_x) {
    ggplot2::scale_x_log10(labels = x_labels)
  } else {
    ggplot2::scale_x_continuous(
      labels = x_labels,
      expand = ggplot2::expansion(mult = c(0.06, 0.06))
    )
  }
}

#' Wins above/below what payroll predicted, as a diverging bar chart.
#'
#' Signed data around a meaningful zero, so it gets a two-hue diverging
#' treatment with a neutral baseline rather than a single-hue ramp.
plot_residuals <- function(res, top_n = NULL) {
  if (is.null(res) || nrow(res) == 0) {
    return(message_plot("No residuals to show."))
  }

  d <- res
  if (!is.null(top_n) && nrow(d) > top_n * 2) {
    d <- rbind(utils::head(d, top_n), utils::tail(d, top_n))
  }
  d$team_abbr <- factor(d$team_abbr, levels = rev(d$team_abbr))
  d$side <- ifelse(d$wins_vs_expected >= 0, "over", "under")

  ggplot2::ggplot(d, ggplot2::aes(x = wins_vs_expected, y = team_abbr,
                                  fill = side)) +
    ggplot2::geom_col(width = 0.68) +
    ggplot2::geom_vline(xintercept = 0, color = PAL$ink_muted,
                        linewidth = 0.5) +
    ggplot2::scale_fill_manual(
      values = c(over = PAL$over, under = PAL$under), guide = "none"
    ) +
    ggplot2::scale_x_continuous(
      labels = function(v) sprintf("%+.0f", v),
      expand = ggplot2::expansion(mult = c(0.12, 0.12))
    ) +
    ggplot2::labs(
      x = "Wins above / below the payroll prediction",
      y = NULL,
      caption = paste0(
        "Blue = more wins than payroll predicted · ",
        "orange = fewer. Zero is the regression line."
      )
    ) +
    theme_mlb() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(color = PAL$ink_dim, size = 10)
    )
}

#' How strongly payroll tracked winning, season by season.
#'
#' Single series, so no legend: the title names the measure and the selected
#' season is called out directly.
plot_season_trend <- function(trend, highlight = NULL) {
  if (is.null(trend) || nrow(trend) == 0) {
    return(message_plot("No season history available."))
  }

  trend$is_sel <- if (is.null(highlight)) FALSE else trend$season == highlight
  mean_r2 <- mean(trend$r_squared, na.rm = TRUE)

  p <- ggplot2::ggplot(trend, ggplot2::aes(x = season, y = r_squared)) +
    ggplot2::geom_hline(
      yintercept = mean_r2, color = PAL$ink_muted,
      linetype = "dashed", linewidth = 0.4, alpha = 0.7
    ) +
    ggplot2::geom_col(ggplot2::aes(fill = is_sel), width = 0.68) +
    ggplot2::scale_fill_manual(
      values = c(`TRUE` = PAL$accent_mark, `FALSE` = PAL$neutral_mark),
      guide = "none"
    ) +
    # Labelled in the gutter past the last bar rather than over the bars —
    # anywhere inside the panel collides with whichever season runs tall.
    ggplot2::annotate(
      "text", x = max(trend$season) + 0.6, y = mean_r2,
      label = sprintf("mean %.2f", mean_r2), hjust = 0, vjust = -0.5,
      color = PAL$ink_muted, size = 3.1, family = "mono"
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_number(accuracy = 0.01),
      expand = ggplot2::expansion(mult = c(0, 0.12))
    ) +
    ggplot2::scale_x_continuous(
      # Ticks only on seasons that actually have a bar, so the reserved gutter
      # on the right does not sprout an orphan year label.
      breaks = trend$season[seq(1, nrow(trend), by = 2)],
      expand = ggplot2::expansion(mult = c(0.02, 0.10))
    ) +
    ggplot2::labs(
      x = NULL,
      # Spelled out rather than expression(R^2): the superscript renders tiny
      # once rotated, and the mono face has no guaranteed superscript glyph.
      y = "R-squared",
      title = "Share of win% variance explained by payroll, by season",
      caption = paste0(
        "Each bar is a separate 30-team regression. Single seasons are noisy; ",
        "the run of bars is the more reliable story."
      )
    ) +
    theme_mlb()

  p
}
