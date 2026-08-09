# End-to-end check of the real server function: every output must compute for a
# completed season without touching the network. This is the test that would
# have caught the app failing to start after a refactor.

test_that("every output renders for a completed season", {
  skip_if_not(file.exists(project_path("app.R")), "app.R not found")
  history_or_skip()

  shiny::testServer(project_path(), {
    session$setInputs(season_yr = 2024, refresh = 0,
                      payroll_measure = "payroll_m", log_x = FALSE)

    expect_equal(output$nteams, "30")
    expect_match(output$r2, "^0\\.[0-9]{3}$")
    expect_match(output$rho, "^-?0\\.[0-9]{3}$")
    expect_match(output$pval, "^(< 0\\.001|[01]\\.[0-9]{3})$")

    expect_match(output$r2_interp, "Payroll explains")
    expect_match(output$resid_blurb, "beat its payroll prediction")
    expect_match(output$trend_blurb, "Across [0-9]+ seasons")

    # The lm print-out and the residual table must both produce content.
    expect_gt(nchar(output$lm_summary), 100)
    expect_match(output$resid_table$html, "mlb-table")

    # Plots are rendered, not just constructed.
    expect_true(!is.null(output$payroll_plot))
    expect_true(!is.null(output$resid_plot))
    expect_true(!is.null(output$trend_plot))
  })
})

test_that("switching payroll measure and log scale keeps outputs valid", {
  skip_if_not(file.exists(project_path("app.R")), "app.R not found")
  history_or_skip()

  shiny::testServer(project_path(), {
    session$setInputs(season_yr = 2019, refresh = 0,
                      payroll_measure = "payroll_pct_avg", log_x = TRUE)

    expect_equal(output$nteams, "30")
    expect_match(output$r2, "^0\\.[0-9]{3}$")
    expect_match(output$r2_interp, "Payroll explains")
  })
})

test_that("the status line reports the bundled-history source", {
  skip_if_not(file.exists(project_path("app.R")), "app.R not found")
  history_or_skip()

  shiny::testServer(project_path(), {
    session$setInputs(season_yr = 2024, refresh = 0,
                      payroll_measure = "payroll_m", log_x = FALSE)
    expect_match(output$status$html, "30 teams")
    expect_match(output$status$html, "bundled history")
  })
})
