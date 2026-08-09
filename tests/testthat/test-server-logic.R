# A stand-in season so these tests never touch the network.
stub_season <- function(yr = 2024L) {
  pay <- seq(60, 350, length.out = 30)
  tibble::tibble(
    season          = as.integer(yr),
    team_abbr       = sprintf("T%02d", 1:30),
    wins            = 60:89,
    losses          = 102:73,
    games           = 162L,
    win_pct         = (60:89) / 162,
    payroll_m       = pay,
    payroll_pct_avg = pay / mean(pay) * 100
  )
}

test_that("changing the season loads exactly once", {
  calls <- 0L
  local_stub("load_season", function(yr, history = NULL) {
    calls <<- calls + 1L
    stub_season(yr)
  })

  shiny::testServer(
    function(input, output, session) {
      sd <- season_data_reactive(input, history = NULL)
      output$n <- shiny::renderText(nrow(sd()$data))
    },
    {
      session$setInputs(season_yr = 2024, refresh = 0)
      output$n
      expect_equal(calls, 1L)

      # The regression this guards: a bare observe() alongside an observeEvent
      # on the same input made this 2 loads per change.
      session$setInputs(season_yr = 2023)
      output$n
      expect_equal(calls, 2L)

      session$setInputs(season_yr = 2022)
      output$n
      expect_equal(calls, 3L)
    }
  )
})

test_that("the refresh button triggers a reload", {
  calls <- 0L
  local_stub("load_season", function(yr, history = NULL) {
    calls <<- calls + 1L
    stub_season(yr)
  })

  shiny::testServer(
    function(input, output, session) {
      sd <- season_data_reactive(input, history = NULL)
      output$n <- shiny::renderText(nrow(sd()$data))
    },
    {
      session$setInputs(season_yr = 2024, refresh = 0)
      output$n
      expect_equal(calls, 1L)

      session$setInputs(refresh = 1)
      output$n
      expect_equal(calls, 2L)
    }
  )
})

test_that("refreshing the live season bypasses the bundled history", {
  # Record whether history was supplied rather than the value itself:
  # `seen[[i]] <- NULL` deletes the element instead of storing a NULL.
  used_history <- logical(0)
  local_stub("load_season", function(yr, history = NULL) {
    used_history <<- c(used_history, !is.null(history))
    stub_season(yr)
  })

  hist <- stub_season(2024L)
  cur <- current_season()

  shiny::testServer(
    function(input, output, session) {
      sd <- season_data_reactive(input, history = hist)
      output$n <- shiny::renderText(nrow(sd()$data))
    },
    {
      session$setInputs(season_yr = cur, refresh = 0)
      output$n
      expect_true(used_history[1])   # initial load may use bundled history

      session$setInputs(refresh = 1)
      output$n
      expect_length(used_history, 2)
      expect_false(used_history[2])  # refresh forces a live fetch
    }
  )
})

test_that("a failed load is surfaced as a result, not thrown", {
  local_stub("load_season",
             function(yr, history = NULL) stop("Spotrac is down"))

  shiny::testServer(
    function(input, output, session) {
      sd <- season_data_reactive(input, history = NULL)
      output$msg <- shiny::renderText({
        res <- sd()
        if (isTRUE(res$ok)) "ok" else res$msg
      })
    },
    {
      session$setInputs(season_yr = 2024, refresh = 0)
      expect_equal(output$msg, "Spotrac is down")
    }
  )
})

test_that("hover_target picks the nearest team, or nothing when far away", {
  df <- stub_season()

  # A hover input as Shiny delivers it. nearPoints() measures distance in
  # pixels from coords_img, so the pixel coords must be derived from the data
  # coords through the same domain/range mapping the browser would use.
  dom <- list(left = 60, right = 350, bottom = 0.20, top = 0.65)
  rng <- list(left = 0, right = 800, bottom = 400, top = 0)

  make_hover <- function(x, y) {
    px <- (x - dom$left) / (dom$right - dom$left) *
      (rng$right - rng$left) + rng$left
    py <- (y - dom$bottom) / (dom$top - dom$bottom) *
      (rng$top - rng$bottom) + rng$bottom
    list(
      x = x, y = y,
      coords_css = list(x = px, y = py),
      coords_img = list(x = px, y = py),
      img_css_ratio = list(x = 1, y = 1),
      mapping = list(x = "payroll_m", y = "win_pct"),
      domain = dom, range = rng,
      log = list(x = NULL, y = NULL)
    )
  }

  target <- df[10, ]
  hit <- hover_target(df, make_hover(target$payroll_m, target$win_pct))
  expect_false(is.null(hit))
  expect_equal(hit$team_abbr, target$team_abbr)

  # Empty corner of the panel, far from every team: no tooltip.
  expect_null(hover_target(df, make_hover(330, 0.62)))

  # No pointer on the plot at all.
  expect_null(hover_target(df, NULL))
  expect_null(hover_target(NULL, make_hover(200, 0.5)))
})

test_that("usable_season rejects failures and unplayed seasons", {
  expect_null(usable_season(list(ok = FALSE, msg = "boom")))

  not_started <- stub_season()
  not_started$win_pct <- NA_real_
  expect_null(usable_season(list(ok = TRUE, data = not_started)))

  expect_null(usable_season(list(ok = TRUE, data = stub_season()[0, ])))

  good <- usable_season(list(ok = TRUE, data = stub_season()))
  expect_equal(nrow(good), 30)
})
