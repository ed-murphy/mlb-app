# test_dir() runs with tests/testthat as the working directory, so resolve
# project paths relative to it.
PROJECT_ROOT <- normalizePath(file.path("..", ".."), mustWork = FALSE)

project_path <- function(...) file.path(PROJECT_ROOT, ...)

fixture_path <- function(name) file.path("fixtures", name)

#' Read a recorded Spotrac table fixture as a data frame.
read_fixture_table <- function(name) {
  rvest::html_table(
    rvest::html_element(rvest::read_html(fixture_path(name)), "table")
  )
}

#' Temporarily replace a top-level binding for the duration of a test.
#'
#' testthat's local_mocked_bindings() expects a package namespace; this project
#' is a Shiny app whose helpers are sourced into the global environment, so the
#' swap is done directly and undone on exit.
local_stub <- function(name, value, env = globalenv(), frame = parent.frame()) {
  existed <- exists(name, envir = env, inherits = FALSE)
  old <- if (existed) get(name, envir = env, inherits = FALSE) else NULL
  assign(name, value, envir = env)
  withr::defer(
    if (existed) {
      assign(name, old, envir = env)
    } else {
      rm(list = name, envir = env)
    },
    envir = frame
  )
  invisible(NULL)
}

#' The committed season history, or skip the test when it is absent.
history_or_skip <- function() {
  h <- read_history(project_path("data", "season_teams.csv"))
  if (is.null(h)) testthat::skip("data/season_teams.csv not present")
  h
}
