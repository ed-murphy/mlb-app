# Data acquisition: MLB standings (Stats API) + team payroll (Spotrac).
#
# Historical seasons are served from data/season_teams.csv, which is built
# offline by data-raw/build_history.R. Only the in-progress season is fetched
# live, so a normal page load makes at most two network requests.

# Spotrac's payroll tables only become complete in 2008; 2007 and earlier
# contain teams with $0 recorded, which would silently skew any regression.
FIRST_SEASON <- 2008L

# Spotrac abbreviation -> mlbplotR canonical abbreviation.
# Franchises that relocated or rebranded keep their period-correct code on
# Spotrac, so without this crosswalk the join drops them entirely: OAK affects
# every season through 2024 and FLA affects 2008-2011.
SPOTRAC_ABBR_FIXES <- c(
  ARI = "AZ",    # Arizona Diamondbacks
  CHW = "CWS",   # Chicago White Sox
  OAK = "ATH",   # Athletics (Oakland through 2024)
  FLA = "MIA",   # Florida -> Miami Marlins (2012)
  TBD = "TB",    # Devil Rays -> Rays (2008)
  ANA = "LAA",   # Anaheim -> Los Angeles Angels (2005)
  MTL = "WSH",   # Montreal Expos -> Washington Nationals (2005)
  WSN = "WSH",
  KCR = "KC",
  SDP = "SD",
  SFG = "SF"
)

#' Map Spotrac abbreviations onto mlbplotR's canonical ones.
canonical_abbr <- function(x) {
  hit <- x %in% names(SPOTRAC_ABBR_FIXES)
  x[hit] <- unname(SPOTRAC_ABBR_FIXES[x[hit]])
  x
}

#' The season the app should treat as "in progress".
current_season <- function(today = Sys.Date()) {
  as.integer(format(today, "%Y"))
}

#' Seasons offered in the UI, newest first.
available_seasons <- function(today = Sys.Date()) {
  rev(seq(FIRST_SEASON, current_season(today)))
}

# ── Spotrac payroll ───────────────────────────────────────────────────────────

#' Parse a Spotrac payroll table into abbr/payroll columns.
#'
#' Split out from the fetch so it can be tested against a recorded fixture
#' without touching the network -- this parsing is the part that breaks when
#' Spotrac changes its markup.
parse_payroll_table <- function(tbl) {
  tbl <- janitor::clean_names(tbl)

  required <- c("team", "total_payroll_allocations")
  missing <- setdiff(required, names(tbl))
  if (length(missing)) {
    stop("Spotrac table is missing expected column(s): ",
         paste(missing, collapse = ", "),
         ". The page layout has probably changed.", call. = FALSE)
  }

  out <- tbl |>
    dplyr::transmute(
      # Team cell looks like "NYM\n\n\t\t\t\n   NYM" -- the leading token is
      # the abbreviation.
      team_abbr = trimws(sub("[\r\n\t].*$", "", team)),
      payroll_m = suppressWarnings(
        as.numeric(gsub("[$,]", "", total_payroll_allocations)) / 1e6
      )
    ) |>
    # Drop the league-total footer row and anything unparseable.
    dplyr::filter(
      grepl("^[A-Z]{2,3}$", team_abbr),
      !is.na(payroll_m),
      payroll_m > 0
    ) |>
    dplyr::mutate(team_abbr = canonical_abbr(team_abbr)) |>
    dplyr::distinct(team_abbr, .keep_all = TRUE)

  if (nrow(out) == 0) {
    stop("Parsed zero payroll rows from the Spotrac table.", call. = FALSE)
  }
  out
}

#' Fetch one season of team payroll from Spotrac.
fetch_payroll <- function(yr) {
  url <- paste0("https://www.spotrac.com/mlb/payroll/", yr, "/")

  resp <- httr2::request(url) |>
    httr2::req_user_agent("mlb-app (https://github.com/ed-murphy/mlb-app)") |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3, backoff = function(i) 2^i) |>
    httr2::req_perform()

  tables <- resp |>
    httr2::resp_body_html() |>
    rvest::html_elements("table")

  if (length(tables) == 0) {
    stop("No table found on ", url, " -- the page layout has probably changed.",
         call. = FALSE)
  }

  parse_payroll_table(rvest::html_table(tables[[1]]))
}

# ── MLB standings ─────────────────────────────────────────────────────────────

#' Fetch one season of regular-season standings.
#'
#' The Stats API rejects a comma-separated league_id, so the AL (103) and
#' NL (104) are requested separately. The response carries list-columns of
#' nested JSON, so scalar fields are pulled out with [[ ]] before any join to
#' avoid a Cartesian blow-up.
fetch_standings <- function(yr) {
  raw <- dplyr::bind_rows(
    baseballr::mlb_standings(season = yr, standings_type = "regularSeason",
                             league_id = 103),
    baseballr::mlb_standings(season = yr, standings_type = "regularSeason",
                             league_id = 104)
  )

  standings <- tibble::tibble(
    team_id = as.integer(raw[["team_records_team_id"]]),
    wins    = as.integer(raw[["team_records_wins"]]),
    losses  = as.integer(raw[["team_records_losses"]])
  )

  team_lu <- mlbplotR::load_mlb_teams() |>
    dplyr::filter(!is.na(team_id_num)) |>
    dplyr::select(team_abbr, team_id_num)

  standings |>
    dplyr::left_join(team_lu, by = c("team_id" = "team_id_num")) |>
    dplyr::filter(!is.na(team_abbr)) |>
    dplyr::mutate(
      games   = wins + losses,
      win_pct = dplyr::if_else(games > 0, wins / games, NA_real_)
    )
}

# ── Merge ─────────────────────────────────────────────────────────────────────

#' Join standings and payroll for one season, validating the result.
merge_season <- function(standings, payroll, yr) {
  merged <- standings |>
    dplyr::inner_join(
      dplyr::select(payroll, team_abbr, payroll_m),
      by = "team_abbr"
    ) |>
    dplyr::filter(!is.na(payroll_m))

  # A silent join failure is the failure mode that matters here: it does not
  # error, it just quietly regresses on a biased subset of teams.
  dropped <- setdiff(standings$team_abbr, merged$team_abbr)
  if (length(dropped)) {
    warning(sprintf(
      "%s season: %d team(s) had no payroll match and were dropped (%s).",
      yr, length(dropped), paste(sort(dropped), collapse = ", ")
    ), call. = FALSE)
  }

  merged |>
    dplyr::mutate(
      season = as.integer(yr),
      # Expressing payroll relative to the league average makes seasons
      # comparable without salary inflation dominating the comparison.
      payroll_pct_avg = payroll_m / mean(payroll_m) * 100
    ) |>
    dplyr::select(season, team_abbr, wins, losses, games, win_pct,
                  payroll_m, payroll_pct_avg)
}

# ── Caching ───────────────────────────────────────────────────────────────────

# Per-instance cache. tempdir() is always writable, including on shinyapps.io,
# and clearing on restart is fine because completed seasons come from the
# committed CSV rather than this cache.
.cache_dir <- function() {
  d <- file.path(tempdir(), "mlb-app-cache")
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  d
}

#' Run `fn()` behind a disk cache entry that expires after `ttl` seconds.
with_cache <- function(key, ttl, fn) {
  path <- file.path(.cache_dir(), paste0(key, ".rds"))
  if (file.exists(path)) {
    age <- as.numeric(difftime(Sys.time(), file.mtime(path), units = "secs"))
    if (age < ttl) {
      cached <- try(readRDS(path), silent = TRUE)
      if (!inherits(cached, "try-error")) return(cached)
    }
  }
  value <- fn()
  try(saveRDS(value, path), silent = TRUE)
  value
}

# ── Public entry points ───────────────────────────────────────────────────────

HISTORY_PATH <- "data/season_teams.csv"

#' Read the committed historical dataset, or NULL when it is absent.
read_history <- function(path = HISTORY_PATH) {
  if (!file.exists(path)) return(NULL)
  tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE))
}

#' Team-level payroll and record for one season.
#'
#' Completed seasons are served from the committed CSV; the in-progress season
#' is fetched live and cached briefly.
load_season <- function(yr, history = read_history()) {
  yr <- as.integer(yr)

  if (yr < FIRST_SEASON) {
    stop("Spotrac payroll data is incomplete before ", FIRST_SEASON,
         ", so ", yr, " is not available.", call. = FALSE)
  }

  if (!is.null(history) && yr %in% history$season) {
    return(dplyr::filter(history, season == yr))
  }

  # Standings move daily during the season; payroll barely moves at all.
  standings <- with_cache(paste0("standings-", yr), 60 * 30,
                          function() fetch_standings(yr))
  payroll   <- with_cache(paste0("payroll-", yr), 60 * 60 * 12,
                          function() fetch_payroll(yr))

  merge_season(standings, payroll, yr)
}

#' Every season the app can show, for the multi-season trend.
#'
#' The committed history supplies completed seasons; the current season is
#' appended live when it has games played.
load_all_seasons <- function(history = read_history(), today = Sys.Date()) {
  cur <- current_season(today)
  out <- history

  if (is.null(out) || !cur %in% out$season) {
    live <- try(load_season(cur, history = NULL), silent = TRUE)
    if (!inherits(live, "try-error") && any(live$games > 0, na.rm = TRUE)) {
      out <- dplyr::bind_rows(out, live)
    }
  }

  if (is.null(out)) return(NULL)
  dplyr::arrange(out, season, team_abbr)
}
