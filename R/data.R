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

# Spotrac has served two shapes of this table. The wide one labels the payroll
# column "Total Payroll Allocations"; the narrower one now in use labels it
# just "TOTAL PAYROLL". The dollar figures are identical, so accept either
# rather than breaking on a header rename -- and expect a third eventually.
PAYROLL_COLUMNS <- c("total_payroll_allocations", "total_payroll")

#' Parse a Spotrac payroll table into abbr/payroll columns.
#'
#' Split out from the fetch so it can be tested against a recorded fixture
#' without touching the network -- this parsing is the part that breaks when
#' Spotrac changes its markup.
parse_payroll_table <- function(tbl) {
  tbl <- janitor::clean_names(tbl)

  pay_col <- intersect(PAYROLL_COLUMNS, names(tbl))[1]
  missing <- c(
    if (!"team" %in% names(tbl)) "team",
    if (is.na(pay_col)) {
      paste0("a payroll column (one of: ",
             paste(PAYROLL_COLUMNS, collapse = ", "), ")")
    }
  )
  if (length(missing)) {
    stop("Spotrac table is missing expected column(s): ",
         paste(missing, collapse = ", "),
         ". The page layout has probably changed.", call. = FALSE)
  }

  out <- tibble::tibble(
    # Team cell repeats the code around whitespace -- "NYM\n\n\t\t\t\n   NYM"
    # in the wide layout, "NYM NYM" in the narrow one. Either way the leading
    # token is the abbreviation.
    team_abbr = sub("\\s.*$", "", trimws(tbl[["team"]])),
    payroll_m = suppressWarnings(
      as.numeric(gsub("[^0-9.]", "", tbl[[pay_col]])) / 1e6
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

# Spotrac's canonical payroll URL. The older /mlb/payroll/<year>/ form still
# resolves, but only via a 302 to this one, and that extra hop is a second
# chance to time out -- a cold redirect was measured at 9s against 0.5s here.
payroll_url <- function(yr) {
  paste0("https://www.spotrac.com/mlb/payroll/_/year/", as.integer(yr))
}

# Spotrac fronts the site with a bot filter that 403s a browser user-agent
# string; the honest project one is what gets through. Do not "fix" this by
# pretending to be Chrome.
SPOTRAC_USER_AGENT <- "mlb-app (https://github.com/ed-murphy/mlb-app)"

#' Turn an httr2 condition into something worth showing a user.
#'
#' The raw message is a curl_fetch_memory() backtrace, which tells whoever is
#' looking at the app nothing actionable.
spotrac_failure <- function(e, yr) {
  reason <- if (inherits(e, "httr2_http")) {
    paste0("Spotrac returned HTTP ", httr2::resp_status(e$resp), ".")
  } else {
    "Spotrac did not respond in time."
  }
  paste0(reason, " The ", yr, " payroll could not be loaded; earlier seasons",
         " come from bundled history and are unaffected.")
}

#' Download the payroll <table> element for one season.
#'
#' Timeouts are deliberately short and retried: the app blocks a page load on
#' this, so a bounded ~25s worst case beats one patient 30s attempt that ends
#' in an error anyway. Offline callers (canary, history build) pass more.
fetch_payroll_html <- function(yr, timeout = 12, max_tries = 2) {
  url <- payroll_url(yr)

  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_user_agent(SPOTRAC_USER_AGENT) |>
      httr2::req_timeout(timeout) |>
      # retry_on_failure is off by default, so without it a timeout -- the
      # single most likely failure here -- is fatal on the first try.
      httr2::req_retry(max_tries = max_tries, retry_on_failure = TRUE,
                       backoff = function(i) 1) |>
      httr2::req_perform(),
    error = function(e) stop(spotrac_failure(e, yr), call. = FALSE)
  )

  tables <- resp |>
    httr2::resp_body_html() |>
    rvest::html_elements("table")

  if (length(tables) == 0) {
    stop("No table found on ", url, " -- the page layout has probably changed.",
         call. = FALSE)
  }

  tables[[1]]
}

#' Fetch one season of team payroll from Spotrac.
fetch_payroll <- function(yr, ...) {
  parse_payroll_table(rvest::html_table(fetch_payroll_html(yr, ...)))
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
#'
#' An expired entry is still preferred to nothing when the refresh fails.
#' Spotrac being unreachable for an hour should not blank out the season when
#' this morning's payroll is sitting on disk -- payroll barely moves anyway,
#' and stale-but-real beats an error page.
with_cache <- function(key, ttl, fn) {
  path <- file.path(.cache_dir(), paste0(key, ".rds"))

  cached <- NULL
  have_cached <- FALSE
  if (file.exists(path)) {
    hit <- try(readRDS(path), silent = TRUE)
    if (!inherits(hit, "try-error")) {
      cached <- hit
      have_cached <- TRUE
      age <- as.numeric(difftime(Sys.time(), file.mtime(path), units = "secs"))
      if (age < ttl) return(cached)
    }
  }

  failed <- FALSE
  value <- tryCatch(fn(), error = function(e) {
    if (!have_cached) stop(e)
    failed <<- TRUE
    # Only the log sees this; the point is that the user sees a chart.
    warning("Refreshing '", key, "' failed (", conditionMessage(e),
            "). Serving the cached copy instead.", call. = FALSE)
    NULL
  })
  # Leave the file's mtime alone on failure so the next request retries.
  if (failed) return(cached)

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
