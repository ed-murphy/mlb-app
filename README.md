# mlb-app

A Shiny app examining how much of a team's winning is explained by what it
spends. Payroll against win percentage for every MLB season since 2008, with a
fitted model, a payroll-efficiency breakdown, and the season-by-season trend.

**Live:** https://vli187-ed-murphy.shinyapps.io/mlb-app/

## What it shows

| Tab | Question it answers |
|---|---|
| **Season** | For one season: where does each team sit on payroll vs win%, and how strong is the fit? |
| **Payroll Efficiency** | Which teams won more (or fewer) games than their spending predicted, and at what cost per win? |
| **Across Seasons** | Has the payroll–winning relationship strengthened or weakened since 2008? |

Hovering a logo on the Season scatter shows that team's exact record, payroll,
and payroll as a share of the league average.

The short answer to the last question: payroll explains roughly 18% of win%
variance on average, ranging from about 4% (2023) to 43% (2016). It matters,
and it has never been close to the whole story.

## Data sources and caveats

- **Standings** — the MLB Stats API, via [`baseballr`](https://billpetti.github.io/baseballr/).
- **Payroll** — scraped from [Spotrac](https://www.spotrac.com/mlb/payroll/).
  `baseballr::sptrc_league_payrolls()` hardcodes column positions that no
  longer match Spotrac's table, so the app parses the page directly. Requests
  go to the canonical `/mlb/payroll/_/year/<year>` URL and identify themselves
  as this project; a browser user-agent gets a 403.

Things worth knowing before drawing conclusions:

- Payroll is Spotrac's **total allocation**, not cash actually disbursed. It
  includes retained salary for departed players and money paid to players
  buried in the minors.
- **Seasons start at 2008.** Spotrac's earlier tables list teams with $0
  payroll, which would quietly skew any regression, so they are excluded.
- **n = 30.** A single season's R² is noisy and moves a lot year to year. The
  Across Seasons tab exists because the run of seasons is far more defensible
  than any one of them.
- Correlation is not causation in either direction. Winning teams also earn
  more, extend their own stars, and buy at the deadline.
- **2020** was a 60-game season; its win percentages are much noisier.

## Running locally

Requires R 4.4+.

```bash
git clone https://github.com/ed-murphy/mlb-app.git
cd mlb-app
Rscript -e 'renv::restore()'
Rscript -e 'shiny::runApp(".", launch.browser = TRUE)'
```

Startup does no network work: completed seasons are read from
`data/season_teams.csv`, and only the in-progress season is fetched live.

## Layout

```
app.R                     UI and server wiring
R/data.R                  fetching, the Spotrac crosswalk, caching
R/model.R                 the regression, residuals, season trend
R/plots.R                 chart construction
R/theme.R                 palette and ggplot theme
R/server_logic.R          reactive wiring worth testing on its own
www/styles.css            styles
data/season_teams.csv     committed history, 2008 → last completed season
data-raw/build_history.R  regenerates that CSV
data-raw/record_fixture.R re-records the Spotrac test fixture
tools/canary.R            checks the live scrape still parses
tests/testthat/           test suite (runs offline)
```

## Development

`renv.lock` records only what the *running app* needs, because the lockfile
ships inside the deployment bundle and everything in it gets built on the
production image. Tooling is installed separately:

```r
renv::install(c("testthat", "lintr", "rsconnect"))   # not in renv.lock
```

```bash
Rscript tests/testthat.R        # full suite, no network needed
Rscript tools/canary.R          # verify the live scrape still works
Rscript data-raw/build_history.R 2025   # rebuild one season of history
```

### When the scrape breaks

Spotrac's markup will change eventually. A scheduled GitHub Action runs
`tools/canary.R` daily and opens an issue when the live path stops producing a
full 30-team league. To fix:

1. Update `parse_payroll_table()` in `R/data.R`. If only the payroll header was
   renamed, adding the new name to `PAYROLL_COLUMNS` is the whole fix.
2. Re-record a fixture: `Rscript data-raw/record_fixture.R 2025`. The recorded
   layouts under `tests/testthat/fixtures/` are all replayed by the parsing
   tests, so leave the older ones in place — Spotrac's CDN serves stale
   variants for a while after a change.
3. If a franchise rebranded, add the old code to `SPOTRAC_ABBR_FIXES`.

The fetch itself is deliberately impatient (`fetch_payroll_html()`: 12s, two
tries) because a page load waits on it. Offline callers pass longer values. If
the fetch fails but the season was loaded earlier, `with_cache()` serves the
stale copy rather than showing an error.

That crosswalk matters more than it looks. Spotrac uses period-correct codes
(`OAK`, `FLA`, `ANA`) while `mlbplotR` uses current ones (`ATH`, `MIA`,
`LAA`). Without the mapping, the join silently drops those clubs and the
regression quietly runs on 29 teams.

## Deploying

```r
renv::install("rsconnect")   # if not already present
rsconnect::deployApp()
```

`.rscignore` keeps tests, CI config, and the data-build scripts out of the
bundle; `.renvignore` keeps their dependencies out of `renv.lock`.

Pinned versions track current CRAN deliberately. When a pin falls behind,
prebuilt Linux binaries stop existing for it and both CI and the deploy fall
back to compiling from source — which fails outright for packages needing
system libraries (`V8`, `magick`). Run `renv::update()` periodically rather
than letting the lockfile drift.

## License

MIT — see [LICENSE](LICENSE).
