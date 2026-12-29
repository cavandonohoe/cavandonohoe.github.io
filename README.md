
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Cavan’s Website

<!-- badges: start -->

[![Site
build](https://github.com/cavandonohoe/cavandonohoe.github.io/actions/workflows/pages-rmarkdown.yml/badge.svg)](https://github.com/cavandonohoe/cavandonohoe.github.io/actions/workflows/pages-rmarkdown.yml)
<!-- badges: end -->

The goal of my website is to display some fun side projects I have been
working on. Movie data intrigues me, so I scraped IMDb to use some of
their clean data. I also have my résumé here since it’s easier to share
a link than an attachment.

Check out my website at <https://cavandonohoe.github.io>

## Pages

<!-- Keep these lists in the same order and wording as the navbar in _site.yml. -->

### About

- [About Me](https://cavandonohoe.github.io/about.html)
- [Services](https://cavandonohoe.github.io/services.html)
- [CV](https://cavandonohoe.github.io/cv.html)
- [Publications](https://cavandonohoe.github.io/publications.html)

### Movies & TV

- [Exceptional IMDb
  Episodes](https://cavandonohoe.github.io/imdb_exceptional_episodes.html)
- [IMDb TV
  Series](https://cavandonohoe.github.io/imdb_top_250_tv_series.html)
- [IMDb Rating Plot by Season and
  Episode](https://cavandonohoe.github.io/imdb_rating_plot.html)
- [Did They Quit While They Were
  Ahead?](https://cavandonohoe.github.io/tv_decline_leaderboard.html)
- [Top 250 IMDb Movies with Rotten Tomatoes
  Scores](https://cavandonohoe.github.io/top_250_imdb_with_rt.html)
- [Best Picture
  Nominees](https://cavandonohoe.github.io/best_picture_nominees.html)
- [Best Picture and Top 1000 Box
  Office](https://cavandonohoe.github.io/best_pic_vs_top_1000.html)
- [Director Box Office
  Trajectory](https://cavandonohoe.github.io/director_box_office_trajectory.html)
- [My IMDb Ratings](https://cavandonohoe.github.io/my_imdb.html)

### Sports & Personal

- [AVCA Men’s Volleyball
  All-Americans](https://cavandonohoe.github.io/avca_all_americans.html)
- [Jason, Owen, and Wyett’s Firefighter
  Schedule](https://cavandonohoe.github.io/firefighter_schedule.html)
- [Google Maps: Want To Go +
  Favorites](https://cavandonohoe.github.io/google_maps_saved_places.html)
- [L.A. Times 101 Restaurant
  Tracker](https://cavandonohoe.github.io/la_times_101.html)
- [Get Bloggy With It (travel
  blog)](https://cavandonohoe.github.io/my_travels.html)
- [TOHS Class of 2012
  Reunion](https://cavandonohoe.github.io/tohs_reunion.html)
- [Site Traffic](https://cavandonohoe.github.io/site_traffic.html)

### Visualizations

- [Gun Ownership vs. Gun
  Deaths](https://cavandonohoe.github.io/firearm_ownership_mortality.html)
- [Saved Podcast
  Episodes](https://cavandonohoe-podcast-dashboard.share.connect.posit.cloud/)
  (Shiny)
- [QR X-ray: How a QR Code Becomes
  Words](https://cavandonohoe.github.io/qr-xray/index.html)
- [When Were Confederate Statues
  Erected?](https://cavandonohoe.github.io/confederate_statues.html)
- [Animated Procedural
  Maze](https://cavandonohoe.github.io/maze-art.html)
- [Sierpinski
  Triangle](https://cavandonohoe.github.io/sierpinski_triangle.html)
- [Airplane Boarding
  Simulation](https://cavandonohoe.github.io/airplane_boarding.html)

### Real Estate & Finance

- [US Rental Investment
  Markets](https://cavandonohoe.github.io/us_rental_markets.html)
- [Rental Desk: Live
  Scoreboard](https://cavandonohoe.github.io/rental_desk.html)
- [LA Neighborhoods: Price per Sq
  Ft](https://cavandonohoe.github.io/la_real_estate.html)
- [LA Housing Prices: Animated Heat
  Map](https://cavandonohoe.github.io/la_housing_heatmap.html)
- [Rent vs. Buy
  Calculator](https://cavandonohoe-rent-vs-buy.share.connect.posit.cloud/)
  (Shiny, [source](https://github.com/cavandonohoe/rent-vs-buy))

### Data Science & Clinical

- [SDTM with R](https://cavandonohoe.github.io/sdtm_with_r.html)
- [Teams of AI Agents: Cracking Ciphers and Backtesting
  Rentals](https://cavandonohoe.github.io/agent_experiments.html)

### Learn R

- [Course Overview](https://cavandonohoe.github.io/learn_r.html)
  1.  [Introduction to
      R](https://cavandonohoe.github.io/intro_to_r.html)
  2.  [Basic
      Operations](https://cavandonohoe.github.io/basic_operations_r.html)
  3.  [Data
      Manipulation](https://cavandonohoe.github.io/data_manipulation_r.html)
  4.  [Data
      Visualization](https://cavandonohoe.github.io/data_visualization_r.html)
  5.  [Statistics with
      R](https://cavandonohoe.github.io/statistics_with_r.html)
  6.  [Reproducible Reports with R
      Markdown](https://cavandonohoe.github.io/rmarkdown_r.html)
  7.  [Capstone Project](https://cavandonohoe.github.io/capstone_r.html)

### Archive

- [S&P 500 Perspective](https://cavandonohoe.github.io/sp500.html)
- [Covid Cases: Then &
  Now](https://cavandonohoe.github.io/covid_cases_nostalgia.html)
- [Why I Own Google](https://cavandonohoe.github.io/why_google.html)
- [Detour
  Finder](https://cavandonohoe.github.io/detour-finder/index.html)

## Automation

The repo runs the following on a schedule via GitHub Actions. Anything
manual is a click away on the Actions tab.

### Site build & previews

- `pages-branch-previews.yml` – main deploy + per-PR preview deploy and
  cleanup. This is what publishes the site (pushes to the `gh-pages`
  branch). The preview comment lists every changed file with a link to
  its rendered page (when there is one) and its diff. PRs that only
  touch CI config, tests, docs or Python helpers skip the build and get
  the file list without a preview.
- `pages-rmarkdown.yml` – daily safety-net build with DESCRIPTION /
  `library()` validation and gs4 guard checks. Does **not** deploy
  (deploy is owned by `pages-branch-previews.yml` to avoid Pages
  deployment races).
- `quick-rating-plot.yml` – when a PR adds a show to
  `scripts/shows_manifest.R`, fetches its IMDb ratings, commits the CSV
  to the PR, and comments the heatmap PNG inline (hosted on the
  `quick-plots` branch) a few minutes before the full preview lands.

### Scheduled refreshes (commit to `main`)

- `update_imdb_ratings.yml` – weekly IMDb episode ratings refresh (air
  dates come from the TVmaze API).
- `update_top1000_box_office.yml` – monthly Best Picture + Top 1000 box
  office refresh.
- `update_top250_with_rt.yml` – monthly Top 250 + Rotten Tomatoes
  refresh.
- `update_director_filmographies.yml` – monthly TMDb director
  filmography refresh for the Director Box Office Trajectory page.
- `update_sp500.yml` – weekly VOO price refresh.
- `update_googl.yml` – weekly GOOGL and SPY price refresh for Why I Own
  Google.
- `update_us_rentals.yml` – monthly Zillow ZHVI/ZORI refresh.
- `update_rental_desk.yml` – monthly copy of the private rental-desk
  repo’s live tracker for the Rental Desk scoreboard (needs the
  `RENTAL_DESK_TOKEN` secret; without it the run keeps the committed
  snapshot).
- `update_mymaps_export.yml` – weekly Google My Maps export.
- `update_watched_episodes.yml` – weekly episode list for every rated
  series in my IMDb export.
- `update_imdb_exceptional_episodes.yml` – weekly Exceptional IMDb
  Episodes refresh.
- `update_confederate_statues_data.yml` – monthly Confederate statues
  data refresh.
- `update_movie_ranker_personal.yml` – every 6 hours, pulls my personal
  Elo ratings from the movie-ranker Supabase project for My IMDb
  Ratings.
- `update_saved_episodes.yml` – daily Spotify saved-episodes refresh,
  then redeploys the podcast dashboard on Posit Connect Cloud.
- `update_tohs_reunion.yml` – hourly TOHS reunion sheet snapshot.
- `update_page_views.yml` – daily GA4 pull that reorders the homepage
  Projects grid by traffic. `js/popularity.js` reads the same ranking to
  put heat dots on the Projects dropdown and a “Top 5” badge on the top
  cards. It also writes aggregate counts to `data/site_traffic.json` for
  the Site Traffic page.
- `year-in-review.yml` – daily current-year developer review, plus a Jan
  1 snapshot of the year that just ended.
- `activity-art.yml` – daily 30-day commit activity SVG.
- `commit-mosaic.yml` – daily commit SHA mosaic SVG for this README.
- `lately.yml` – daily summary of the last 30 days of my commits
  (`data/lately.json`).
- `personal-changelog.yml` – daily changelog of PRs merged in the last
  30 days (`data/changelog.json`).
- `weekly-wrapped.yml` – weekly 7-day activity snapshot
  (`data/weekly/`).
- `project-case-studies.yml` – on push, rebuilds project case-study
  metadata (`data/project_case_studies.json`).
- `refresh-commit-activity.yml` – weekly re-knit of this README’s
  commit-activity charts.

The uniform ones (`update_sp500`, `update_googl`, `update_us_rentals`,
`update_rental_desk`, `update_top250_with_rt`,
`update_watched_episodes`) are thin callers of `refresh-data.yml`, which
owns the shared run/guard/commit/redeploy logic. The rest stay
standalone because they build dynamic commit messages or need extra
fetch steps. Every refresh that commits to `main` runs
`scripts/data_sanity.R` first, so an empty or collapsed scrape fails the
run instead of landing on `main`.

### Data refreshes (open PR)

- `update_best_picture_winners.yml` – annual Oscar refresh.
- `rebuild_cv.yml` – weekly CV PDF/DOCX rebuild from Google Sheet, with
  live GitHub stats; opens a PR if anything changed.
- `refresh-sitemap.yml` – weekly `sitemap.xml` regeneration.

### Site health

- `link-check.yml` – weekly + on-PR broken-link check (lychee).
- `pa11y.yml` – weekly accessibility audit (pa11y-ci).
- `lighthouse.yml` – two modes: on-PR audit of the deployed preview URL
  with a score comment, plus a post-build audit of the production
  artifact after each successful main build. The PR audit is skipped
  when no site files changed, covers the pages the PR changed (plus a
  default set when shared files change), and waits for the preview of
  the PR’s latest commit.
- `repo-size.yml` – weekly + on-PR repo-size report.
- `scheduled-failure-alert.yml` – opens an issue when a scheduled
  workflow fails and closes it on the next green run.

### Code quality

- `lint.yml` – on-PR lintr scan of changed R/Rmd files.
- `typos.yml` – on-PR spell check.
- `pr-smoke.yml` – on-PR fast render of only the changed Rmds.
- `test.yml` – R test suite (`scripts/run_tests.R`) on PRs and pushes.
- `personalized-email-test.yml` – dry run of the personalized email
  script on PRs that touch it; a manual dispatch with `send_email` on
  sends one real test email.

### Side apps

- `movie-ranker-build.yml` – on-PR build of the Next.js movie-ranker
  app.
- `backfill-movie-ranker-posters.yml` – weekly TMDB poster backfill for
  new movie-ranker titles.
- `movie-ranker-daily-matchup.yml` – daily email with one tie-breaking
  movie-ranker matchup; the one-click vote links land on
  `movie_ranker_vote.html` and record the result in Supabase.
- `ping-movie-ranker-supabase.yml` – weekly read query so the free-tier
  Supabase project never auto-pauses.
- `tohs-apps-script.yml` – validates and deploys the TOHS reunion Google
  Apps Script.

### Repo hygiene

- `.github/dependabot.yml` – weekly bump of pinned GitHub Actions and
  the npm deps for movie-ranker and the TOHS Apps Script.
- `dependabot-automerge.yml` – squash-merges minor/patch Dependabot PRs
  once all other checks pass.
- `labeler.yml` – auto-label PRs by changed paths.
- `prune-previews.yml` – weekly cleanup of stale PR preview deploys.
- `data-question.yml` – acknowledges issues labeled `data-question`.

## Activity over time

The chart below summarizes commit activity on this repo: monthly commit
count and lines changed (insertions + deletions), split by my own
commits vs. automated commits from the scheduled data refresh workflows
above. Regenerated each time `README.Rmd` is knit.

<img src="images/readme/commit-activity-1.png" alt="Two bar charts showing monthly commits and monthly lines changed (insertions + deletions) for this repository, split by Cavan's own commits vs. scheduled-bot commits."  />

<img src="images/readme/commit-activity-cumulative-1.png" alt="Two cumulative line charts showing total commits and total lines changed (insertions + deletions) over time, split by Cavan's own commits vs. scheduled-bot commits."  />

*1,853 commits from Dec 2020 to Dec 2026 (758 by me, 1,095 by scheduled
bots), touching 4,141,842 lines in total.*

### Commit SHA mosaic

Every square is one commit I’ve made to any of my public repos. A
commit’s SHA is a hex string, and its first six characters happen to be
a valid color, so each commit gets painted its own color. Years run
newest first, so the size of each block shows how much I committed that
year. Bot commits and automated deploys are left out.
`commit-mosaic.yml` redraws it daily.

<img src="images/readme/commit-mosaic.svg" alt="Commit SHA mosaic: one square per commit across my
public repos, colored by the first six hex characters of its SHA and grouped by year." />

## Setup and Local Development

Local development, prerequisites, build steps, lint/test commands, and
PR conventions all live in [docs/CONTRIBUTING.md](docs/CONTRIBUTING.md).

### Quick IMDb Rating Plot

Preview a show’s season x episode heatmap in seconds, using the same
fetch and plotting code as the [IMDb Rating
Plot](https://cavandonohoe.github.io/imdb_rating_plot.html) page,
instead of waiting on CI and the full site build:

``` bash
Rscript scripts/quick_rating_plot.R tt2085059 "Black Mirror"
```

This writes `data/<slug>_ep_ratings.csv` and
`imdb_rating_plot_files/<title>.png`, then opens the PNG. Add `--pr` to
also register the show with the weekly scraper and the shows manifest,
commit on a new branch off `origin/main`, and open a PR that adds it to
the page.

Without a local R setup (e.g. from a phone or a cloud coding agent),
open a PR that only adds the show’s row to `scripts/shows_manifest.R`
and to the scraper’s show list. `quick-rating-plot.yml` fetches the data
on GitHub Actions and comments the plot on the PR.

### L.A. Times 101 Data

`data/la_times_101.json` (the data behind the [L.A. Times 101 Restaurant
Tracker](https://cavandonohoe.github.io/la_times_101.html)) is rebuilt
from the published lists in two steps:

1.  `--scrape` reads the restaurant names from each edition’s page and
    snapshots them in `data/la_times_101_source_names.json`.
2.  The build derives first appearances, comebacks, and previous-edition
    picks from that snapshot plus the hand-kept
    `data/la_times_101_overrides.csv` (renames, shared slots, 2020
    non-restaurant honorees).

``` bash
Rscript scripts/build_la_times_101.R           # derive from the snapshot
Rscript scripts/build_la_times_101.R --scrape  # re-fetch the pages first
```

A new edition needs one row in `la101_editions()`, any overrides its
names need, and neighborhoods in `data/la_times_101_geography.json`. The
build stops with the missing names if either is incomplete.

### Chase Statement Parser

The Chase statement parser is a local utility for turning Chase credit
card statement PDFs into a transaction workbook. It is designed so the
repo can keep reusable code without committing private finance data.

Privacy rules:

- Do not commit statement PDFs, generated workbooks, exported
  transaction CSVs, or Google Sheet URLs.
- Keep personal owner rules in `config/chase_owner_rules.csv`; that file
  is ignored by git.
- Use `config/chase_owner_rules.example.csv` as the tracked starting
  rules file for non-sensitive patterns and labels.

Parse statements locally:

``` bash
Rscript scripts/parse_chase_statements.R \
  --rules config/chase_owner_rules.csv \
  --out data/chase_tx.xlsx \
  statements/*.pdf
```

Upload an already-generated workbook to a Google Sheet:

``` bash
Rscript scripts/upload_chase_tx_to_gsheet.R \
  data/chase_tx.xlsx \
  "https://docs.google.com/spreadsheets/d/YOUR_SHEET_ID/edit"
```

The R parser is the canonical workflow. The Python parser supports the
same rules CSV format, but the R path is what this repo validates with
synthetic tests.

Parsing real PDFs with the R script requires the optional `pdftools`
package and its system Poppler libraries. The synthetic tests do not
require PDF parsing dependencies.

Run the synthetic parser smoke test:

``` bash
Rscript tests/test_chase_parser.R
```

### Project Structure

- `*.Rmd` files: Individual pages of the website. These stay at the top
  level because `rmarkdown::render_site()` only renders root Rmds and
  each page’s URL comes from its file name.
- `_site.yml`: Site configuration and navigation
- `_common.R`: Common R code (Google auth setup for CI)
- `header/header.html`: HTML header with meta tags and favicons
- `include_footer.html`: Footer with contact links
- `css/`: Page styles (footer, home, Learn R, CV)
- `.github/workflows/`: GitHub Actions workflows for CI/CD
- `data/`: Data files used by various pages
- `scripts/`: Build, refresh, and utility scripts
- `scripts/web_scraping/`: Scrapers behind the IMDb, box office, and
  AVCA pages
- `apps/`: Self-contained Shiny apps (`podcast-dashboard/`,
  `streaming-history/`)
- `movie-ranker/`, `detour-finder/`, `qr-xray/`: side apps kept at the
  top level (detour-finder and qr-xray are served at `/detour-finder/`
  and `/qr-xray/`; movie-ranker deploys from its own root)
- `analysis/`, `projects/`: one-off analyses and generators
- `docs/`: Contributor guide, Actions schedule, and runbooks
- `tests/`: R and Python tests run by `test.yml`
- `tools/tohs-apps-script/`: Google Apps Script for the TOHS reunion

### Deployment

The site is automatically deployed to GitHub Pages via GitHub Actions
when changes are pushed to the `main` branch. See the Automation section
above for the full list of workflows.

## License

This repository is dual-licensed to cover both its code and its written
content:

- **Code** (R, R Markdown chunks, scripts, workflows, and configuration)
  is licensed under the [MIT License](LICENSE).
- **Content** (prose, articles, images, and the CV) is licensed under
  [Creative Commons Attribution 4.0 International (CC BY
  4.0)](LICENSE-CONTENT.md).

In short: reuse the code freely with attribution and no warranty, and
share or adapt the writing and images as long as you give credit.
