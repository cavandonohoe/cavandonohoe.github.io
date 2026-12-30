# Spotify Streaming History (Shiny)

A dashboard of my full Spotify listening history: minutes per month (music
vs podcast), top artists, top podcast shows, annual top-20 artist streaks,
and a searchable stream log.

## Data

Unlike the saved-episodes dashboard (which uses the Web API), the full
listening history is **not** available through any Spotify API. It only
comes from Spotify's GDPR data export:

1. Go to spotify.com > Account > **Privacy settings**.
2. Request **Extended streaming history** (not just "Account data").
3. Spotify emails a download link within ~30 days.
4. Unzip it; you'll get `Streaming_History_Audio_*.json` files.

Then ingest into the tidy CSVs this app reads:

```bash
Rscript scripts/ingest_streaming_history.R /path/to/unzipped_export \
  apps/streaming-history/data
```

That writes `plays.csv`, `monthly.csv`, `top_artists.csv`, `top_shows.csv`,
and `meta.json` into `apps/streaming-history/data/`. That folder holds your full
personal play log, so it is **gitignored**: it stays on your machine and is
bundled only when you deploy the app yourself.

Options and conventions:

- Point the script at the export folder itself. Subfolders are not read, so a
  second unzipped copy does not double count.
- The same play repeated across overlapping exports (same timestamp, item URI,
  and `ms_played`) is kept once.
- `--min-ms=30000` drops very short streams (Spotify counts a stream at 30
  seconds); the default keeps everything.
- Audiobook chapters (`audiobook_*` fields) are a separate `audiobook` kind.
- All dates and times are **UTC**, as recorded by Spotify.

The committed `sample-data/` folder holds a tiny **synthetic** sample. When
`data/` is absent the app falls back to it and shows a "Synthetic sample data"
banner, so the public repo never contains real listening history.

## Annual artist recap

The recap ranks music artists by total minutes in each UTC calendar year,
breaking exact ties by artist name. It uses all imported listening history
rather than the sidebar filters. Each consecutive calendar year in the top
20 adds to a streak; a missing year or a rank below the top 20 breaks it.
The latest streak ends in the last imported calendar year. The first and
last years may contain partial data, so interpret those ranks as provisional.
The chart shows top-20 positions only, with gaps when an artist falls out of
the top 20 or has no observed listening. The recap is hidden for synthetic
sample data. No real recap or play log is committed to the public repo.

## Static site page

The public site shows the same summaries as a static page,
`spotify_history.Rmd`, so it doesn't need a running Shiny app. After each
ingest, write the public aggregates and commit them:

```bash
Rscript scripts/spotify_page_data.R apps/streaming-history/data data/spotify
git add data/spotify
```

`data/spotify/` holds only monthly minutes by kind, the top 25 artists and
shows, annual top-20 artist ranks, and streaks. No per-stream rows,
timestamps, track titles, platforms, or countries are written. Until
`data/spotify/` exists the page builds the same tables from `sample-data/`
and shows the synthetic banner. The site rebuilds the page on its normal
deploy; there is no separate workflow.

This Shiny app stays for local use against the full play log (date and kind
filters, searchable stream log).

## Run locally

```r
shiny::runApp("apps/streaming-history")
```

## Deploy

```r
rsconnect::deployApp(
  appDir = "apps/streaming-history",
  appName = "streaming-history",
  server = "connect.posit.cloud"
)
```
