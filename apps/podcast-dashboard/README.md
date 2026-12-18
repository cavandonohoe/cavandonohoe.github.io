# Saved Podcast Episodes (Shiny)

An interactive dashboard of my saved Spotify podcast episodes: filter by
show, episode length, and date saved; search titles and descriptions; and
see episode counts, listening hours, and how saving activity trends over
time.

## Data

`data/saved_episodes.json` starts from the Account Data export's
`YourLibrary.json` for saved membership, titles, shows, and Spotify IDs. The
daily `update_saved_episodes` workflow then calls the Spotify Web API, refreshes
metadata (dates, descriptions, durations) for known episodes, and **appends**
newly saved ones. `meta.export_n_episodes` is the export's count; the rest were
added by the API. Spotify's saved-episodes paging is unreliable (each page size
returns a different partial slice), so the refresh pages at several sizes and
keeps the union. Finishing or unsaving an episode drops it from the API; once an
episode the API previously returned is missing on two runs in a row, it gets
`removed_at` and the dashboard hides it (the row stays in the JSON and comes
back if the API returns it again). Episodes the API has never returned are only
corrected by the next export import, except that the refresh also looks each
one up individually (`GET /v1/episodes/{id}`; the batch endpoint is forbidden
for this app). That backfills release dates, lengths, and descriptions, and an
episode Spotify answers 404 for (pulled or region-locked) gets `unavailable_at`
and is hidden too. The dashboard footer shows
both the export import date and the latest API refresh that changed the data.
The API refresh only rewrites the file (and redeploys) when episodes change.

Unknown lengths and saved dates remain null and are included in filters by
default. Disable "Include unknown lengths / saved dates" for complete metadata
only. Duration statistics use known values; the saved-date chart excludes unknown
dates. Listening history matches 202 current-library episodes, with export coverage
through October 21, 2026 (imported October 22, 2026).

To refresh from an Account Data ZIP, then rebuild listening aggregates:

```sh
python3 apps/podcast-dashboard/tools/import_library.py "/path/to/my_spotify_data.zip" --as-of 2026-10-25
python3 apps/podcast-dashboard/tools/import_history.py "/path/to/Spotify Extended Streaming History"
```

The export is the source of truth as of `--as-of`, the day Spotify generated
it (check the "your data is ready" email; without the flag it falls back to
the `YourLibrary.json` timestamp inside the ZIP). API evidence from after that
day still wins: episodes the refresh hid after `--as-of` (finished or unsaved
since) stay hidden, and episodes saved after it stay listed. Everything else
follows the export. `meta.export_as_of` records the snapshot date and
`meta.generated_at` the import date; neither is a saved date.
Only episode fields are imported; unrelated account data stays out of the repo.
No live credentials are used at runtime.

## Completion cutoff

I listen oldest publication date first, not oldest saved. After a listening
session, record the oldest episode still in the queue; everything published
strictly before its release date is treated as finished:

```sh
python3 apps/podcast-dashboard/tools/set_cutoff.py --show "Planet Money" \
  --title "Exact episode title" --released 2026-03-14
python3 apps/podcast-dashboard/tools/set_cutoff.py --clear
```

The tool matches the show and title (case and spacing don't matter) against
`data/saved_episodes.json` and refuses to write if nothing matches, the title is
ambiguous, or the stored release date disagrees with `--released`. It writes
`data/completion_cutoff.json` (`cutoff`, the `boundary` episode, and
`confirmed_at`); editing that file by hand works too, and `"cutoff": null` turns
it off. Neither the daily API refresh nor the export import touches this file,
so the cutoff survives both. Commit it like any other data change.

The dashboard hides episodes with a day-precision release date before the
cutoff from the queue, and its counts, hours, charts, and table all use that
same set. The boundary episode and anything released the same day stay. Unknown
or year/month-only release dates stay listed rather than guessing. The rows are
not deleted, removal tracking and listening history are unaffected, and a
sidebar checkbox shows the finished episodes again. The footer and data note
state the active cutoff and how many episodes it hides.

## Run locally

```r
shiny::runApp("apps/podcast-dashboard")
```

## Deploy

Deployed to Posit Connect Cloud (migrated from shinyapps.io). The
`update_saved_episodes.yml` workflow redeploys it with `rsconnect`, using the
`RSCONNECT_CLIENT_ID` / `RSCONNECT_CLIENT_SECRET` secrets and the
`RSCONNECT_USERNAME` / `PODCAST_DASHBOARD_CONTENT_ID` variables.

To deploy by hand, point the local deployment record at the Connect Cloud
content first (rsconnect 1.11.0 or newer), or `deployApp()` creates a duplicate
item instead of updating the app:

```r
rsconnect::migrateToConnectCloud(
  "apps/podcast-dashboard",
  contentId = "<content-id from the Connect Cloud URL>"
)
rsconnect::deployApp("apps/podcast-dashboard")
```

Live: https://cavandonohoe-podcast-dashboard.share.connect.posit.cloud/ (the old
shinyapps.io URL redirects here once the migration is finalized)

## Listening history

The dashboard joins `data/listening_history.json` to the saved snapshot by
Spotify episode ID. It adds recorded listening minutes, event counts, first/last
played dates (UTC), and playback start/end reason counts. All listening metrics
follow the existing filters and the listening-history filter. Saved duration
is labeled separately from actual recorded listening time.

Missing matches remain unknown, not zero or "unplayed". History can predate
saving; partial/repeat plays do not prove completion. The export coverage dates
are its outer bounds, not a guarantee of continuous history.

To regenerate the aggregate after replacing the saved snapshot or downloading
another extended-history export (Python 3.9+):

```sh
python3 apps/podcast-dashboard/tools/import_history.py "/path/to/Spotify Extended Streaming History"
```

The importer reads audio and video files at the top level of the export folder
(not subfolders), counts a play once per timestamp, URI, and `ms_played`, and
writes per-episode aggregates only for IDs already in the saved snapshot. It
also writes `daily` podcast totals (UTC date, minutes played, distinct episodes
that played to the end) over every episode played, saved or not; music is
excluded. Raw exports, IP addresses, devices, and individual plays are not
published. Start/end reasons retain Spotify's raw codes and counts; they are not
completion labels.

### Listening rate

The "Listening rate" card shows finished episodes and minutes per day over the
last 7, 30, and 90 days of the history export, plus a daily minutes chart. It
ignores the sidebar filters. Files without `daily` totals fall back to the
saved-episode aggregates, crediting each episode's time and finish to its last
play day, which undercounts episodes that already left the library.
