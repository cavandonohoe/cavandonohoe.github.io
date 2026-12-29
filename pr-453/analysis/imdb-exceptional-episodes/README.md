# IMDb exceptional episodes

Which popular TV shows have episodes rated at least 9.7 on IMDb, and how many?

The tables below are generated from `results/` by `readme.py`, which the weekly refresh runs, so
they always match the latest committed snapshot. Don't edit between the markers by hand. For the
full interactive results, see the website page:
[imdb_exceptional_episodes.html](https://cavandonohoe.github.io/imdb_exceptional_episodes.html).

## Latest snapshot

<!-- BEGIN SNAPSHOT TABLES -->
_Snapshot: 28 December 2026 (UTC). Updated automatically by the weekly refresh._

**1,373 shows** are eligible: 1,159 TV series and 214 miniseries.

| Episode votes | Qualifying shows | Share of 1,373 | Exceptional episodes |
|---|---:|---:|---:|
| ≥1,000 | 100 | 7.28% | 278 |
| **≥5,000 (primary)** | **82** | **5.97%** | **247** |
| ≥10,000 | 60 | 4.37% | 180 |

### Saved cohort comparison

The saved CSV has 250 distinct show IDs; 218 meet the series-vote cutoff.

| Episode votes | Saved cohort: all 250, shows / episodes | Saved cohort: 218 eligible, shows / episodes | Outside saved cohort: 1,155 eligible, shows / episodes |
|---|---:|---:|---:|
| ≥1,000 | 56 / 213 | 54 / 191 | 46 / 87 |
| ≥5,000 | 50 / 175 | 49 / 174 | 33 / 73 |
| ≥10,000 | 39 / 141 | 39 / 141 | 21 / 39 |

At the primary threshold, 49/218 saved eligible shows (22.48%) have exceptional episodes, versus 33/1,155 (2.86%) outside it. A saved-cohort-only analysis would omit 33 of the 82 qualifying shows and 73 of the 247 exceptional episodes.

### Leading shows (primary episode count)

| Show | Exceptional episodes |
|---|---:|
| One Piece | 38 |
| Attack on Titan | 14 |
| Game of Thrones | 11 |
| Naruto: Shippuden | 11 |
| Black Clover | 9 |
| My Hero Academia | 8 |
| Better Call Saul | 7 |
| Mr. Robot | 6 |
| Person of Interest | 6 |
| Star Wars: The Clone Wars | 6 |

Examples outside the saved cohort: Black Clover, My Hero Academia, Person of Interest, Star Wars: The Clone Wars, JoJo's Bizarre Adventure, Buffy the Vampire Slayer, Dragon Ball Super, Bleach.
<!-- END SNAPSHOT TABLES -->

## Definitions

A show is **eligible** if it is a TV series or miniseries with **25,000 or more series votes**, at
least one linked episode, and at least one rated episode. There are no language, country,
animation, documentary, or genre exclusions. Other title types are excluded. Series votes are votes
for the show itself, not a sum of episode votes.

An **exceptional episode** has an IMDb weighted rating of **at least 9.7**. Inclusive comparisons
use the one-decimal rating supplied by IMDb. Results are reported at three episode-vote thresholds:
at least 1,000, at least 5,000 (the **primary** threshold), and at least 10,000. These are
descriptive popularity and rating filters, not a statistical guarantee of quality.

## Cohort comparison

The live IMDb Top 250 TV chart could not be retrieved (the chart and public endpoint return HTTP
403), so no current Top 250 cohort is used. No list was reconstructed by sorting bulk ratings.

Instead, the repository CSV `data/top250_imdb_series.csv` is treated as a **historical saved
cohort**. `results/cohort_summary.csv` compares four groups at each threshold, using current
official episode ratings for every group (not the old CSV ratings):

- `broader_eligible`: all eligible shows
- `saved_cohort_all`: every show in the saved CSV, eligible or not
- `saved_cohort_eligible`: saved-cohort shows that meet the series-vote cutoff
- `outside_saved_cohort`: eligible shows not in the saved CSV

The comparison shows how much an analysis limited to the saved cohort would miss. It cannot
establish the exact omissions from today's Top 250 until that cohort is verified.

## Validation and data limits

Existing repository CSVs are checks, not the universe or rating source. Each saved CSV row is
matched to an official episode by series ID + season + episode, and the match status, rating, and
vote differences are written to `results/validation_summary.csv` and
`results/validation_episode_matches.csv`. Because the CSVs lack episode IDs, this is a provisional
identity check; renumbering can also create differences. Differences need not indicate errors: the
official daily data and historical CSVs describe different times. Stored CSVs with zero votes
cannot be trusted for episode-vote eligibility.

Official episode IDs uniquely define episode counts. Missing season/episode numbers remain in the
official universe; specials and season-zero entries are not excluded. A rating record is required.
No exact air-date field is available in these downloads, so no release-date filter is applied. A
show with no exceptional episodes remains in the denominator. Long-running shows have more
opportunities for high-rated episodes, so raw episode counts are not a normalized quality ranking.
Vote cutoffs do not eliminate organized voting or fandom effects.

## Files

- `results/eligible_series.csv`: every eligible show, series ratings/votes, linked/rated episode
  coverage, and counts at all three thresholds.
- `results/primary_exceptional_episodes.csv`: exceptional episodes at the primary threshold in
  eligible shows.
- `results/exceptional_episodes.csv`: episodes rated at least 9.7 with at least 1,000 votes across
  the broader universe and saved validation cohort; filter `eligible_series=True` for the broader
  analysis.
- `results/cohort_summary.csv`: counts and denominators for each threshold and cohort.
- `results/validation_summary.csv` and `results/validation_episode_matches.csv`: CSV comparisons;
  these can overlap across files and should not be summed as unique episodes.
- `results/manifest.json`: analysis time, dataset SHA-256 hashes, HTTP metadata (including each
  download's Last-Modified and x-amz-meta-run-date headers), eligible title-type counts, and
  repository commit.

## Reproducibility

Run with Python 3.11+ from the repository root (no third-party packages required):

```sh
python analysis/imdb-exceptional-episodes/download.py
python analysis/imdb-exceptional-episodes/analyze.py
```

The input downloads are ignored by Git. Output CSVs and metadata go to this directory's `results/`
folder; validation reads existing CSVs from the repository's `data/` directory.
`analyze.py --data-dir PATH --output-dir PATH` supports an existing snapshot and a separate output
directory.

Downloads change daily, so reruns against a later snapshot can change counts. Later repository CSV
edits can also change validation results independently of official dataset updates. Raw downloads
are not bundled. The original 3 October 2026 report is preserved in git history (commit `432afab3`).

Official sources: https://data.imdb.com/non-commercial-datasets/ and https://datasets.imdbws.com/ .
Comparison target (not currently retrievable): https://www.imdb.com/chart/toptv/ .

## Website page

`imdb_exceptional_episodes.Rmd` renders the latest snapshot into the website, with a show
leaderboard, searchable show and episode tables, vote-threshold tabs, and a historical cohort
comparison. `scripts/imdb_exceptional_metrics.R` recomputes counts in R and the page checks them
against the saved sensitivity summary. Rendering does not download bulk data. The page is linked
from the homepage and Projects menu.

The show table and download include exceptional episodes as a percentage of all linked episodes.
Each vote-threshold numerator is divided by `linked_episodes`, including unrated entries and any
upcoming placeholders. Zero-total denominators produce a missing percentage. The page includes a
percentage leaderboard alongside raw counts. Plotly charts disable wheel zoom and drag gestures and
allow vertical touch scrolling. Count bars permanently display episode counts and series votes;
percentage bars display numerator, denominator, and percentage.

On narrow screens, both charts place permanent title and metric labels above each bar and expand
vertically to fit them. Chart and widget heights are updated together. Tables collapse secondary
columns into expandable row details instead of requiring horizontal scrolling.

## Automatic refresh

`update_imdb_exceptional_episodes.yml` runs a weekly refresh on Mondays at 09:17 UTC, plus manual
**Run workflow** runs on `main`. It downloads the three official bulk datasets, recomputes all
exports, validates unique IDs, vote cutoffs, cohort totals, percentages, provenance, and a 20%
eligible-series shrink guard, regenerates this README's snapshot tables, then commits only result
files and this README. Failed downloads or validation leave
the previous published snapshot intact. Raw inputs are temporary and never committed.

A successful data commit explicitly dispatches the site build with `deploy_root=true`, so the
production page updates even though a GitHub token commit does not trigger the ordinary push
workflow. No additional secret is required. The page reads its snapshot date from the manifest.
This does not attempt to refresh live Top 250 membership, which remains a historical comparison.

Local refresh: `python analysis/imdb-exceptional-episodes/refresh.py`. Use `--data-dir PATH` to
reuse downloaded inputs, or `--validate-only analysis/imdb-exceptional-episodes/results` to check a
saved snapshot. `refresh.py --output-dir PATH` writes to a separate output directory and leaves
this README alone. To regenerate the README tables from the committed results without a refresh,
run `python analysis/imdb-exceptional-episodes/readme.py`. Fixture tests
run on PRs without downloading the large datasets.

To test the full import on a PR, add the `test-imdb-import` label to a same-repository PR. The
preview job runs the real downloads and analysis using the PR code, validates against the committed
baseline, and uploads an `imdb-test-snapshot` artifact retained for seven days. It verifies that
published result files remain unchanged and does not commit or deploy. Removing the label skips
full downloads on future PR runs.
