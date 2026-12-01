# GitHub Actions schedule

The automation clock for [Cavan's website](https://cavandonohoe.github.io): **28 scheduled workflows, 29 cron rules**, plus workflows triggered by pushes, PRs, issues, or other workflows.

Checked against `main` on **2026-10-08** ([source snapshot](https://github.com/cavandonohoe/cavandonohoe.github.io/commit/4960c97e0bd23e251a4ceda81640590f9f3f1a90)). The YAML files in [.github/workflows/](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/) are the source of truth.

## Reading the clock

- **UTC is the source of truth.** GitHub evaluates every cron expression in UTC, so the **UTC** column and the cron never move.
- **Pacific times are a convenience view in PDT (UTC−7).** Pacific daylight time ends on **November 1, 2026**; from then until DST resumes on March 14, 2027, every run starts **one hour earlier** in Pacific time (PST, UTC−8). For example, 16:43 UTC is 09:43 PDT but 08:43 PST. The charts are drawn in PDT.
- Each diamond is a **scheduled start**, not a measured runtime. Chart dates are illustrative; the pattern repeats at the cadence shown.
- Scheduled runs can be delayed. Spaced start times do not guarantee that one workflow finishes before the next starts.
- Workflows with `workflow_dispatch` can also be run from the [Actions tab](https://github.com/cavandonohoe/cavandonohoe.github.io/actions).
- Charts are embedded SVG images so they display without Mermaid support. Expand **Mermaid source** below each image to inspect the diagram code.
- This is a documentation snapshot. Update the tables, Mermaid source, and chart images when a workflow's triggers change.

## Throughout the day

| Workflow | UTC | Pacific time (PDT) | Cron | Result |
|---|---|---|---|---|
| [TOHS reunion](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_tohs_reunion.yml) | Every hour at :23 | Every hour at :23 | `23 * * * *` | Refresh coverage; deploy if published snapshot differs |
| [Personal movie rankings](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_movie_ranker_personal.yml) | 00:37, 06:37, 12:37, 18:37 | 05:37, 11:37, 17:37, 23:37 | `37 */6 * * *` | Refresh rankings; request site build when changed |

The daily chart includes all four movie-ranking runs. The hourly reunion check is omitted from the chart to keep it readable.

## Daily rhythm

![Daily scheduled starts in Pacific daylight time](../images/actions-schedule/daily.svg)

<details>
<summary>Mermaid source</summary>

```mermaid
gantt
    title Daily scheduled starts (Pacific daylight time)
    dateFormat YYYY-MM-DD HH:mm
    axisFormat %H:%M
    todayMarker off
    section Six-hour refresh
    Movie rankings 17h37 :milestone, rank0, 2026-10-05 17:37, 0m
    Movie rankings 23h37 :milestone, rank1, 2026-10-05 23:37, 0m
    Movie rankings 05h37 :milestone, rank2, 2026-10-05 05:37, 0m
    Movie rankings 11h37 :milestone, rank3, 2026-10-05 11:37, 0m
    section Daily refreshes
    Saved podcasts 01h23 :milestone, daily0, 2026-10-05 01:23, 0m
    Developer year in review 01h37 :milestone, daily1, 2026-10-05 01:37, 0m
    Site sanity build 05h11 :milestone, daily2, 2026-10-05 05:11, 0m
    Personal changelog 09h31 :milestone, daily3, 2026-10-05 09:31, 0m
    Lately feed 09h43 :milestone, daily4, 2026-10-05 09:43, 0m
    Activity art 10h07 :milestone, daily5, 2026-10-05 10:07, 0m
```

</details>

| Workflow | Pacific calendar | UTC | Pacific time (PDT) | Cron | Result |
|---|---|---|---|---|---|
| [Saved podcasts](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_saved_episodes.yml) | Daily | 08:23 | 01:23 | `23 8 * * *` | Refresh JSON and redeploy Shiny dashboard |
| [Developer year in review](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/year-in-review.yml) | Daily | 08:37 | 01:37 | `37 8 * * *` | Commit current-year stats (daily); previous-year snapshot (annual) |
| [Site sanity build](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/pages-rmarkdown.yml) | Daily | 12:11 | 05:11 | `11 12 * * *` | Render and validate; no deployment |
| [Personal changelog](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/personal-changelog.yml) | Daily | 16:31 | 09:31 | `31 16 * * *` | Commit changelog JSON; request site build when changed |
| [Lately feed](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/lately.yml) | Daily | 16:43 | 09:43 | `43 16 * * *` | Commit recent-activity summary; request site build when changed |
| [Activity art](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/activity-art.yml) | Daily | 17:07 | 10:07 | `7 17 * * *` | Commit activity SVG; request site build when changed |

## Weekly rhythm

These runs are in addition to the hourly and daily work above. Monday has the largest cluster of scheduled checks and data refreshes.

![Weekly scheduled starts in Pacific daylight time](../images/actions-schedule/weekly.svg)

<details>
<summary>Mermaid source</summary>

```mermaid
gantt
    title Weekly scheduled starts (Pacific daylight time)
    dateFormat YYYY-MM-DD HH:mm
    axisFormat %a %H:%M
    todayMarker off
    section Monday
    IMDb episode ratings 01h23 :milestone, week1_0, 2026-10-05 01:23, 0m
    Watched TV episodes 01h41 :milestone, week1_1, 2026-10-05 01:41, 0m
    Exceptional IMDb episodes 02h17 :milestone, week1_2, 2026-10-05 02:17, 0m
    Repo size 06h44 :milestone, week1_3, 2026-10-05 06:44, 0m
    Broken links 07h13 :milestone, week1_4, 2026-10-05 07:13, 0m
    Supabase keepalive 07h17 :milestone, week1_5, 2026-10-05 07:17, 0m
    Accessibility audit 08h21 :milestone, week1_6, 2026-10-05 08:21, 0m
    My Maps export 10h17 :milestone, week1_7, 2026-10-05 10:17, 0m
    section Tuesday
    CV PDF / DOCX 04h33 :milestone, week2_0, 2026-10-06 04:33, 0m
    section Thursday
    Shiny app traffic 07h19 :milestone, week4_0, 2026-10-08 07:19, 0m
    section Saturday
    S&P 500 / VOO 06h29 :milestone, week6_0, 2026-10-10 06:29, 0m
    section Sunday
    Sitemap 06h37 :milestone, week0_0, 2026-10-11 06:37, 0m
    Commit activity charts 06h41 :milestone, week0_1, 2026-10-11 06:41, 0m
    Weekly Wrapped 09h17 :milestone, week0_2, 2026-10-11 09:17, 0m
```

</details>

| Workflow | Pacific calendar | UTC | Pacific time (PDT) | Cron | Result |
|---|---|---|---|---|---|
| [IMDb episode ratings](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_imdb_ratings.yml) | Mon | 08:23 | 01:23 | `23 8 * * 1` | Refresh ratings; request site build when changed |
| [Watched TV episodes](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_watched_episodes.yml) | Mon | 08:41 | 01:41 | `41 8 * * 1` | Refresh episodes; request site build when changed |
| [Exceptional IMDb episodes](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_imdb_exceptional_episodes.yml) | Mon | 09:17 | 02:17 | `17 9 * * 1` | Validate official datasets; publish results and request site build |
| [Repo size](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/repo-size.yml) | Mon | 13:44 | 06:44 | `44 13 * * 1` | Upload report; may open threshold issue |
| [Broken links](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/link-check.yml) | Mon | 14:13 | 07:13 | `13 14 * * 1` | Upload report; open or update issue on broken links |
| [Supabase keepalive](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/ping-movie-ranker-supabase.yml) | Mon | 14:17 | 07:17 | `17 14 * * 1` | Read one row to keep database active |
| [Accessibility audit](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/pa11y.yml) | Mon | 15:21 | 08:21 | `21 15 * * 1` | Upload report; open or update issue on errors |
| [My Maps export](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_mymaps_export.yml) | Mon | 17:17 | 10:17 | `17 17 * * 1` | Refresh KML/CSV; request site build when changed |
| [CV PDF / DOCX](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/rebuild_cv.yml) | Tue | 11:33 | 04:33 | `33 11 * * 2` | Open PR for meaningful CV changes |
| [Shiny app traffic](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/shiny-traffic.yml) | Thu | 14:19 | 07:19 | `19 14 * * 4` | Commit shinyapps.io traffic history; no site build |
| [S&P 500 / VOO](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_sp500.yml) | Sat | 13:29 | 06:29 | `29 13 * * 6` | Refresh prices; request site build when changed |
| [Sitemap](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/refresh-sitemap.yml) | Sun | 13:37 | 06:37 | `37 13 * * 0` | Commit sitemap; request site build when changed |
| [Commit activity charts](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/refresh-commit-activity.yml) | Sun | 13:41 | 06:41 | `41 13 * * 0` | Re-knit README and charts; request site build when changed |
| [Weekly Wrapped](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/weekly-wrapped.yml) | Sun | 16:17 | 09:17 | `17 16 * * 0` | Commit weekly activity snapshot |

**Dependabot is separate:** [.github/dependabot.yml](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/dependabot.yml) checks GitHub Actions dependencies on **Mondays at 10:00 America/Los_Angeles**, opening grouped update PRs as needed. It runs at 10:00 Pacific.

## Monthly rhythm

![Monthly scheduled starts in Pacific daylight time](../images/actions-schedule/monthly.svg)

<details>
<summary>Mermaid source</summary>

```mermaid
gantt
    title Monthly scheduled starts (Pacific daylight time)
    dateFormat YYYY-MM-DD HH:mm
    axisFormat %d %b
    todayMarker off
    section Monthly data
    Confederate statues (day 1, 07h17) :milestone, month0, 2026-10-01 07:17, 0m
    US rental markets (day 5, 07h47) :milestone, month1, 2026-10-05 07:47, 0m
    Top 1000 box office (day 8, 05h41) :milestone, month2, 2026-10-08 05:41, 0m
    Top 250 + Rotten Tomatoes (day 12, 06h53) :milestone, month3, 2026-10-12 06:53, 0m
    Director filmographies (day 17, 07h07) :milestone, month4, 2026-10-17 07:07, 0m
```

</details>

| Workflow | Pacific calendar | UTC | Pacific time (PDT) | Cron | Result |
|---|---|---|---|---|---|
| [Confederate statues](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_confederate_statues_data.yml) | Day 1 | 14:17 | 07:17 | `17 14 1 * *` | Refresh CSV; request site build when changed |
| [US rental markets](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_us_rentals.yml) | Day 5 | 14:47 | 07:47 | `47 14 5 * *` | Refresh Zillow data; request site build when changed |
| [Top 1000 box office](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_top1000_box_office.yml) | Day 8 | 12:41 | 05:41 | `41 12 8 * *` | Refresh box office and caches; request site build when changed |
| [Top 250 + Rotten Tomatoes](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_top250_with_rt.yml) | Day 12 | 13:53 | 06:53 | `53 13 12 * *` | Refresh ratings; request site build when changed |
| [Director filmographies](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_director_filmographies.yml) | Day 17 | 14:07 | 07:07 | `7 14 17 * *` | Refresh TMDb data; request site build when changed |

## Annual checkpoints

| Workflow | Pacific calendar | UTC | Pacific time (PDT) | Cron | Result |
|---|---|---|---|---|---|
| [Best Picture winners](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/update_best_picture_winners.yml) | Mar 23 | 16:23 | 09:23 | `23 16 23 3 *` | Open PR if winners data changed |
| [Developer year in review](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/year-in-review.yml) | Jan 1 | 17:13 | 09:13 (PST) | `13 17 1 1 *` | Commit current-year stats (daily); previous-year snapshot (annual) |

The daily Developer year in review run updates the current UTC calendar year. Its January 1 run snapshots the year that just ended. Manual runs also support a chosen year or a full historical backfill.

## Workflows without a clock

| Workflow | Trigger | Purpose |
|---|---|---|
| [Site deploy and previews](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/pages-branch-previews.yml) | Push to `main`; PR activity and closure; manual | Publish production, create PR previews, and clean up closed previews |
| [Lighthouse](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/lighthouse.yml) | PR activity; completed site-deploy workflow; manual | Audit PR previews and successful production build artifacts |
| [R lint](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/lint.yml) | PR touching matching R/Rmd or lint configuration files; manual | Lint changed files |
| [Rmd smoke test](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/pr-smoke.yml) | PR touching matching Rmd or site configuration files; manual | Render changed Rmd pages |
| [R tests](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/test.yml) | Push/PR touching matching test, R script, or hook files; manual | Run hook smoke test and R tests |
| [Spell check](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/typos.yml) | PR; manual | Check spelling |
| [PR labeler](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/labeler.yml) | PR target activity | Apply labels based on changed paths |
| [Project case studies](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/project-case-studies.yml) | Push to `main`; manual | Refresh project metadata |
| [Data question intake](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/data-question.yml) | Issue opened | Acknowledge supported public-data questions |
| [Shared data refresh](https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/.github/workflows/refresh-data.yml) | Called by another workflow | Shared refresh, validation, commit, and build-dispatch logic; no independent schedule |

Some scheduled workflows also have event triggers: the site sanity build and commit charts run on matching pushes; saved podcasts run on dashboard/workflow pushes; Lately runs when its workflow changes; broken-link and repo-size checks also run on PRs; reunion, exceptional episodes, and year-in-review have scoped PR validation triggers. See each linked YAML for path filters and job conditions.

## Refresh versus publish

The daily **site sanity build does not deploy**. Production publishing belongs to `pages-branch-previews.yml`.

A data commit and a published page are separate steps. Many refresh workflows explicitly dispatch the site build after changes because pushes made with `GITHUB_TOKEN` do not trigger ordinary downstream push workflows. Saved podcasts redeploy their Shiny app instead. CV and Best Picture winners open PRs for review.

Activity art, the personal changelog, Lately, and the commit-activity charts dispatch a production deploy only when they actually push a commit, and skip the commit entirely when nothing but a generated timestamp changed. Weekly Wrapped, Shiny app traffic, and project case studies write data the site does not render, so they do not dispatch a deploy. Developer year in review commits generated output without explicitly dispatching the site deployment.
