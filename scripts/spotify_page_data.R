#!/usr/bin/env Rscript
# spotify_page_data.R
#
# Turns the private streaming-history ingest output into the small, public
# aggregates behind spotify_history.Rmd. Run it after
# scripts/ingest_streaming_history.R whenever a new Spotify export arrives,
# then commit data/spotify/.
#
# Usage:
#   Rscript scripts/spotify_page_data.R [in_dir] [out_dir]
#
#   [in_dir]   ingest output (default: apps/streaming-history/data)
#   [out_dir]  public aggregates (default: data/spotify)
#
# Only aggregates are written: monthly minutes by kind, top artists and shows,
# annual top-20 artist ranks, and streaks. No per-stream rows, timestamps,
# track titles, platforms, or countries leave the private ingest output.

spotify_top_n <- 25L

# Build the public aggregates from the tidy ingest tables. Sourced by the page
# (to fall back to the synthetic sample) and by the CLI below.
build_spotify_page_data <- function(plays, meta, top_n = spotify_top_n) {
  plays$date <- as.Date(plays$date)
  plays$month <- as.Date(plays$month)

  monthly <- plays |>
    dplyr::group_by(month, kind) |>
    dplyr::summarise(
      plays = dplyr::n(),
      minutes = round(sum(min_played, na.rm = TRUE), 1),
      .groups = "drop"
    ) |>
    dplyr::arrange(month, kind)

  top_by <- function(kind_value, col) {
    plays |>
      dplyr::filter(kind == kind_value, !is.na(.data[[col]])) |>
      dplyr::group_by(name = .data[[col]]) |>
      dplyr::summarise(
        plays = dplyr::n(),
        minutes = round(sum(min_played, na.rm = TRUE), 1),
        .groups = "drop"
      ) |>
      dplyr::arrange(dplyr::desc(minutes), name) |>
      utils::head(top_n)
  }

  ranks <- annual_artist_ranks(plays)
  last_year <- lubridate::year(as.Date(meta$last_stream))
  annual_ranks <- ranks |>
    dplyr::filter(position <= 20L) |>
    dplyr::mutate(minutes = round(minutes, 1)) |>
    dplyr::arrange(year, position)

  public_meta <- list(
    synthetic = isTRUE(meta$synthetic),
    timezone = "UTC",
    imported_at = meta$imported_at,
    first_stream = meta$first_stream,
    last_stream = meta$last_stream,
    n_streams = nrow(plays),
    total_minutes = round(sum(plays$min_played, na.rm = TRUE)),
    music_minutes = round(sum(plays$min_played[plays$kind == "music"], na.rm = TRUE)),
    podcast_minutes = round(
      sum(plays$min_played[plays$kind == "podcast"], na.rm = TRUE)
    ),
    audiobook_minutes = round(
      sum(plays$min_played[plays$kind == "audiobook"], na.rm = TRUE)
    )
  )

  list(
    meta = public_meta,
    monthly = monthly,
    top_artists = top_by("music", "artist"),
    top_shows = top_by("podcast", "show"),
    annual_ranks = annual_ranks,
    streaks = artist_streak_summary(ranks, last_year)
  )
}

write_spotify_page_data <- function(page_data, out_dir) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  for (name in setdiff(names(page_data), "meta")) {
    readr::write_csv(page_data[[name]], file.path(out_dir, paste0(name, ".csv")))
  }
  jsonlite::write_json(
    page_data$meta, file.path(out_dir, "meta.json"),
    auto_unbox = TRUE, pretty = TRUE
  )
}

read_spotify_page_data <- function(dir) {
  csvs <- c("monthly", "top_artists", "top_shows", "annual_ranks", "streaks")
  out <- lapply(csvs, function(name) {
    readr::read_csv(file.path(dir, paste0(name, ".csv")), show_col_types = FALSE)
  })
  names(out) <- csvs
  c(list(meta = jsonlite::fromJSON(file.path(dir, "meta.json"))), out)
}

if (sys.nframe() == 0L) {
  for (pkg in c("dplyr", "jsonlite", "lubridate", "readr")) {
    if (!requireNamespace(pkg, quietly = TRUE)) stop("Missing package: ", pkg)
  }
  script_dir <- dirname(normalizePath(sub(
    "^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]
  )))
  source(file.path(script_dir, "..", "apps", "streaming-history", "artist_streaks.R"))

  args <- commandArgs(trailingOnly = TRUE)
  in_dir <- if (length(args) >= 1) args[1] else "apps/streaming-history/data"
  out_dir <- if (length(args) >= 2) args[2] else "data/spotify"
  if (!file.exists(file.path(in_dir, "meta.json"))) {
    stop("No ingest output in ", in_dir, ". Run scripts/ingest_streaming_history.R first.")
  }

  meta <- jsonlite::fromJSON(file.path(in_dir, "meta.json"))
  plays <- readr::read_csv(file.path(in_dir, "plays.csv"), show_col_types = FALSE)
  page_data <- build_spotify_page_data(plays, meta)
  write_spotify_page_data(page_data, out_dir)
  cat(sprintf(
    "Wrote public Spotify aggregates for %s to %s (UTC) to %s\n",
    meta$first_stream, meta$last_stream, out_dir
  ))
}
