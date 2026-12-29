# Annual artist rankings from the imported, de-duplicated listening log.
# Keep this helper inside the app so local and deployed bundles use the same code.
annual_artist_ranks <- function(plays) {
  plays |>
    dplyr::filter(
      kind == "music", !is.na(date), !is.na(artist), nzchar(trimws(artist)),
      is.finite(min_played), min_played > 0
    ) |>
    dplyr::mutate(year = lubridate::year(date)) |>
    dplyr::group_by(year, artist) |>
    dplyr::summarise(minutes = sum(min_played), .groups = "drop") |>
    dplyr::group_by(year) |>
    dplyr::arrange(dplyr::desc(minutes), artist, .by_group = TRUE) |>
    dplyr::mutate(position = dplyr::row_number()) |>
    dplyr::ungroup()
}

artist_streak_summary <- function(ranked, latest_year, top_n = 20L) {
  top <- ranked |>
    dplyr::filter(position <= top_n) |>
    dplyr::arrange(artist, year)

  if (!nrow(top)) {
    return(tibble::tibble(
      artist = character(), longest = integer(), longest_start = integer(),
      longest_end = integer(), latest = integer(), years_in_top = integer()
    ))
  }

  top |>
    dplyr::group_by(artist) |>
    dplyr::mutate(run = cumsum(c(TRUE, diff(year) != 1L))) |>
    dplyr::group_by(artist, run) |>
    dplyr::summarise(
      start = min(year), end = max(year), length = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::group_by(artist) |>
    dplyr::arrange(dplyr::desc(length), dplyr::desc(end), .by_group = TRUE) |>
    dplyr::summarise(
      longest = dplyr::first(length),
      longest_start = dplyr::first(start),
      longest_end = dplyr::first(end),
      latest = sum(length[end == latest_year]),
      years_in_top = sum(length),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(longest), dplyr::desc(latest),
                   dplyr::desc(years_in_top), artist)
}
