# Synthetic data only.
source("../../apps/streaming-history/artist_streaks.R")
source("../../scripts/spotify_page_data.R")

testthat::test_that("page data holds aggregates only and round-trips", {
  plays <- data.frame(
    date = as.Date(c("2023-05-01", "2024-02-01", "2024-02-02", "2024-03-01")),
    month = as.Date(c("2023-05-01", "2024-02-01", "2024-02-01", "2024-03-01")),
    kind = c("music", "music", "podcast", "music"),
    artist = c("A", "B", NA, "A"),
    show = c(NA, NA, "Show", NA),
    min_played = c(3, 4, 30, 2),
    played_at = "2024-01-01T00:00:00Z",
    title = "Secret title",
    platform = "ios"
  )
  meta <- list(
    synthetic = FALSE, imported_at = "2024-04-01T00:00:00Z",
    first_stream = "2023-05-01", last_stream = "2024-03-01"
  )
  pd <- build_spotify_page_data(plays, meta)

  all_cols <- unlist(lapply(pd[names(pd) != "meta"], names))
  testthat::expect_false(any(c("played_at", "title", "platform") %in% all_cols))
  testthat::expect_equal(pd$meta$n_streams, 4L)
  testthat::expect_equal(pd$meta$music_minutes, 9)
  testthat::expect_equal(pd$top_artists$name, c("A", "B"))
  testthat::expect_equal(pd$top_shows$name, "Show")
  testthat::expect_equal(pd$streaks$artist[pd$streaks$latest == 2L], "A")

  out <- tempfile("spotify")
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  write_spotify_page_data(pd, out)
  back <- read_spotify_page_data(out)
  testthat::expect_setequal(names(back), names(pd))
  testthat::expect_equal(nrow(back$annual_ranks), nrow(pd$annual_ranks))
})
