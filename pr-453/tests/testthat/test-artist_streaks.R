# Synthetic data only.
source("../../apps/streaming-history/artist_streaks.R")

testthat::test_that("annual artist ranks use calendar year and music minutes", {
  plays <- data.frame(
    date = as.Date(c(rep("2024-01-01", 24), "2025-01-01")),
    artist = c(sprintf("Artist %02d", 1:21), "Artist 02", "Podcast", NA, "Artist 21"),
    kind = c(rep("music", 22), "podcast", "music", "music"),
    min_played = c(rep(1, 21), 2, 999, 999, 5)
  )
  r <- annual_artist_ranks(plays)
  testthat::expect_equal(nrow(r), 22L)
  testthat::expect_equal(r$artist[r$year == 2024][1:2],
                         c("Artist 02", "Artist 01"))
  testthat::expect_equal(r$position[r$year == 2024 & r$artist == "Artist 21"], 21L)
  testthat::expect_equal(r$position[r$year == 2025], 1L)
})

testthat::test_that("streaks break at missing years and non-top ranks", {
  ranks <- data.frame(
    artist = c(rep("A", 5), rep("B", 3), "C"),
    year = c(2019, 2020, 2022, 2023, 2024, 2019, 2020, 2024, 2024),
    position = c(1, 20, 1, 21, 2, 2, 1, 3, 21)
  )
  s <- artist_streak_summary(ranks, 2024L)
  testthat::expect_equal(s$artist, c("A", "B"))
  testthat::expect_equal(s$longest, c(2L, 2L))
  testthat::expect_equal(s$latest, c(1L, 1L))
  testthat::expect_equal(s$years_in_top, c(4L, 3L))
  testthat::expect_equal(artist_streak_summary(ranks, 2025L)$latest, c(0L, 0L))
  testthat::expect_equal(nrow(artist_streak_summary(ranks[FALSE, ], 2024L)), 0L)
})

testthat::test_that("a continuous run extends through the latest year", {
  ranks <- data.frame(artist = "A", year = 2020:2026, position = 1:7)
  s <- artist_streak_summary(ranks, 2026L)
  testthat::expect_equal(s$latest, 7L)
  testthat::expect_equal(s$longest_start, 2020L)
  testthat::expect_equal(s$longest_end, 2026L)
})
