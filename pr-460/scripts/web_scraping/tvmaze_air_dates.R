`%>%` <- magrittr::`%>%`

# -----------------------------------------------------------------------------
# Episode air dates from TVmaze.
#
# IMDb's dataset dumps only carry an episode's start year, so full air dates
# come from TVmaze's free public API (no key), which can look a show up by its
# IMDb id: https://www.tvmaze.com/api
#
# TVmaze allows about 20 calls per 10 seconds per IP; each show costs two
# calls, so tvmaze_air_dates() sleeps a little after each one.
# -----------------------------------------------------------------------------

TVMAZE_API_URL <- "https://api.tvmaze.com"

tvmaze_get <- function(path, query = list()) {
  resp <- httr2::request(TVMAZE_API_URL) %>%
    httr2::req_url_path_append(path) %>%
    httr2::req_url_query(!!!query) %>%
    httr2::req_user_agent("cavandonohoe.github.io/tvmaze-air-dates") %>%
    httr2::req_timeout(60) %>%
    httr2::req_retry(
      max_tries = 4,
      is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503)
    ) %>%
    httr2::req_perform()
  Sys.sleep(0.6)
  httr2::resp_body_json(resp, simplifyVector = TRUE)
}

# One row per regular (non-special) episode: season, episode, air_date (Date).
# Episodes TVmaze has no date for come back as NA.
tvmaze_air_dates <- function(imdb_id) {
  show <- tvmaze_get("lookup/shows", list(imdb = imdb_id))
  eps <- tvmaze_get(file.path("shows", show$id, "episodes"))

  if (!length(eps) || !nrow(eps)) {
    return(tibble::tibble(
      season = integer(), episode = integer(), air_date = as.Date(character())
    ))
  }

  tibble::tibble(
    season = as.integer(eps$season),
    episode = as.integer(eps$number),
    air_date = suppressWarnings(as.Date(eps$airdate))
  ) %>%
    dplyr::filter(!is.na(season), !is.na(episode)) %>%
    dplyr::distinct(season, episode, .keep_all = TRUE)
}

# Add an air_date column to IMDb episode rows by matching season + episode.
# If TVmaze is unreachable, fall back to dates already in `existing` so a bad
# week never wipes dates that were committed before.
add_air_dates <- function(episodes, imdb_id, existing = NULL) {
  dates <- tryCatch(tvmaze_air_dates(imdb_id), error = function(e) {
    message("  TVmaze lookup failed for ", imdb_id, ": ", conditionMessage(e))
    NULL
  })

  out <- episodes %>% dplyr::select(-dplyr::any_of("air_date"))
  out <- if (is.null(dates)) {
    out %>% dplyr::mutate(air_date = as.Date(NA))
  } else {
    out %>% dplyr::left_join(dates, by = c("season", "episode"))
  }

  # IMDb and TVmaze sometimes number seasons differently (Futurama), so a
  # season + episode match can land on the wrong episode. Drop any date more
  # than a year away from IMDb's own air year.
  if ("episode_year" %in% names(out)) {
    off <- abs(as.integer(format(out$air_date, "%Y")) - as.integer(out$episode_year)) > 1
    out$air_date[!is.na(off) & off] <- NA
  }

  if (!is.null(existing) && "air_date" %in% names(existing)) {
    old <- existing %>%
      dplyr::transmute(
        season = as.integer(season),
        episode = as.integer(episode),
        old_air_date = as.Date(air_date)
      )
    out <- out %>%
      dplyr::left_join(old, by = c("season", "episode")) %>%
      dplyr::mutate(air_date = dplyr::coalesce(air_date, old_air_date)) %>%
      dplyr::select(-old_air_date)
  }

  out
}
