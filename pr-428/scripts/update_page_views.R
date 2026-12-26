# Refresh data/page_views.json from the GA4 Data API.
#
# Pulls the last 30 days of page views per page path and outbound clicks per
# link URL (GA4 enhanced measurement "click" events, which is how visits to
# externally hosted apps like the Connect Cloud calculators show up), ranks
# them with rank_card_keys(), and writes only the rank order to
# data/page_views.json. The file is rewritten only when the ranking changes,
# so unchanged days produce no commit and no redeploy.
#
# It also writes site-level aggregates (totals, a daily series, top pages,
# channels, countries, devices) to data/site_traffic.json for the public
# site_traffic.html page. Those are aggregate counts only: no user ids, no
# cities, no referrer URLs, and PR-preview paths are filtered out.
#
# Env:
#   GA4_PROPERTY_ID                 numeric GA4 property id (required)
#   GOOGLE_APPLICATION_CREDENTIALS  path to the service-account JSON key; the
#                                   account needs Viewer access on the property
#   PAGE_VIEWS_WINDOW_DAYS          lookback window, default 30
#   PAGE_VIEWS_OUT                  output path, default data/page_views.json
#   SITE_TRAFFIC_OUT                output path, default data/site_traffic.json

source("scripts/project_cards.R")

property_id <- Sys.getenv("GA4_PROPERTY_ID")
if (!nzchar(property_id) || !grepl("^[0-9]+$", property_id)) {
  stop("GA4_PROPERTY_ID must be set to the numeric GA4 property id")
}
key_path <- Sys.getenv("GOOGLE_APPLICATION_CREDENTIALS")
if (!nzchar(key_path) || !file.exists(key_path)) {
  stop("GOOGLE_APPLICATION_CREDENTIALS must point to a service-account JSON key")
}
window_days <- as.integer(Sys.getenv("PAGE_VIEWS_WINDOW_DAYS", "30"))
out_path <- Sys.getenv("PAGE_VIEWS_OUT", "data/page_views.json")
traffic_path <- Sys.getenv("SITE_TRAFFIC_OUT", "data/site_traffic.json")

token <- gargle::credentials_service_account(
  scopes = "https://www.googleapis.com/auth/analytics.readonly",
  path = key_path
)
if (is.null(token)) stop("Could not authenticate the service account")
access_token <- token$credentials$access_token

run_report <- function(body) {
  url <- sprintf(
    "https://analyticsdata.googleapis.com/v1beta/properties/%s:runReport",
    property_id
  )
  resp <- httr2::request(url) |>
    httr2::req_auth_bearer_token(access_token) |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  rows <- httr2::resp_body_json(resp)$rows
  if (is.null(rows)) {
    return(data.frame(dim = character(), count = numeric()))
  }
  data.frame(
    dim = vapply(rows, function(r) r$dimensionValues[[1]]$value, character(1)),
    count = vapply(rows, function(r) as.numeric(r$metricValues[[1]]$value), numeric(1))
  )
}

date_range <- list(list(startDate = sprintf("%ddaysAgo", window_days), endDate = "today"))

pages <- run_report(list(
  dateRanges = date_range,
  dimensions = list(list(name = "pagePath")),
  metrics = list(list(name = "screenPageViews")),
  limit = 1000
))
clicks <- run_report(list(
  dateRanges = date_range,
  dimensions = list(list(name = "linkUrl")),
  metrics = list(list(name = "eventCount")),
  dimensionFilter = list(filter = list(
    fieldName = "eventName",
    stringFilter = list(value = "click")
  )),
  limit = 1000
))
cat(sprintf("GA4 rows: %d page paths, %d outbound link URLs\n", nrow(pages), nrow(clicks)))

ranking <- rank_card_keys(
  data.frame(path = pages$dim, count = pages$count),
  data.frame(url = clicks$dim, count = clicks$count)
)
if (length(ranking) == 0) {
  stop("GA4 returned no ranked pages; refusing to overwrite the ranking")
}
ranking <- utils::head(ranking, 200)

if (identical(read_card_ranking(out_path), ranking)) {
  cat("Ranking unchanged; leaving", out_path, "as is.\n")
} else {
  payload <- list(
    source = "GA4 page views + outbound clicks",
    window_days = window_days,
    updated = format(Sys.Date()),
    ranking = ranking
  )
  jsonlite::write_json(payload, out_path, auto_unbox = TRUE, pretty = TRUE)
  cat("Wrote", length(ranking), "ranked keys to", out_path, "\n")
}

# Site traffic aggregates -------------------------------------------------

# Run a report and return one column per dimension and metric (metrics as
# numbers). Works for zero-dimension total reports too.
run_table <- function(dimensions = character(), metrics, days, limit = 1000,
                      order_by = NULL) {
  body <- list(
    dateRanges = list(list(startDate = sprintf("%ddaysAgo", days), endDate = "yesterday")),
    metrics = lapply(metrics, function(m) list(name = m)),
    # Keep PR-preview traffic out of the public numbers.
    dimensionFilter = list(notExpression = list(filter = list(
      fieldName = "pagePath",
      stringFilter = list(matchType = "BEGINS_WITH", value = "/pr-")
    ))),
    limit = limit
  )
  if (length(dimensions) > 0) body$dimensions <- lapply(dimensions, function(d) list(name = d))
  if (!is.null(order_by)) {
    body$orderBys <- list(list(metric = list(metricName = order_by), desc = TRUE))
  }
  url <- sprintf(
    "https://analyticsdata.googleapis.com/v1beta/properties/%s:runReport",
    property_id
  )
  resp <- httr2::request(url) |>
    httr2::req_auth_bearer_token(access_token) |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  rows <- httr2::resp_body_json(resp)$rows
  cols <- c(dimensions, metrics)
  if (is.null(rows)) {
    out <- as.data.frame(setNames(rep(list(character()), length(cols)), cols))
  } else {
    out <- lapply(seq_along(dimensions), function(i) {
      vapply(rows, function(r) r$dimensionValues[[i]]$value, character(1))
    })
    out <- c(out, lapply(seq_along(metrics), function(i) {
      vapply(rows, function(r) as.numeric(r$metricValues[[i]]$value), numeric(1))
    }))
    out <- as.data.frame(setNames(out, cols))
  }
  for (m in metrics) out[[m]] <- as.numeric(out[[m]])
  out
}

top_n <- function(df, by, n) utils::head(df[order(-df[[by]]), , drop = FALSE], n)

core <- c("activeUsers", "sessions", "screenPageViews")
totals <- lapply(c(d7 = 7, d30 = 30, d365 = 365), function(d) {
  t <- run_table(metrics = core, days = d)
  if (nrow(t) == 0) as.list(setNames(rep(0, length(core)), core)) else as.list(t[1, ])
})

daily <- run_table("date", core, days = 365)
daily$date <- format(as.Date(daily$date, "%Y%m%d"))
daily <- daily[order(daily$date), , drop = FALSE]

page_rows <- run_table("pagePath", c("screenPageViews", "activeUsers"), days = 30)
page_rows$key <- card_key(page_rows$pagePath)
page_rows <- page_rows[!is.na(page_rows$key), , drop = FALSE]
pages_30 <- data.frame(
  page = names(tapply(page_rows$screenPageViews, page_rows$key, sum)),
  views = as.numeric(tapply(page_rows$screenPageViews, page_rows$key, sum))
)
pages_30 <- top_n(pages_30, "views", 20)

channels <- top_n(run_table("sessionDefaultChannelGroup", "sessions", days = 30), "sessions", 10)
countries <- top_n(run_table("country", "activeUsers", days = 30), "activeUsers", 10)
devices <- top_n(run_table("deviceCategory", "activeUsers", days = 30), "activeUsers", 5)

traffic <- list(
  source = "Google Analytics 4",
  updated = format(Sys.Date()),
  note = "Through yesterday. PR-preview pages excluded.",
  totals = totals,
  daily = daily,
  top_pages_30d = pages_30,
  channels_30d = channels,
  countries_30d = countries,
  devices_30d = devices
)
jsonlite::write_json(traffic, traffic_path, auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("Wrote site traffic aggregates to", traffic_path, "\n")
