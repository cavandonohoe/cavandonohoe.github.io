# Keep pre-reorg URLs working on the published site.
#
# Run after rmarkdown::render_site(), from the repo root. Files that moved
# into subfolders are copied back to their old URLs inside _site/, and the
# two Markdown docs that render_site() used to publish at the site root get
# redirect pages pointing at their new home on GitHub.

site_dir <- "_site"
if (!dir.exists(site_dir)) stop("No _site directory; run render_site() first.")

# new path in _site -> old path in _site
aliases <- c(
  "apps/podcast-dashboard" = "podcast-dashboard",
  "apps/streaming-history" = "streaming-history",
  "scripts/web_scraping" = "web_scraping",
  "css/cv.css" = "cv_stuff/cv_css.css"
)

for (new in names(aliases)) {
  from <- file.path(site_dir, new)
  to <- file.path(site_dir, aliases[[new]])
  if (!file.exists(from)) {
    message("legacy_paths: skipping missing ", from)
    next
  }
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (dir.exists(from)) {
    unlink(to, recursive = TRUE)
    dir.create(to, recursive = TRUE)
    file.copy(list.files(from, full.names = TRUE), to, recursive = TRUE)
  } else {
    file.copy(from, to, overwrite = TRUE)
  }
}

repo_blob <- "https://github.com/cavandonohoe/cavandonohoe.github.io/blob/main/"
redirects <- c(
  "ACTIONS_SCHEDULE.html" = "docs/ACTIONS_SCHEDULE.md",
  "CONTRIBUTING.html" = "docs/CONTRIBUTING.md"
)

for (page in names(redirects)) {
  target <- paste0(repo_blob, redirects[[page]])
  html <- c(
    "<!DOCTYPE html>",
    "<html lang=\"en\">",
    "<head>",
    "<meta charset=\"utf-8\">",
    "<title>Moved</title>",
    sprintf("<link rel=\"canonical\" href=\"%s\">", target),
    sprintf("<meta http-equiv=\"refresh\" content=\"0; url=%s\">", target),
    "<meta name=\"robots\" content=\"noindex\">",
    "</head>",
    "<body>",
    sprintf("<p>This page moved to <a href=\"%s\">%s</a>.</p>", target, target),
    "</body>",
    "</html>"
  )
  writeLines(html, file.path(site_dir, page))
}

message("legacy_paths: wrote ", length(aliases), " aliases and ",
        length(redirects), " redirects")
# temp: preview comment test
