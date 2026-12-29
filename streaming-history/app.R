# Spotify Streaming History: Shiny dashboard
# Data: tidy CSVs produced by scripts/ingest_streaming_history.R from a
# Spotify "Extended Streaming History" GDPR export (the full listening log,
# which is NOT available through the Web API). See that script's header for
# how to request and ingest the export. Deploys to Posit Connect Cloud.
#
# Real ingest output goes to data/ (gitignored). Without it, the app falls back
# to the committed synthetic sample in sample-data/ and says so on the page.
# All dates and times are UTC, as recorded by Spotify.

library(shiny)
library(bslib)
library(jsonlite)
library(readr)
library(dplyr)
library(lubridate)
library(plotly)
library(DT)
library(scales)

source("artist_streaks.R", local = TRUE)

data_dir <- if (file.exists(file.path("data", "meta.json"))) "data" else "sample-data"

meta <- jsonlite::fromJSON(file.path(data_dir, "meta.json"))
is_sample <- data_dir == "sample-data" || isTRUE(meta$synthetic)
plays <- readr::read_csv(
  file.path(data_dir, "plays.csv"),
  show_col_types = FALSE
)
monthly <- readr::read_csv(
  file.path(data_dir, "monthly.csv"),
  show_col_types = FALSE
)
top_artists <- readr::read_csv(
  file.path(data_dir, "top_artists.csv"),
  show_col_types = FALSE
)
top_shows <- readr::read_csv(
  file.path(data_dir, "top_shows.csv"),
  show_col_types = FALSE
)

# Annual recap always uses the complete available import, not sidebar filters.
annual_ranks <- annual_artist_ranks(plays)
first_year <- lubridate::year(as.Date(meta$first_stream))
last_year <- lubridate::year(as.Date(meta$last_stream))
streaks <- artist_streak_summary(annual_ranks, last_year)

accent <- "#1DB954" # Spotify green

fmt_int <- function(x) format(round(x), big.mark = ",", trim = TRUE)

ui <- page_sidebar(
  title = "Spotify Streaming History",
  theme = bslib::bs_theme(
    version = 5, preset = "darkly", primary = accent
  ),
  sidebar = sidebar(
    title = "Filters",
    dateRangeInput(
      "dates", "Played between (UTC dates)",
      start = meta$first_stream, end = meta$last_stream
    ),
    checkboxGroupInput(
      "kinds", "Kind",
      choices = c("music", "podcast", "audiobook", "other"),
      selected = c("music", "podcast", "audiobook")
    ),
    hr(),
    tags$small(
      style = "color:#9a9a9a;",
      sprintf(
        paste(
          "Last imported %s \u00b7 Data through %s (UTC) \u00b7 %s streams",
          "\u00b7 Coverage starts %s (UTC)%s"
        ),
        meta$imported_at, meta$last_stream, fmt_int(meta$n_streams),
        meta$first_stream,
        if (is.null(meta$min_ms_played) || meta$min_ms_played == 0) {
          ""
        } else {
          sprintf(" \u00b7 Streams under %s ms excluded", fmt_int(meta$min_ms_played))
        }
      )
    )
  ),
  if (is_sample) {
    tags$div(
      class = "alert alert-warning", role = "note",
      tags$strong("Synthetic sample data. "),
      "These few streams are made up so the dashboard renders; they are not a real ",
      "listening history."
    )
  },
  bslib::layout_columns(
    fill = FALSE,
    bslib::value_box("Streams", textOutput("kpi_streams"), theme = "dark"),
    bslib::value_box("Total hours", textOutput("kpi_hours"), theme = "dark"),
    bslib::value_box("Music hours", textOutput("kpi_music"), theme = "dark"),
    bslib::value_box("Podcast hours", textOutput("kpi_pod"), theme = "dark")
  ),
  bslib::layout_columns(
    col_widths = c(12),
    bslib::card(
      bslib::card_header("Listening minutes per month by kind (UTC months)"),
      plotlyOutput("area_monthly", height = "320px")
    )
  ),
  bslib::layout_columns(
    col_widths = c(6, 6),
    bslib::card(
      bslib::card_header("Top artists by minutes"),
      plotlyOutput("bar_artists", height = "420px")
    ),
    bslib::card(
      bslib::card_header("Top podcast shows by minutes"),
      plotlyOutput("bar_shows", height = "420px")
    )
  ),
  bslib::card(
    bslib::card_header("Annual artist recap"),
    tags$p(
      sprintf(
        "Calendar years %s-%s (UTC), ranked by total minutes listened.",
        first_year, last_year
      ),
      "Uses the full import independently of the sidebar filters.",
      "First and last years may be partial; rankings and streaks are provisional",
      "where the history is incomplete."
    ),
    if (is_sample) {
      tags$p("Import your real history to see your personal recap.")
    } else if (!nrow(streaks)) {
      tags$p("No eligible music listening history is available.")
    } else {
      tagList(
        selectInput("recap_artist", "Artist", choices = streaks$artist),
        tags$h4(textOutput("recap_headline")),
        plotlyOutput("recap_rank", height = "320px"),
        tags$h5("Top-20 artist streaks"),
        DT::dataTableOutput("recap_streaks")
      )
    }
  ),
  bslib::card(
    bslib::card_header("Streams"),
    DT::dataTableOutput("tbl")
  )
)

server <- function(input, output, session) {
  filtered <- reactive({
    plays |>
      dplyr::filter(
        kind %in% input$kinds,
        date >= input$dates[1], date <= input$dates[2]
      )
  })

  output$kpi_streams <- renderText(fmt_int(nrow(filtered())))
  output$kpi_hours <- renderText(
    fmt_int(sum(filtered()$min_played, na.rm = TRUE) / 60)
  )
  output$kpi_music <- renderText({
    m <- filtered() |> dplyr::filter(kind == "music")
    fmt_int(sum(m$min_played, na.rm = TRUE) / 60)
  })
  output$kpi_pod <- renderText({
    p <- filtered() |> dplyr::filter(kind == "podcast")
    fmt_int(sum(p$min_played, na.rm = TRUE) / 60)
  })

  output$area_monthly <- renderPlotly({
    d <- filtered() |>
      dplyr::mutate(month = lubridate::floor_date(date, "month")) |>
      dplyr::group_by(month, kind) |>
      dplyr::summarise(minutes = sum(min_played, na.rm = TRUE), .groups = "drop")
    if (!nrow(d)) return(plotly_empty())
    plot_ly(
      d, x = ~month, y = ~minutes, color = ~kind, type = "bar"
    ) |>
      layout(
        barmode = "stack", xaxis = list(title = ""),
        yaxis = list(title = "Minutes"), legend = list(orientation = "h")
      )
  })

  output$bar_artists <- renderPlotly({
    d <- filtered() |>
      dplyr::filter(kind == "music", !is.na(artist)) |>
      dplyr::group_by(artist) |>
      dplyr::summarise(minutes = sum(min_played, na.rm = TRUE), .groups = "drop") |>
      dplyr::arrange(dplyr::desc(minutes)) |>
      head(20)
    if (!nrow(d)) return(plotly_empty())
    d$artist <- factor(d$artist, levels = rev(d$artist))
    plot_ly(
      d, x = ~minutes, y = ~artist, type = "bar",
      orientation = "h", marker = list(color = accent)
    ) |>
      layout(xaxis = list(title = "Minutes"), yaxis = list(title = ""))
  })

  output$bar_shows <- renderPlotly({
    d <- filtered() |>
      dplyr::filter(kind == "podcast", !is.na(show)) |>
      dplyr::group_by(show) |>
      dplyr::summarise(minutes = sum(min_played, na.rm = TRUE), .groups = "drop") |>
      dplyr::arrange(dplyr::desc(minutes)) |>
      head(20)
    if (!nrow(d)) return(plotly_empty())
    d$show <- factor(d$show, levels = rev(d$show))
    plot_ly(
      d, x = ~minutes, y = ~show, type = "bar",
      orientation = "h", marker = list(color = "#4a90d9")
    ) |>
      layout(xaxis = list(title = "Minutes"), yaxis = list(title = ""))
  })

  output$recap_headline <- renderText({
    req(input$recap_artist)
    d <- streaks |> dplyr::filter(artist == input$recap_artist)
    req(nrow(d) > 0)
    if (d$latest > 0) {
      sprintf(
        "%s: %d consecutive top-20 year(s) through %d",
        d$artist, d$latest, last_year
      )
    } else {
      sprintf(
        "%s: longest top-20 streak of %d year(s), %d-%d",
        d$artist, d$longest, d$longest_start, d$longest_end
      )
    }
  })

  output$recap_rank <- renderPlotly({
    req(input$recap_artist)
    d <- data.frame(year = seq.int(first_year, last_year)) |>
      dplyr::left_join(
        annual_ranks |> dplyr::filter(artist == input$recap_artist),
        by = "year"
      ) |>
      dplyr::mutate(
        top_position = ifelse(position <= 20L, position, NA_integer_),
        hover = sprintf("%d: #%d (%s minutes)", year, position, fmt_int(minutes))
      )
    plot_ly(
      d, x = ~year, y = ~top_position, text = ~hover,
      type = "scatter", mode = "lines+markers", connectgaps = FALSE,
      hoverinfo = "text", marker = list(color = accent, size = 9),
      line = list(color = accent)
    ) |>
      layout(
        xaxis = list(title = "", dtick = 1),
        yaxis = list(title = "Top-20 rank", range = c(20.5, 0.5),
                     tickvals = c(1, 5, 10, 15, 20))
      )
  })

  output$recap_streaks <- DT::renderDataTable({
    d <- streaks |>
      dplyr::transmute(
        Artist = artist,
        `Longest streak (years)` = longest,
        `Longest streak period` = paste(longest_start, longest_end, sep = "-"),
        `Latest streak (years)` = latest,
        `Total top-20 years` = years_in_top
      )
    DT::datatable(
      d, rownames = FALSE, options = list(pageLength = 15, order = list()),
      class = "compact stripe hover"
    )
  })

  output$tbl <- DT::renderDataTable({
    d <- filtered() |>
      dplyr::transmute(
        `Played at (UTC)` = format(played_at, "%Y-%m-%d %H:%M", tz = "UTC"),
        kind, title, source_name,
        min_played = round(min_played, 1)
      ) |>
      dplyr::arrange(dplyr::desc(`Played at (UTC)`))
    DT::datatable(
      d, rownames = FALSE,
      options = list(pageLength = 15, order = list(list(0, "desc"))),
      class = "compact stripe hover"
    )
  })
}

shinyApp(ui, server)
