# Tab "Streets": which offenses happen on each Bronx block, and when?
# Data: data/street_*.rds, made by R_Scripts/Street/DV_Street_Dashboard_Data.R
#       data/subway_stations.rds, made by R_Scripts/Subway/DV_Subway_Dashboard_Data.R
# Ids:  every input and output id starts with "street_"


# Data
street_blocks   <- read_data("street_blocks.rds")
street_counts   <- read_data("street_counts.rds")
subway_stations <- read_data("subway_stations.rds")   # the 2 Bronx subway stations with the most complaints
street_precinct_map <- read_data("bronx_precinct_map.rds")   # the 12 Bronx precincts (sf), made by
                                                                 # R_Scripts/Victims/DV_Victim_Dashboard_Data.R
precinct_bbox <- sf::st_bbox(street_precinct_map)


DOT_RADIUS <- 4
MIN_BLOCK_COUNT <- 5

# Offense menu: offenses ordered from most to least street complaints in the area,
# keeping only those that put at least one dot on the map (a block needs at least
# 5 complaints of the offense to be drawn)
offenses_with_dots <- function(counts) {
  with_dots <- counts |>
    count(offense, block, wt = n) |>
    filter(n >= MIN_BLOCK_COUNT) |>
    distinct(offense)
  counts |>
    count(offense, wt = n, sort = TRUE) |>
    filter(offense %in% with_dots$offense) |>
    pull(offense)
}
offenses <- offenses_with_dots(street_counts)   # 26 of the 48 street offenses

# Same classes for every offense and precinct, so a colour always means the same count
pal <- colorBin(c("#ffeda0", "#feb24c", "#e31a1c", "#4a0013"),
                domain = c(MIN_BLOCK_COUNT, max(street_blocks$total)),
                bins = c(MIN_BLOCK_COUNT, 10, 25, 50, 100, 250, max(street_blocks$total)))


# Page
streets_ui <- function() {
  layout_sidebar(
    sidebar = sidebar(
      width = 340,
      selectInput("street_offense", "Offense", c("All offenses", offenses)),
      checkboxInput("street_stations", "Show the 2 Bronx subway stations with the most complaints", TRUE),
      strong("Precinct"),
      leafletOutput("street_precinct_map", height = 260),
      helpText("Click a precinct to show only its blocks; click it again for the whole Bronx."),
      helpText("Click a block on the map to see its offenses and hours.",
               "Click a bar of the offense chart to show that offense on the map (click it again for all offenses).",
               "Before the first click, the charts show the whole Bronx (or the selected precinct).",
               "Blocks of about 100 m with at least 5 street complaints.",
               "Only complaints recorded on the street (not in homes, shops or the subway).")
    ),
    h5(textOutput("street_place")),
    layout_columns(
      col_widths = c(8, 4),
      dv_card("Which street offenses happen on each Bronx block?",
              leafletOutput("street_map"), height = 520),
      dv_card("Top offense types on the street (click a bar)",
              plotlyOutput("street_offense_chart"), height = 520)
    ),
    dv_card("Street complaints by hour of the day",
            dv_chart_title("street_hour_title"),
            plotOutput("street_hour_chart"), height = 420),
    helpText(caption)
  )
}


# Logic
# street_precinct: the selected precinct, made in app.R so that the Overview tab can set it too
streets_server <- function(input, output, session, street_precinct) {

  output$street_precinct_map <- renderLeaflet({
    leaflet(street_precinct_map, options = dv_map_options(locked = TRUE)) |>   # no zoom, no drag
      addTiles(options = tileOptions(opacity = 0.45)) |>
      addPolygons(layerId = ~precinct,                       # the id of the click
                  color = dv_navy, weight = 1, fillColor = dv_grey, fillOpacity = 0.25,
                  label = ~paste("Precinct", precinct),
                  highlightOptions = highlightOptions(weight = 3, fillOpacity = 0.45)) |>
      addLabelOnlyMarkers(data = suppressWarnings(sf::st_point_on_surface(street_precinct_map)),
                          label = ~precinct,
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE,
                                                      direction = "center",
                                                      style = list("font-weight" = "bold",
                                                                   "font-size" = "10px"))) |>
      fitBounds(precinct_bbox[["xmin"]], precinct_bbox[["ymin"]],   # zoom to the Bronx
                precinct_bbox[["xmax"]], precinct_bbox[["ymax"]])
  })

  # Clicking a precinct selects it; clicking the selected one goes back to the whole Bronx
  observeEvent(input$street_precinct_map_shape_click, {
    id <- input$street_precinct_map_shape_click$id
    street_precinct(if (startsWith(id, "selected_")) "All precincts" else id)
  })

  # The selected precinct in orange
  observe({
    req(input$street_precinct_map_zoom)
    proxy <- leafletProxy("street_precinct_map") |> clearGroup("selected")
    req(street_precinct() != "All precincts")
    proxy |>
      addPolygons(data = filter(street_precinct_map, precinct == street_precinct()),
                  group = "selected", layerId = ~paste0("selected_", precinct),
                  color = dv_orange, weight = 3, fillColor = dv_orange, fillOpacity = 0.45,
                  label = ~paste0("Precinct ", precinct, " (selected): click again for the whole Bronx"))
  })

  # Complaints of the selected precinct (all offenses)
  area_counts <- reactive({
    if (street_precinct() == "All precincts") street_counts
    else filter(street_counts, precinct == street_precinct())
  })

  menu_offenses <- reactive(offenses_with_dots(area_counts()))

  observeEvent(street_precinct(), {
    choices <- c("All offenses", menu_offenses())
    selected <- if (input$street_offense %in% choices) input$street_offense else "All offenses"
    updateSelectInput(session, "street_offense", choices = choices, selected = selected)
  }, ignoreInit = TRUE)

  # Clicking a bar of the offense chart selects that offense (key = offense);
  # clicking the selected offense again goes back to all offenses
  observeEvent(event_data("plotly_click", source = "street_bars"), {
    off <- event_data("plotly_click", source = "street_bars")$key
    if (off == input$street_offense) {
      updateSelectInput(session, "street_offense", selected = "All offenses")
    } else if (off %in% menu_offenses()) {
      updateSelectInput(session, "street_offense", selected = off)
    } else {
      showNotification(paste0("No block here has 5 or more ", tolower(off),
                              " complaints, so it has no dots on the map."), type = "warning")
    }
  })

  # of the selected offense only
  offense_counts <- reactive({
    if (input$street_offense == "All offenses") area_counts()
    else filter(area_counts(), offense == input$street_offense)
  })

  # One row per block on the map
  # n = its count of the selected offense (at least 5)
  map_blocks <- reactive({
    offense_counts() |>
      count(block, wt = n) |>
      filter(n >= MIN_BLOCK_COUNT) |>
      inner_join(street_blocks, by = "block") |>
      arrange(n)   # darkest blocks drawn last, on top
  })

  output$street_map <- renderLeaflet({
    req(nrow(map_blocks()) > 0)
    leaflet(map_blocks(), options = dv_map_options()) |>
      addTiles(options = tileOptions(opacity = 0.45)) |>     # OpenStreetMap, faded so the dots stand out
      addPolygons(data = bronx_mask, stroke = FALSE,         # dims everything outside the Bronx
                  fillColor = "white", fillOpacity = 0.75) |>
      addPolygons(data = bronx_outline, fill = FALSE,        # the Bronx boundary
                  color = dv_navy, weight = 2) |>
      addCircleMarkers(lng = ~block_lon, lat = ~block_lat,
                       layerId = ~block,                     # the id of the click
                       radius = DOT_RADIUS, stroke = FALSE,
                       fillColor = ~pal(n), fillOpacity = 0.9,
                       label = ~lapply(paste0("<b>", name, "</b><br>", n, " complaints<br>Precinct ",
                                              precinct), HTML)) |>
      addLegend(pal = pal, values = ~n, title = "Complaints<br>per block") |>
      fitBounds(min(map_blocks()$block_lon), min(map_blocks()$block_lat),   # zoom to the blocks shown
                max(map_blocks()$block_lon), max(map_blocks()$block_lat)) |>
      dv_bronx_min_zoom()
  })

  # Subway stations on top of the blocks (blue with a white border), shown or hidden by the checkbox.
  # input$street_map_zoom exists only once the map is drawn, so the stations are added
  # after the Streets tab is opened, and again after every redraw of the map.
  observe({
    req(input$street_map_zoom, nrow(map_blocks()) > 0)
    proxy <- leafletProxy("street_map") |> clearGroup("stations") |> removeControl("stations_legend")
    req(input$street_stations)
    proxy |>
      addCircleMarkers(data = subway_stations, lng = ~lon, lat = ~lat,
                       layerId = ~paste0("station_", station),   # not a block: clicking it does not change the charts
                       group = "stations",
                       radius = 5, color = "white", weight = 1.5, opacity = 1,
                       fillColor = dv_blue, fillOpacity = 1,
                       label = ~lapply(paste0("<b>", station, " subway station</b><br>",
                                              format(complaints, big.mark = ","), " subway complaints<br>",
                                              share_window, "% between 14:00 and 15:59"), HTML)) |>
      addLegend(colors = dv_blue, labels = "Top 2 subway stations", opacity = 1,
                position = "bottomright", layerId = "stations_legend")
  })

  clicked_block <- reactive({
    click <- input$street_map_marker_click
    if (is.null(click) || !click$id %in% map_blocks()$block) NULL else click$id
  })

  shown_counts <- reactive({
    if (is.null(clicked_block())) area_counts()
    else filter(area_counts(), block == clicked_block())
  })

  output$street_place <- renderText({
    where <- if (!is.null(clicked_block())) {
      b <- filter(street_blocks, block == clicked_block())
      paste0(b$name, " (precinct ", b$precinct, ")")
    } else if (street_precinct() == "All precincts") {
      "All Bronx street blocks"
    } else {
      paste("All street blocks of precinct", street_precinct())
    }
    total <- paste0(where, ": ", format(sum(shown_counts()$n), big.mark = ","), " street complaints")
    if (input$street_offense == "All offenses") return(total)
    n_off <- sum(shown_counts()$n[shown_counts()$offense == input$street_offense])
    paste0(total, ", ", format(n_off, big.mark = ","), " of them ", tolower(input$street_offense))
  })

  # Top offense types; the selected offense (or the top one) in orange
  output$street_offense_chart <- renderPlotly({
    d <- shown_counts() |>
      count(offense, wt = n) |>
      mutate(rank = min_rank(desc(n)))
    d <- filter(d, rank <= 8 | offense == input$street_offense)   # top 8, plus the selected offense
    d <- mutate(d, highlight = if (input$street_offense == "All offenses") n == max(n)
                               else offense == input$street_offense)

    # Short names, so the bars get more room in the narrow column (full name on hover)
    short_names <- c("Vehicle and Traffic Laws"             = "Traffic laws",
                     "Assault 3 & Related Offenses"         = "Assault 3",
                     "Criminal Mischief & Related Offenses" = "Criminal mischief",
                     "Grand Larceny of Motor Vehicle"       = "Car theft",
                     "Harrassment 2"                        = "Harassment",
                     "Miscellaneous Penal Law"              = "Misc. penal law",
                     "Offenses Against Public Administration" = "Public administration")
    d <- mutate(d, label = if_else(offense %in% names(short_names), short_names[offense], offense),
                   label = sapply(label, function(x) paste(strwrap(x, width = 16), collapse = "<br>")))
    p <- ggplot(d, aes(x = n, y = reorder(label, n), fill = highlight, key = offense,
                       text = paste0(offense, ": ", format(n, big.mark = ","), " street complaints"))) +
      geom_col(width = 0.6) +
      geom_text(aes(x = n + max(n) * 0.2, label = format(n, big.mark = ",")), size = 3) +
      scale_fill_manual(values = c(`TRUE` = dv_orange, `FALSE` = dv_grey), guide = "none") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.3)), n.breaks = 3,
                         labels = scales::label_comma()) +
      labs(x = "Street complaints", y = NULL) +
      theme_dv +
      theme(panel.grid.major.y = element_blank())
    # Fixed margins and label width, so the chart does not move inside its card
    # when the offense or precinct changes
    ggplotly(p, tooltip = "text", source = "street_bars") |>
      event_register("plotly_click") |>
      config(displayModeBar = FALSE) |>
      layout(showlegend = FALSE,
             margin = list(l = 125, r = 10, t = 10, b = 50),
             yaxis = list(automargin = FALSE, tickfont = list(size = 12)),
             xaxis = list(automargin = FALSE))
  })

  # Complaints by hour of the day, for the selected offense
  output$street_hour_title <- renderText({
    paste0("When it happens on the street: ", tolower(input$street_offense), ", by hour")
  })

  output$street_hour_chart <- renderPlot(res = 96, {
    d <- shown_counts()
    if (input$street_offense != "All offenses") d <- filter(d, offense == input$street_offense)
    d <- d |>
      filter(!is.na(hour)) |>
      count(hour, wt = n) |>
      right_join(data.frame(hour = 0:23), by = "hour") |>   # hours without complaints = 0
      mutate(n = coalesce(n, 0L))

    ggplot(d, aes(x = hour, y = n)) +
      geom_col(fill = dv_blue) +
      scale_x_continuous(breaks = seq(0, 21, 3)) +
      labs(x = "Hour of the day (time the offense happened)", y = "Street complaints",
           caption = "Unknown times are sometimes recorded as 0h or 12h.") +
      theme_dv
  })
}
