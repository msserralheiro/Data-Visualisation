# Street tab of the dashboard
# Which offenses happen on each Bronx block, and when?
# Copy of DV_Street_Map_App.R that also marks the 2 Bronx subway stations with the most complaints (H1.3)
# Extra data: Dashboard/data/subway_stations.rds, made by R_Scripts/Subway/DV_Subway_Dashboard_Data.R

# Data:   Dashboard/data/street_*.rds, made by R_Scripts/Street/DV_Street_Dashboard_Data.R
# Run from the project root (open the .Rproj), as the other dashboard script.

# run once
# install.packages(c("leaflet", "shiny"))

library(shiny)
library(leaflet)
library(sf)        # the Bronx outline and mask are sf objects
library(ggplot2)
library(dplyr)


# Data
street_blocks <- readRDS("data/street_blocks.rds")
street_counts <- readRDS("data/street_counts.rds")
bronx_outline <- readRDS("data/bronx_outline.rds")
bronx_mask    <- readRDS("data/bronx_mask.rds")

precincts <- sort(unique(street_blocks$precinct))


dv_blue   <- "#2E75B6"
dv_orange <- "#E8792F"
dv_grey   <- "#9AA3AB"

DOT_RADIUS <- 4
MIN_BLOCK_COUNT <- 5

# Offenses that put at least one dot on the map: a block needs at least 5 complaints
# of the offense to be drawn, so offenses below that on every block are left out of the menu
offense_blocks <- street_counts |>
  count(precinct, offense, block, wt = n) |>
  filter(n >= MIN_BLOCK_COUNT)

offenses_with_dots <- function(blocks) {
  blocks |> count(offense, wt = n, sort = TRUE) |> pull(offense)
}
offenses <- offenses_with_dots(offense_blocks)   # 26 of the 48 street offenses

# Same classes for every offense and precinct, so a colour always means the same count.
pal <- colorBin(c("#ffeda0", "#feb24c", "#e31a1c", "#4a0013"),
                domain = c(MIN_BLOCK_COUNT, max(street_blocks$total)),
                bins = c(MIN_BLOCK_COUNT, 10, 25, 50, 100, 250, max(street_blocks$total)))

# The 2 Bronx subway stations with the most complaints (location, complaints, % between 14:00 and 15:59)
subway_stations <- readRDS("data/subway_stations.rds")

caption <- "Data: NYPD Complaint Data, NYC Open Data (street complaints reported from January 2024 to June 2026)"


# Page
ui <- fluidPage(
  titlePanel("Which offenses happen on each Bronx block, and when?"),
  sidebarLayout(
    sidebarPanel(
      selectInput("offense", "Offense", c("All offenses", offenses)),
      selectInput("precinct", "Precinct", c("All precincts", precincts)),
      checkboxInput("stations", "Show the 2 Bronx subway stations with the most complaints", TRUE),
      helpText("Click a block on the map to see its offenses and hours.",
               "Before the first click, the charts show the whole Bronx (or the selected precinct).",
               "Blocks of about 100 m with at least 5 street complaints.")),
    mainPanel(
      leafletOutput("map", height = 500),
      h4(textOutput("place")),
      plotOutput("offense_chart", height = 300),
      plotOutput("hour_chart", height = 250),
      helpText(caption))))

# Logic
server <- function(input, output, session) {

  # Menu of offenses for the selected precinct (only those with at least one dot there)
  observeEvent(input$precinct, {
    blocks <- if (input$precinct == "All precincts") offense_blocks
              else filter(offense_blocks, precinct == input$precinct)
    choices <- c("All offenses", offenses_with_dots(blocks))
    selected <- if (input$offense %in% choices) input$offense else "All offenses"
    updateSelectInput(session, "offense", choices = choices, selected = selected)
  }, ignoreInit = TRUE)

  # Complaints of the selected precinct (all offenses)
  area_counts <- reactive({
    if (input$precinct == "All precincts") street_counts
    else filter(street_counts, precinct == input$precinct)})

  # of the selected offense only
  offense_counts <- reactive({
    if (input$offense == "All offenses") area_counts()
    else filter(area_counts(), offense == input$offense)})

  # One row per block on the map
  # n = its count of the selected offense (at least 5)
  map_blocks <- reactive({
    offense_counts() |>
      count(block, wt = n) |>
      filter(n >= MIN_BLOCK_COUNT) |>
      inner_join(street_blocks, by = "block") |>
      arrange(n)   # darkest blocks drawn last, on top
  })

  output$map <- renderLeaflet({
    req(nrow(map_blocks()) > 0)
    leaflet(map_blocks()) |>
      addTiles(options = tileOptions(opacity = 0.45)) |>     # OpenStreetMap, faded so the dots stand out
      addPolygons(data = bronx_mask, stroke = FALSE,         # dims everything outside the Bronx
                  fillColor = "white", fillOpacity = 0.75) |>
      addPolygons(data = bronx_outline, fill = FALSE,        # the Bronx boundary
                  color = "#1B2A4A", weight = 2) |>
      addCircleMarkers(lng = ~block_lon, lat = ~block_lat,
                       layerId = ~block,                     # the id of the click
                       radius = DOT_RADIUS, stroke = FALSE,
                       fillColor = ~pal(n), fillOpacity = 0.9,
                       label = ~paste0(name, ": ", n, " complaints (precinct ", precinct, ")")) |>
      addLegend(pal = pal, values = ~n, title = "Complaints<br>per block") |>
      addLegend(colors = dv_blue, labels = "Top 2 subway stations", opacity = 1,
                position = "bottomright") |>
      fitBounds(min(map_blocks()$block_lon), min(map_blocks()$block_lat),   # zoom to the blocks shown
                max(map_blocks()$block_lon), max(map_blocks()$block_lat))
  })

  # Subway stations on top of the blocks (blue with a white border), shown or hidden by the checkbox
  observe({
    proxy <- leafletProxy("map") |> clearGroup("stations")
    req(input$stations, nrow(map_blocks()) > 0)   # map_blocks(): redraw after the map is rebuilt
    proxy |>
      addCircleMarkers(data = subway_stations, lng = ~lon, lat = ~lat,
                       layerId = ~paste0("station_", station),   # not a block: clicking it does not change the charts
                       group = "stations",
                       radius = 5, color = "white", weight = 1.5, opacity = 1,
                       fillColor = dv_blue, fillOpacity = 1,
                       label = ~paste0(station, " subway station: ", format(complaints, big.mark = ","),
                                       " subway complaints, ", share_window, "% between 14:00 and 15:59"))
  })

  clicked_block <- reactive({
    click <- input$map_marker_click
    if (is.null(click) || !click$id %in% map_blocks()$block) NULL else click$id
  })

  shown_counts <- reactive({
    if (is.null(clicked_block())) area_counts()
    else filter(area_counts(), block == clicked_block())
  })

  output$place <- renderText({
    where <- if (!is.null(clicked_block())) {
      b <- filter(street_blocks, block == clicked_block())
      paste0(b$name, " (precinct ", b$precinct, ")")
    } else if (input$precinct == "All precincts") {
      "All Bronx street blocks"
    } else {
      paste("All street blocks of precinct", input$precinct)
    }
    total <- paste0(where, ": ", format(sum(shown_counts()$n), big.mark = ","), " street complaints")
    if (input$offense == "All offenses") return(total)
    n_off <- sum(shown_counts()$n[shown_counts()$offense == input$offense])
    paste0(total, ", ", format(n_off, big.mark = ","), " of them ", tolower(input$offense))
  })

  # Top offense types; the selected offense (or the top one) in orange
  output$offense_chart <- renderPlot({
    d <- shown_counts() |>
      count(offense, wt = n) |>
      mutate(rank = min_rank(desc(n)))
    d <- filter(d, rank <= 8 | offense == input$offense)   # top 8, plus the selected offense
    d <- mutate(d, highlight = if (input$offense == "All offenses") n == max(n)
                               else offense == input$offense)

    ggplot(d, aes(x = n, y = reorder(offense, n), fill = highlight)) +
      geom_col() +
      geom_text(aes(label = format(n, big.mark = ",")), hjust = -0.2, size = 3.5) +
      scale_fill_manual(values = c(`TRUE` = dv_orange, `FALSE` = dv_grey), guide = "none") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(title = "Top offense types", x = "Street complaints", y = NULL) +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(face = "bold"),
            panel.grid.major.y = element_blank())
  })

  # Complaints by hour of the day, for the selected offense
  output$hour_chart <- renderPlot({
    d <- shown_counts()
    if (input$offense != "All offenses") d <- filter(d, offense == input$offense)
    d <- d |>
      filter(!is.na(hour)) |>
      count(hour, wt = n) |>
      right_join(data.frame(hour = 0:23), by = "hour") |>   # hours without complaints = 0
      mutate(n = coalesce(n, 0L))

    ggplot(d, aes(x = hour, y = n)) +
      geom_col(fill = dv_blue) +
      scale_x_continuous(breaks = seq(0, 21, 3)) +
      labs(title = paste0("When it happens: ", tolower(input$offense), ", by hour"),
           x = "Hour of the day (time the offense happened)", y = "Street complaints",
           caption = "Unknown times are sometimes recorded as 0h or 12h.") +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(face = "bold"),
            plot.caption = element_text(hjust = 1),
            panel.grid.minor = element_blank())
  })
}

shinyApp(ui = ui, server = server)
