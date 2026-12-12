# Tab "Overview": the dashboard at a glance; the tile, the tab names in the text
# and every precinct of the map open the tab with the details
# Data: intro_borough.rds and intro_places.rds (R_Scripts/Subway/DV_Subway_Dashboard_Data.R),
#       street_counts.rds (R_Scripts/Street/DV_Street_Dashboard_Data.R),
#       bronx_precinct_map.rds (R_Scripts/Victims/DV_Victim_Dashboard_Data.R)
# Ids:  every input and output id starts with "overview_"


# Data
overview_borough <- read_data("intro_borough.rds")
overview_places  <- read_data("intro_places.rds")
overview_street  <- read_data("street_counts.rds")
overview_map     <- read_data("bronx_precinct_map.rds")

# Short names for the 6 places (labels at the end of each line)
overview_place_names <- c("STREET"                     = "Street",
                          "TRANSIT - NYC SUBWAY"       = "Subway",
                          "RESIDENCE - APT. HOUSE"     = "Apartment building",
                          "RESIDENCE-HOUSE"            = "House",
                          "RESIDENCE - PUBLIC HOUSING" = "Public housing",
                          "CHAIN STORE"                = "Chain store")
overview_places <- overview_places |>
  mutate(place = overview_place_names[prem_typ_desc],
         focus = place %in% c("Street", "Subway"))


# Number for the tile: street complaints per 1,000 residents in 2025,
# and the Bronx's rank among the 5 boroughs
fmt <- function(x) format(x, big.mark = ",")
street_2025 <- overview_borough |>
  filter(place == "Street", report_year == 2025) |>
  mutate(rank = min_rank(desc(per_1000)))
bronx_2025 <- filter(street_2025, boro_nm == "BRONX")

# Street complaints per precinct, for the map colours
precinct_street <- overview_street |> count(precinct, wt = n, name = "complaints")
overview_map <- left_join(overview_map, precinct_street, by = "precinct")
overview_pal <- colorNumeric(c("#DCE8F4", dv_navy), domain = overview_map$complaints)


# Tile that opens a tab when clicked
overview_tile <- function(title, value, note, icon_name, tab) {
  value_box(
    title = title,
    value = value,
    p(note),
    showcase = icon(icon_name),
    class = "clickable",
    onclick = paste0("Shiny.setInputValue('overview_go', '", tab, "', {priority: 'event'})")
  )
}


# Link in the text that opens a tab
tab_link <- function(tab) {
  tags$a(class = "tab-link", href = "#", tab, .noWS = "after",   # no space before the colon
         onclick = paste0("Shiny.setInputValue('overview_go', '", tab,
                          "', {priority: 'event'}); return false;"))
}


# Page
overview_ui <- function() {
  tagList(
    layout_columns(
      col_widths = c(3, 9),
      overview_tile("Street complaints per 1,000 residents",
                    round(bronx_2025$per_1000, 1),
                    paste0("Bronx, 2025: rank ", bronx_2025$rank, " of 5 boroughs"),
                    "chart-line", "Streets"),
      card(
        card_header("What each tab shows"),
        card_body(
          tags$ul(
            tags$li(tab_link("Streets"), ": a map of Bronx street blocks, by offense and precinct; ",
                    "click a block to see its offense types and hours."),
            tags$li(tab_link("Subway"), ": subway complaints by weekday and hour, and the 5 stations with ",
                    "the most complaints in each borough (or in the whole city) and their hours."),
            tags$li(tab_link("Victims"), ": Bronx complaints for 8 offenses, by victim age group and hour of the day.")
          ),
          p(class = "small-note",
            "Data: NYPD Complaint Data, NYC Open Data. Borough and place charts (and the tile): ",
            "complaints reported 2020-2025 (2026 excluded, its data ends in June); population: 2020 US Census. ",
            "Precinct map and the Streets, Subway and Victims tabs: complaints reported from January 2024 to June 2026.")
        )
      )
    ),
    layout_columns(
      col_widths = c(5, 7),
      layout_column_wrap(
        width = 1,
        dv_card("Street complaints per resident, by borough",
                p(class = "chart-subtitle",
                  "Complaints per 1,000 residents, reported 2020-2025; the Bronx in orange"),
                plotOutput("overview_borough_chart"), height = 320),
        dv_card("The 6 places with the most complaints, all NYC",
                p(class = "chart-subtitle",
                  "Complaints per year reported, 2020-2025; street and subway in colour"),
                plotOutput("overview_places_chart"), height = 340)
      ),
      dv_card("Bronx street complaints by precinct (click a precinct)",
              leafletOutput("overview_map"),
              p(class = "small-note", "Click a precinct to open it on the Streets tab."),
              height = 676)
    )
  )
}


# Logic
# street_precinct: the precinct selected on the Streets tab (shared with streets_server)
overview_server <- function(input, output, session, street_precinct) {

  # Clicking a tile opens its tab
  observeEvent(input$overview_go, {
    nav_select("tabs", input$overview_go)
  })

  # Street complaints per 1,000 residents, by borough; the Bronx in orange
  output$overview_borough_chart <- renderPlot(res = 96, {
    d <- filter(overview_borough, place == "Street")
    ggplot(d, aes(report_year, per_1000, group = borough)) +
      geom_line(colour = "grey70") +
      geom_line(data = filter(d, boro_nm == "BRONX"),
                colour = dv_orange, linewidth = 1.5) +
      geom_text(data = filter(d, report_year == 2025),
                aes(label = borough), hjust = -0.1, size = 3.5) +
      scale_x_continuous(breaks = 2020:2025, expand = expansion(mult = c(0.02, 0.3))) +
      labs(x = NULL, y = "Per 1,000 residents") +
      theme_dv
  })

  # Precinct map, darker = more street complaints
  output$overview_map <- renderLeaflet({
    leaflet(overview_map, options = dv_map_options()) |>
      addTiles(options = tileOptions(opacity = 0.45)) |>
      addPolygons(layerId = ~precinct,                       # the id of the click
                  color = "white", weight = 1.5,
                  fillColor = ~overview_pal(complaints), fillOpacity = 0.85,
                  label = ~lapply(paste0("<b>Precinct ", precinct, "</b><br>",
                                         fmt(complaints), " street complaints"), HTML),
                  highlightOptions = highlightOptions(weight = 3, color = dv_orange)) |>
      addLabelOnlyMarkers(data = suppressWarnings(sf::st_point_on_surface(overview_map)),
                          label = ~precinct,
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE,
                                                      direction = "center",
                                                      style = list("font-weight" = "bold",
                                                                   "color" = "white"))) |>
      addLegend(pal = overview_pal, values = ~complaints, title = "Street<br>complaints",
                position = "bottomright") |>
      dv_bronx_min_zoom()
  })

  # Clicking a precinct opens the Streets tab with that precinct selected
  observeEvent(input$overview_map_shape_click, {
    street_precinct(input$overview_map_shape_click$id)
    nav_select("tabs", "Streets")
  })

  # Complaints per year in the 6 places with the most complaints (all NYC);
  # street and subway in colour, the other 4 in grey, each line labelled at its end
  output$overview_places_chart <- renderPlot(res = 96, {
    # Line-end labels, pushed apart where lines end close together (at least 9,000 apart)
    ends <- filter(overview_places, report_year == 2025) |> arrange(n)
    ends$label_y <- ends$n
    for (i in seq_len(nrow(ends))[-1]) {
      ends$label_y[i] <- max(ends$n[i], ends$label_y[i - 1] + 9000)
    }
    ggplot(overview_places, aes(report_year, n, group = place)) +
      geom_line(data = filter(overview_places, !focus), colour = "grey75") +
      geom_line(data = filter(overview_places, focus), aes(colour = place), linewidth = 1.5) +
      geom_text(data = filter(ends, !focus), aes(y = label_y, label = place),
                colour = "grey50", hjust = -0.08, size = 3.2) +
      geom_text(data = filter(ends, focus), aes(y = label_y, label = place, colour = place),
                hjust = -0.1, size = 3.8, fontface = "bold") +
      scale_colour_manual(values = c("Street" = dv_navy, "Subway" = dv_blue), guide = "none") +
      scale_x_continuous(breaks = 2020:2025, expand = expansion(mult = c(0.02, 0.38))) +
      scale_y_continuous(labels = scales::label_comma()) +
      labs(x = NULL, y = "Complaints") +
      theme_dv
  })
}
