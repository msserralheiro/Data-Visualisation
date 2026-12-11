# Tab "Overview": the whole dashboard at a glance; every tile, precinct and bar
# opens the tab with the details
# Data: intro_borough.rds and intro_places.rds (R_Scripts/Subway/DV_Subway_Dashboard_Data.R),
#       street_counts.rds (R_Scripts/Street/DV_Street_Dashboard_Data.R),
#       subway_wday_hour.rds and subway_top5.rds (R_Scripts/Subway/DV_Subway_Dashboard_Data.R),
#       victim_hourly.rds and bronx_precinct_map.rds (R_Scripts/Victims/DV_Victim_Dashboard_Data.R)
# Ids:  every input and output id starts with "overview_"


# Data
overview_borough <- read_data("intro_borough.rds")
overview_places  <- read_data("intro_places.rds")
overview_street  <- read_data("street_counts.rds")
overview_subway  <- read_data("subway_wday_hour.rds")
overview_top5    <- read_data("subway_top5.rds")
overview_victims <- read_data("victim_hourly.rds")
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


# Numbers for the 4 tiles
fmt <- function(x) format(x, big.mark = ",")

# 1. Street complaints per 1,000 residents in 2025, and the Bronx's rank among the 5 boroughs
street_2025 <- overview_borough |>
  filter(place == "Street", report_year == 2025) |>
  mutate(rank = min_rank(desc(per_1000)))
bronx_2025 <- filter(street_2025, boro_nm == "BRONX")

# 2. Bronx street complaints (blocks on the Streets map)
street_total <- sum(overview_street$n)

# 3. Bronx subway complaints, and the Bronx station with the most complaints
subway_total <- sum(overview_subway$n[overview_subway$boro_nm == "BRONX"])
top_station  <- overview_top5 |> filter(boro_nm == "BRONX") |> slice_max(n, n = 1)

# 4. Complaints of the 8 victim offenses with a victim under 18 (whole Bronx)
victim_totals <- overview_victims |>
  filter(precinct == "All precincts", hour == 0) |>
  group_by(vic_age_group) |>
  summarise(n = sum(group_total_n))
under18     <- victim_totals$n[victim_totals$vic_age_group == "<18"]
victims_all <- sum(victim_totals$n)

# Street complaints per precinct, for the map colours
precinct_street <- overview_street |> count(precinct, wt = n, name = "complaints")
overview_map <- left_join(overview_map, precinct_street, by = "precinct")
overview_pal <- colorNumeric(c("#DCE8F4", dv_navy), domain = overview_map$complaints)

# The 8 offenses with the most Bronx street complaints, for the breakdown chart
overview_offenses <- overview_street |>
  count(offense, wt = n, sort = TRUE) |>
  slice_head(n = 8)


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


# Page
overview_ui <- function() {
  tagList(
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      overview_tile("Street complaints per 1,000 residents",
                    round(bronx_2025$per_1000, 1),
                    paste0("Bronx, 2025: rank ", bronx_2025$rank, " of 5 boroughs"),
                    "chart-line", "Streets"),
      overview_tile("Bronx street complaints",
                    fmt(street_total),
                    "On blocks with 5 or more street complaints",
                    "road", "Streets"),
      overview_tile("Bronx subway complaints",
                    fmt(subway_total),
                    paste0("Most at ", tools::toTitleCase(tolower(top_station$station_name)),
                           " (", fmt(top_station$n), ")"),
                    "train-subway", "Subway"),
      overview_tile("Complaints with a victim under 18",
                    fmt(under18),
                    paste0("Of ", fmt(victims_all), " complaints of 8 offenses with a valid victim age"),
                    "child", "Victims")
    ),
    layout_columns(
      col_widths = c(7, 5),
      layout_column_wrap(
        width = 1,
        dv_card("Street complaints per resident, by borough",
                plotOutput("overview_borough_chart"), height = 300),
        dv_card("Top offense types on Bronx streets (click a bar)",
                plotlyOutput("overview_offense_chart"), height = 300)
      ),
      dv_card("Bronx street complaints by precinct (click a precinct)",
              leafletOutput("overview_map"),
              p(class = "small-note", "Click a precinct to open it on the Streets tab."),
              height = 616)
    ),
    layout_columns(
      col_widths = c(7, 5),
      dv_card("The 6 places with the most complaints, all NYC",
              plotOutput("overview_places_chart"), height = 340),
      dv_card("What each tab shows",
              tags$ul(
                tags$li(strong("Streets: "), "a map of Bronx street blocks, by offense and precinct; ",
                        "click a block to see its offense types and hours."),
                tags$li(strong("Subway: "), "subway complaints by weekday and hour, and the 5 stations with ",
                        "the most complaints in each borough (or in the whole city) and their hours."),
                tags$li(strong("Victims: "), "Bronx complaints for 8 offenses, by victim age group and hour of the day.")
              ),
              p(class = "small-note",
                "Data: NYPD Complaint Data, NYC Open Data. Borough and place charts: complaints reported 2020-2025 ",
                "(2026 excluded, its data ends in June); population: 2020 US Census."),
              height = 340)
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
      scale_x_continuous(breaks = 2020:2025, expand = expansion(mult = c(0.02, 0.2))) +
      labs(subtitle = "Complaints per 1,000 residents, reported 2020-2025; the Bronx in orange",
           x = NULL, y = "Per 1,000 residents") +
      theme_dv
  })

  # Top 8 street offenses in the Bronx; clicking a bar opens the Streets tab with that offense
  output$overview_offense_chart <- renderPlotly({
    p <- ggplot(overview_offenses,
                aes(x = n, y = reorder(offense, n), key = offense,
                    text = paste0(offense, ": ", fmt(n), " street complaints"))) +
      geom_col(fill = dv_blue, width = 0.6) +
      scale_x_continuous(labels = scales::label_comma()) +
      labs(x = "Street complaints", y = NULL) +
      theme_dv +
      theme(panel.grid.major.y = element_blank())
    ggplotly(p, tooltip = "text", source = "overview_bars") |>
      event_register("plotly_click") |>
      config(displayModeBar = FALSE)
  })

  observeEvent(event_data("plotly_click", source = "overview_bars"), {
    off <- event_data("plotly_click", source = "overview_bars")$key
    street_precinct("All precincts")
    updateSelectInput(session, "street_offense", selected = off)
    nav_select("tabs", "Streets")
  })

  # Precinct map, darker = more street complaints
  output$overview_map <- renderLeaflet({
    leaflet(overview_map) |>
      addTiles(options = tileOptions(opacity = 0.45)) |>
      addPolygons(layerId = ~precinct,                       # the id of the click
                  color = "white", weight = 1.5,
                  fillColor = ~overview_pal(complaints), fillOpacity = 0.85,
                  label = ~paste0("Precinct ", precinct, ": ", fmt(complaints), " street complaints"),
                  highlightOptions = highlightOptions(weight = 3, color = dv_orange)) |>
      addLabelOnlyMarkers(data = suppressWarnings(sf::st_point_on_surface(overview_map)),
                          label = ~precinct,
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE,
                                                      direction = "center",
                                                      style = list("font-weight" = "bold",
                                                                   "color" = "white"))) |>
      addLegend(pal = overview_pal, values = ~complaints, title = "Street<br>complaints",
                position = "bottomright")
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
      labs(subtitle = "Complaints per year reported, 2020-2025; street and subway in colour",
           x = NULL, y = "Complaints") +
      theme_dv
  })
}
