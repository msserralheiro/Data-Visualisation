# Tab "Victims": at what hours do complaints happen, by victim age group?
# Data: data/victim_*.rds and data/bronx_precinct_map.rds,
#       made by R_Scripts/Victims/DV_Victim_Dashboard_Data.R
#       (same tables as DV_Bronx_Victim_Analysis_Submission.R, Steps 7-15)
# Ids:  every input and output id starts with "victim_"


# Data
victim_hourly      <- read_data("victim_hourly.rds")
victim_age_quality <- read_data("victim_age_quality.rds")
precinct_map       <- read_data("bronx_precinct_map.rds")   # the 12 Bronx precincts (sf)

# Complaints of the 8 offenses in each precinct, for the map labels
precinct_totals <- victim_age_quality |>
  filter(precinct != "All precincts") |>
  count(precinct, wt = complaints, name = "complaints")
precinct_map <- left_join(precinct_map, precinct_totals, by = "precinct")

age_groups <- c("<18", "18-24", "25-44", "45-64", "65+")
victim_precincts <- c("All precincts", sort(setdiff(unique(victim_hourly$precinct), "All precincts")))

# Small-sample warning: below this many complaints, an age group's hourly shares are unstable
min_n <- 30

place_label <- function(precinct) {
  if (precinct == "All precincts") "the Bronx" else paste0("precinct ", precinct)
}

# Every 4-hour window (it may cross midnight): share of complaints in the window,
# for the age group and for the other 4 age groups combined
victim_windows <- victim_hourly |>
  tidyr::crossing(window_start = 0:23) |>
  filter((hour - window_start) %% 24 < 4) |>
  group_by(precinct, offense, vic_age_group, window_start) |>
  summarise(group_pct = sum(group_hour_pct),
            other_pct = sum(other_hour_pct),
            group_n   = sum(group_hour_n),
            group_total = first(group_total_n),
            other_n   = sum(other_hour_n),
            other_total = first(other_total_n),
            .groups = "drop") |>
  mutate(gap_pp = group_pct - other_pct,
         vic_age_group = factor(vic_age_group, levels = age_groups))

# Where in the Bronx: each precinct's share of the Bronx complaints for one offense,
# age group and window (the 12 precincts add up to 100%). Same numbers as
# Dashboard/data/bronx_precinct_4hrwindows.rds from DV_Bronx_Victim_Analysis_Final.R, Step 31.
precinct_shares <- victim_windows |>
  filter(precinct != "All precincts") |>
  group_by(offense, vic_age_group, window_start) |>
  mutate(share = 100 * group_n / sum(group_n)) |>   # NaN when no complaints at all
  mutate(share = if_else(is.nan(share), NA_real_, share)) |>
  ungroup() |>
  select(precinct, offense, vic_age_group, window_start, group_n, share)

# Same colour scale for every window and precinct, so a colour always means the same gap.
# The limits come from the whole Bronx; bigger gaps in a precinct get the darkest colour.
gap_limit <- victim_windows |>
  filter(precinct == "All precincts") |>
  pull(gap_pp) |>
  abs() |>
  max()
gap_limit <- ceiling(gap_limit / 5) * 5

# Offense order on the heatmap: by the under-18 gap in the 14:00-17:59 window
offense_order <- victim_windows |>
  filter(precinct == "All precincts", window_start == 14, vic_age_group == "<18") |>
  arrange(gap_pp) |>
  pull(offense)

window_label <- function(start) {
  sprintf("%02d:00-%02d:59", start, (start + 3) %% 24)
}


# Page
victims_ui <- function() {
  layout_sidebar(
    sidebar = sidebar(
      width = 340,
      selectInput("victim_precinct", "Precinct", victim_precincts),
      leafletOutput("victim_precinct_map", height = 260),
      helpText("Darker precincts have a bigger share of the Bronx complaints for the offense,",
               "victim age group and 4-hour window picked below.",
               "Click a precinct to select it; click it again to go back to the whole Bronx."),
      sliderInput("victim_window", "4-hour window starts at", min = 0, max = 23,
                  value = 14, step = 1, post = ":00"),
      selectInput("victim_offense", "Offense", rev(offense_order), selected = "Robbery"),
      selectInput("victim_age", "Victim age group", age_groups, selected = "<18"),
      helpText("Click a cell of the heatmap to see that offense and age group hour by hour.",
               "Gap = share of the age group's complaints in the window minus the share",
               "for the other 4 age groups combined, in percentage points (pp).",
               "Only Bronx complaints with a valid victim age are included.",
               paste0("Grey cells: fewer than ", min_n, " complaints for that age group, ",
                      "too few for a reliable share.")),
      tableOutput("victim_quality")
    ),
    dv_card("In the Bronx, at what hours do complaints happen, by victim age group? (click a cell)",
            plotlyOutput("victim_heatmap"), height = 480),
    textOutput("victim_warning"),
    dv_card("Hour by hour: selected age group vs the other 4",
            plotlyOutput("victim_profile"), height = 440),
    helpText(caption)
  )
}


# Logic
victims_server <- function(input, output, session) {

  # Precinct map: tiles and precinct numbers; the coloured precincts are drawn below
  output$victim_precinct_map <- renderLeaflet({
    bb <- unname(sf::st_bbox(precinct_map))
    leaflet(precinct_map) |>
      addTiles(options = tileOptions(opacity = 0.45)) |>
      fitBounds(bb[1], bb[2], bb[3], bb[4]) |>
      addLabelOnlyMarkers(data = suppressWarnings(sf::st_point_on_surface(precinct_map)),
                          label = ~precinct,
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE,
                                                      direction = "center",
                                                      style = list("font-weight" = "bold")))
  })

  # Colour each precinct by its share of the Bronx complaints for the selected offense,
  # age group and window; the selected precinct in orange (the map keeps its zoom)
  observe({
    req(input$victim_precinct_map_zoom)
    shares <- filter(precinct_shares, offense == input$victim_offense,
                     vic_age_group == input$victim_age, window_start == input$victim_window)
    d <- left_join(precinct_map, shares, by = "precinct")
    pal <- colorNumeric(c("#F4F7FB", dv_blue), domain = c(0, max(d$share, 1, na.rm = TRUE)),
                        na.color = "#F4F7FB")
    what <- paste0(tolower(input$victim_offense), " complaints with victims ", input$victim_age,
                   ", ", window_label(input$victim_window))
    proxy <- leafletProxy("victim_precinct_map") |>
      clearGroup("precincts") |>
      clearGroup("selected") |>
      addPolygons(data = d, group = "precincts",
                  layerId = ~precinct,                       # the id of the click
                  color = dv_navy, weight = 1, fillColor = ~pal(share), fillOpacity = 0.75,
                  label = ~paste0("Precinct ", precinct, ": ",
                                  ifelse(is.na(share), "no complaints",
                                         sprintf("%.1f%% (%d)", share, group_n)),
                                  " of the Bronx ", what),
                  highlightOptions = highlightOptions(weight = 3)) |>
      addLegend("bottomright", pal = pal, values = c(0, d$share), layerId = "share_legend", bins = 4,
                title = "% of Bronx", labFormat = labelFormat(suffix = "%"), opacity = 0.75)
    req(input$victim_precinct != "All precincts")
    proxy |>
      addPolygons(data = filter(precinct_map, precinct == input$victim_precinct),
                  group = "selected", layerId = ~paste0("selected_", precinct),
                  color = dv_orange, weight = 4, fill = FALSE,
                  label = ~paste0("Precinct ", precinct, " (selected): click again for the whole Bronx"))
  })

  # Clicking a precinct selects it; clicking the selected one goes back to the whole Bronx
  observeEvent(input$victim_precinct_map_shape_click, {
    id <- sub("^selected_", "", input$victim_precinct_map_shape_click$id)
    new <- if (id == input$victim_precinct) "All precincts" else id
    updateSelectInput(session, "victim_precinct", selected = new)
  })

  # Clicking a heatmap cell selects its offense and age group (key = "offense|age group")
  observeEvent(event_data("plotly_click", source = "victim_cells"), {
    click <- event_data("plotly_click", source = "victim_cells")
    parts <- strsplit(click$key, "|", fixed = TRUE)[[1]]
    updateSelectInput(session, "victim_offense", selected = parts[1])
    updateSelectInput(session, "victim_age", selected = parts[2])
  })

  # Offense x age group: gap in the selected window
  output$victim_heatmap <- renderPlotly({
    d <- victim_windows |>
      filter(precinct == input$victim_precinct, window_start == input$victim_window) |>
      mutate(offense = factor(offense, levels = offense_order),
             small   = group_total < min_n,
             fill_gap = ifelse(small, NA, gap_pp),
             label   = ifelse(small, paste0("n=", group_total), sprintf("%+.1f", gap_pp)))
    p <- ggplot(d, aes(x = vic_age_group, y = offense, fill = fill_gap,
                       key = paste(offense, vic_age_group, sep = "|"),
                       text = paste0(offense, ", victims ", vic_age_group,
                                     "\nAge group: ", sprintf("%.1f%%", group_pct),
                                     " (", group_n, " of ", group_total, " complaints)",
                                     "\nOther 4 age groups: ", sprintf("%.1f%%", other_pct),
                                     " (", other_n, " of ", other_total, ")",
                                     "\nGap: ", sprintf("%+.1f pp", gap_pp)))) +
      geom_tile(colour = "white") +
      geom_tile(data = filter(d, small), fill = "grey85", colour = "white") +   # too few complaints
      geom_text(aes(label = label), size = 3.5, colour = "grey35") +
      scale_fill_gradient2(low = dv_blue, mid = "white", high = dv_orange, midpoint = 0,
                           limits = c(-gap_limit, gap_limit), oob = scales::squish,
                           na.value = "grey85", name = "Gap (pp)") +
      labs(title = paste0("Complaints in ", place_label(input$victim_precinct), ", ",
                          window_label(input$victim_window),
                          " window, by victim age group and offense"),
           x = "Victim age group", y = NULL) +
      theme_dv +
      theme(panel.grid = element_blank())
    ggplotly(p, tooltip = "text", source = "victim_cells") |>
      event_register("plotly_click") |>
      config(displayModeBar = FALSE)
  })

  # Hour by hour: the selected age group vs the other 4 age groups combined
  output$victim_profile <- renderPlotly({
    d <- filter(victim_hourly, precinct == input$victim_precinct,
                offense == input$victim_offense, vic_age_group == input$victim_age)
    validate(need(d$group_total_n[1] > 0 && d$other_total_n[1] > 0,
                  "No complaints for this offense and age group in this precinct."))
    start <- input$victim_window
    in_window <- (d$hour - start) %% 24 < 4
    top <- max(d$group_hour_pct, d$other_hour_pct) * 1.05
    shade <- data.frame(xmin = d$hour[in_window] - 0.5, xmax = d$hour[in_window] + 0.5)

    p <- ggplot(d, aes(x = hour)) +
      geom_rect(data = shade, aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = top),
                inherit.aes = FALSE, fill = dv_orange, alpha = 0.12) +
      geom_line(aes(y = other_hour_pct, colour = "Other 4 age groups", group = 1,
                    text = paste0(hour, ":00, other 4 age groups: ", sprintf("%.1f%%", other_hour_pct),
                                  " (", other_hour_n, " complaints)"))) +
      geom_line(aes(y = group_hour_pct, colour = "Selected age group", group = 1,
                    text = paste0(hour, ":00, victims ", input$victim_age, ": ",
                                  sprintf("%.1f%%", group_hour_pct),
                                  " (", group_hour_n, " complaints)",
                                  "\nGap: ", sprintf("%+.1f pp", gap_pp))),
                linewidth = 1.1) +
      scale_colour_manual(values = c("Selected age group" = dv_orange, "Other 4 age groups" = "grey45"),
                          breaks = c("Selected age group", "Other 4 age groups"), name = NULL) +
      scale_x_continuous(breaks = seq(0, 22, 2)) +
      scale_y_continuous(limits = c(0, NA)) +
      labs(title = paste0("Hourly ", tolower(input$victim_offense), " complaints in ", place_label(input$victim_precinct),
                          ": victims ", input$victim_age,
                          " vs the other 4 age groups"),
           x = "Hour of occurrence", y = "Share of complaints (%)") +
      theme_dv
    ggplotly(p, tooltip = "text") |>
      config(displayModeBar = FALSE) |>
      layout(legend = list(orientation = "h", x = 0, y = -0.25))
  })

  # Small-sample warning for the selected offense and age group
  output$victim_warning <- renderText({
    d <- filter(victim_hourly, precinct == input$victim_precinct,
                offense == input$victim_offense, vic_age_group == input$victim_age)
    n <- d$group_total_n[1]
    if (n < min_n) {
      paste0("Warning: only ", n, " ", tolower(input$victim_offense), " complaints with victims ",
             input$victim_age, " in ", place_label(input$victim_precinct),
             ". The hourly shares below are not reliable.")
    } else {
      ""
    }
  })

  # Share of complaints without a valid victim age, for the selected offense
  output$victim_quality <- renderTable({
    victim_age_quality |>
      filter(precinct == input$victim_precinct, offense == input$victim_offense) |>
      transmute(Offense = offense,
                Complaints = format(complaints, big.mark = ","),
                `No valid victim age` = paste0(missing_age_pct, "%"))
  })
}
