# Tab "Subway": when do subway complaints happen, and at which stations?
# Data: data/subway_*.rds, made by R_Scripts/Subway/DV_Subway_Dashboard_Data.R
# Ids:  every input and output id starts with "subway_"


# Data
subway_wday_hour      <- readRDS("data/subway_wday_hour.rds")
subway_top5           <- readRDS("data/subway_top5.rds")
subway_station_hour   <- readRDS("data/subway_station_hour.rds")
subway_hour           <- readRDS("data/subway_hour.rds")
subway_offense_window <- readRDS("data/subway_offense_window.rds")

# Boroughs, most subway complaints first (the Bronx is selected by default)
boroughs <- subway_top5 |> count(boro_nm, wt = n, sort = TRUE) |> pull(boro_nm)
names(boroughs) <- tools::toTitleCase(tolower(boroughs))

# Readable station names (the data has them in capitals)
station_label <- function(x) tools::toTitleCase(tolower(x))


# Page
subway_ui <- function() {
  sidebarLayout(
    sidebarPanel(
      selectInput("subway_borough", "Borough", boroughs, selected = "BRONX"),
      selectInput("subway_station", "Station", choices = NULL),
      helpText("Choose a borough to see when its subway complaints happen.",
               "Choose one of its 5 stations with the most complaints, or click its bar,",
               "to compare the station's hours with all subway complaints.")
    ),
    mainPanel(
      h3("When do subway complaints happen, and at which stations?"),
      plotlyOutput("subway_heatmap", height = 330),
      fluidRow(
        column(5, plotlyOutput("subway_top5_chart", height = 320)),
        column(7, plotlyOutput("subway_station_chart", height = 320))
      ),
      plotOutput("subway_offense_chart", height = 400),
      helpText(caption)
    )
  )
}


# Logic
subway_server <- function(input, output, session) {

  # Station menu: the 5 stations of the selected borough
  observeEvent(input$subway_borough, {
    stations <- subway_top5 |>
      filter(boro_nm == input$subway_borough) |>
      arrange(desc(n)) |>
      pull(station_name)
    names(stations) <- station_label(stations)
    updateSelectInput(session, "subway_station", choices = stations, selected = stations[1])
  })

  # Clicking a bar selects that station (key = station name)
  observeEvent(event_data("plotly_click", source = "subway_bars"), {
    click <- event_data("plotly_click", source = "subway_bars")
    updateSelectInput(session, "subway_station", selected = click$key)
  })

  borough_name <- reactive(tools::toTitleCase(tolower(input$subway_borough)))

  # Weekday x hour heatmap of the selected borough
  output$subway_heatmap <- renderPlotly({
    d <- filter(subway_wday_hour, boro_nm == input$subway_borough)
    p <- ggplot(d, aes(hour, wday, fill = n,
                       text = paste0(wday, ", ", hour, ":00-", hour, ":59: ",
                                     format(n, big.mark = ","), " complaints"))) +
      geom_tile() +
      scale_y_discrete(limits = rev) +
      scale_x_continuous(breaks = 0:23, expand = c(0, 0)) +
      scale_fill_gradient(low = "#9ecae1", high = "#08306b") +
      labs(title = paste0("Subway complaints by weekday and hour of occurrence, ", borough_name()),
           x = "Hour of the day", y = NULL, fill = "Complaints") +
      theme_dv +
      theme(panel.grid = element_blank())
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })

  # Top 5 stations of the borough; the selected one in orange
  output$subway_top5_chart <- renderPlotly({
    d <- subway_top5 |>
      filter(boro_nm == input$subway_borough) |>
      mutate(selected = station_name == input$subway_station,
             station = station_label(station_name))
    p <- ggplot(d, aes(x = n, y = reorder(station, n), fill = selected, key = station_name,
                       text = paste0(station, ": ", format(n, big.mark = ","), " complaints"))) +
      geom_col(width = 0.65) +
      scale_fill_manual(values = c(`TRUE` = dv_orange, `FALSE` = dv_grey), guide = "none") +
      labs(title = "Top 5 stations", x = "Subway complaints", y = NULL) +
      theme_dv +
      theme(panel.grid.major.y = element_blank())
    ggplotly(p, tooltip = "text", source = "subway_bars") |>
      event_register("plotly_click") |>
      config(displayModeBar = FALSE) |>
      layout(showlegend = FALSE)
  })

  # Hourly profile of the selected station vs all subway complaints
  output$subway_station_chart <- renderPlotly({
    req(input$subway_station)
    d <- filter(subway_station_hour, boro_nm == input$subway_borough,
                station_name == input$subway_station)
    req(nrow(d) > 0)
    p <- ggplot(mapping = aes(x = hour, y = share, group = 1)) +
      geom_line(data = subway_hour,
                aes(colour = "All subway complaints",
                    text = paste0("All subway complaints, ", hour, ":00: ",
                                  scales::percent(share, accuracy = 0.1)))) +
      geom_line(data = d,
                aes(colour = "Selected station",
                    text = paste0(station_label(station_name), ", ", hour, ":00: ",
                                  scales::percent(share, accuracy = 0.1), " (", n, " complaints)")),
                linewidth = 1) +
      scale_colour_manual(values = c("All subway complaints" = "black", "Selected station" = dv_orange),
                          name = NULL) +
      scale_x_continuous(breaks = seq(0, 21, 3)) +
      scale_y_continuous(labels = scales::label_percent(), limits = c(0, NA)) +
      labs(title = paste0("Hourly share: ", station_label(input$subway_station)),
           x = "Hour of the day", y = "Share of complaints") +
      theme_dv
    ggplotly(p, tooltip = "text") |>
      config(displayModeBar = FALSE) |>
      layout(legend = list(orientation = "h", x = 0, y = -0.35),
             margin = list(b = 90))
  })

  # Offense types at the 2 Bronx stations with the most complaints, 14:00-15:59 vs the rest of the day
  output$subway_offense_chart <- renderPlot(res = 96, {
    ggplot(subway_offense_window, aes(x = share, y = offense, fill = period)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      geom_text(aes(label = scales::percent(share, accuracy = 1)),
                position = position_dodge(width = 0.8), hjust = -0.15, size = 3.5) +
      facet_wrap(~station) +
      scale_fill_manual(values = c("Rest of the day" = "grey70", "14:00-15:59" = dv_orange),
                        breaks = c("14:00-15:59", "Rest of the day")) +
      scale_x_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.15))) +
      labs(title = "At both stations, the afternoon peak is mostly one offense type",
           subtitle = "The 2 Bronx stations with the most complaints\nShare of complaints by offense type, 14:00-15:59 vs the rest of the day",
           x = "Share of the station's complaints", y = NULL, fill = NULL) +
      theme_dv +
      theme(strip.text = element_text(face = "bold"),
            legend.position = "top",
            panel.grid.major.y = element_blank())
  })
}
