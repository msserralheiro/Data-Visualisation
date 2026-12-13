# Tab "Subway"

# Data
subway_wday_hour      <- read_data("subway_wday_hour.rds")
subway_top5           <- read_data("subway_top5.rds")
subway_station_hour   <- read_data("subway_station_hour.rds")
subway_hour           <- read_data("subway_hour.rds")

# Boroughs, most subway complaints first, plus "All boroughs"
ALL_BOROUGHS <- "All boroughs"
boroughs <- subway_top5 |> count(boro_nm, wt = n, sort = TRUE) |> pull(boro_nm)
names(boroughs) <- tools::toTitleCase(tolower(boroughs))
boroughs <- c(setNames(ALL_BOROUGHS, ALL_BOROUGHS), boroughs)

station_label <- function(x) tools::toTitleCase(tolower(x))

ALL_STATIONS <- "All 5 stations"

# Same y axis for every borough and station
share_max <- max(subway_station_hour$share, subway_hour$share)

# Page
subway_ui <- function() {
  layout_sidebar(
    sidebar = sidebar(
      width = 340,
      selectInput("subway_borough", "Borough", boroughs, selected = "BRONX"),
      selectInput("subway_station", "Station", choices = NULL),
      helpText("Choose a borough to see when its subway complaints happen.",
               "Choose one of its 5 stations with the most complaints, or click its bar,",
               "to compare the station's hours with all subway complaints.",
               "\"All 5 stations\" shows every station's line at once; hover a line to see its station.",
               "\"All boroughs\" shows the whole city and its 5 stations with the most complaints;",
               "the hourly chart then shows the top 5 stations of every borough (20 lines).")),
    layout_columns(
      col_widths = c(5, 7),
      dv_card("Top 5 stations (click a bar)",
              plotlyOutput("subway_top5_chart"), height = 400),
      dv_card("Subway complaints by weekday and hour of occurrence",
              dv_chart_title("subway_heatmap_title"),
              plotlyOutput("subway_heatmap"), height = 400)),
    dv_card("Hourly share of complaints at the top 5 stations",
            dv_chart_title("subway_station_title"),
            plotlyOutput("subway_station_chart"), height = 440),
    dv_card("Does ridership explain the afternoon peak at the 2 Bronx stations with the most complaints?",
            tags$img(src = "img/Bronx_Top2_Complaints_vs_Ridership.png",
                     style = "width: 100%; max-width: 900px; margin: auto; display: block;",
                     alt = "Share of complaints and of entries by hour at 3 Av-149 St and Hunts Point Av")),
    helpText(caption))}

# Logic
subway_server <- function(input, output, session) {

  top5 <- reactive({
    if (input$subway_borough == ALL_BOROUGHS) slice_max(subway_top5, n, n = 5)
    else filter(subway_top5, boro_nm == input$subway_borough) })

  top5_hour <- reactive({
    semi_join(subway_station_hour, top5(), by = c("boro_nm", "station_name"))  })

  # All boroughs: the hourly chart shows the top 5 stations of every borough (20 lines),
  # also when one station is selected
  every_top5 <- reactive({ input$subway_borough == ALL_BOROUGHS })

  observeEvent(input$subway_borough, {
    stations <- top5() |>
      arrange(desc(n)) |>
      pull(station_name)
    names(stations) <- station_label(stations)
    updateSelectInput(session, "subway_station", choices = c(ALL_STATIONS, stations),
                      selected = ALL_STATIONS)})

  # Click a bar to select its station, click it again for all 5
  observeEvent(event_data("plotly_click", source = "subway_bars"), {
    click <- event_data("plotly_click", source = "subway_bars")
    new <- if (click$key == input$subway_station) ALL_STATIONS else click$key
    updateSelectInput(session, "subway_station", selected = new) })

  borough_name <- reactive({
    if (input$subway_borough == ALL_BOROUGHS) "all boroughs"
    else tools::toTitleCase(tolower(input$subway_borough)) })

  output$subway_heatmap_title <- renderText({
    b <- borough_name()
    paste0(toupper(substr(b, 1, 1)), substring(b, 2)) }) 

  output$subway_heatmap <- renderPlotly({
    d <- if (input$subway_borough == ALL_BOROUGHS) count(subway_wday_hour, wday, hour, wt = n)
         else filter(subway_wday_hour, boro_nm == input$subway_borough)
    p <- ggplot(d, aes(hour, wday, fill = n,
                       text = paste0(wday, ", ", hour, ":00-", hour, ":59: ",
                                     format(n, big.mark = ","), " complaints"))) +
      geom_tile() +
      scale_y_discrete(limits = rev) +
      scale_x_continuous(breaks = 0:23, expand = c(0, 0)) +
      scale_fill_gradient(low = "#9ecae1", high = "#08306b") +
      labs(x = "Hour of the day", y = NULL, fill = "Complaints") +
      theme_dv +
      theme(panel.grid = element_blank())
    ggplotly(p, tooltip = "text") |>
      config(displayModeBar = FALSE) |>
      layout(margin = list(t = 10))})

  output$subway_top5_chart <- renderPlotly({
    d <- top5() |>
      mutate(selected = station_name == input$subway_station,
             # names on at most two lines
             station = sapply(gsub("-", "- ", station_label(station_name)), function(x) {
                                lines <- strwrap(x, width = 18)
                                if (length(lines) > 2) lines <- c(lines[1], paste0(lines[2], "..."))
                                paste(lines, collapse = "<br>")
                              }),
             station = if (input$subway_borough == ALL_BOROUGHS)
                         paste0(station, "<br>", tools::toTitleCase(tolower(boro_nm))) else station)
    p <- ggplot(d, aes(x = n, y = reorder(station, n), fill = selected, key = station_name,
                       text = paste0(station_label(station_name), ": ", format(n, big.mark = ","),
                                     " complaints"))) +
      geom_col(width = 0.4) +
      scale_fill_manual(values = c(`TRUE` = dv_orange, `FALSE` = dv_grey), guide = "none") +
      scale_x_continuous(n.breaks = 3, labels = scales::label_comma(),
                         limits = c(0, max(subway_top5$n))) +
      labs(x = "Subway complaints", y = NULL) +
      theme_dv +
      theme(panel.grid.major.y = element_blank())
    # Fixed margins, so the chart does not move when the borough changes
    ggplotly(p, tooltip = "text", source = "subway_bars") |>
      event_register("plotly_click") |>
      config(displayModeBar = FALSE) |>
      layout(showlegend = FALSE,
             margin = list(l = 140, r = 15, t = 10, b = 50),
             yaxis = list(automargin = FALSE, tickfont = list(size = 11)),
             xaxis = list(automargin = FALSE))})

  output$subway_station_title <- renderText({
    req(input$subway_station)
    paste0("Hourly share of complaints: ",
           if (input$subway_station != ALL_STATIONS) station_label(input$subway_station)
           else if (every_top5()) "top 5 stations of each borough"
           else "top 5 stations",
           ", ", borough_name())  })

  output$subway_station_chart <- renderPlotly({
    req(input$subway_station)
    d <- if (every_top5()) subway_station_hour else top5_hour()
    req(nrow(d) > 0)
    each <- if (every_top5()) "Top 5 stations of each borough" else "Each of the 5 stations"
    picked <- semi_join(d, filter(top5(), station_name == input$subway_station),   # empty for "All 5 stations"
                        by = c("boro_nm", "station_name"))

    p <- ggplot(mapping = aes(x = hour, y = share)) +
      geom_line(data = d,
                aes(group = paste(boro_nm, station_name), colour = each,
                    text = paste0(station_label(station_name), " (", station_label(boro_nm), "), ", hour, ":00: ",
                                  scales::percent(share, accuracy = 0.1), " (", n, " complaints)")),
                linewidth = 0.6) +
      geom_line(data = subway_hour,
                aes(group = 1, colour = "All subway complaints",
                    text = paste0("All subway complaints, ", hour, ":00: ",
                                  scales::percent(share, accuracy = 0.1)))) +
      (if (nrow(picked) > 0)
         geom_line(data = picked,
                   aes(group = 1, colour = "Selected station",
                       text = paste0(station_label(station_name), ", ", hour, ":00: ",
                                     scales::percent(share, accuracy = 0.1), " (", n, " complaints)")),
                   linewidth = 1.3)) +
      scale_colour_manual(values = setNames(c("grey80", "black", dv_orange),
                                            c(each, "All subway complaints", "Selected station")),
                          breaks = c("Selected station", each, "All subway complaints"),
                          name = NULL) +
      scale_x_continuous(breaks = seq(0, 21, 3), limits = c(0, 23)) +
      scale_y_continuous(labels = scales::label_percent(), limits = c(0, share_max)) +
      labs(x = "Hour of the day", y = "Share of the station's complaints") +
      theme_dv
    ggplotly(p, tooltip = "text") |>
      config(displayModeBar = FALSE) |>
      layout(legend = list(x = 1.02, y = 1), margin = list(t = 10)) })} # legend on the right, so the chart stays short 
