# Tab "Victims": at what hours do complaints happen, by victim age group?
# Data: data/victim_*.rds, made by R_Scripts/Victims/DV_Victim_Dashboard_Data.R
#       (same tables as DV_Bronx_Victim_Analysis_Submission.R, Steps 7-15)
# Ids:  every input and output id starts with "victim_"


# Data
victim_hourly      <- readRDS("data/victim_hourly.rds")
victim_age_quality <- readRDS("data/victim_age_quality.rds")

age_groups <- c("<18", "18-24", "25-44", "45-64", "65+")

# Every 4-hour window (it may cross midnight): share of complaints in the window,
# for the age group and for the other 4 age groups combined
victim_windows <- victim_hourly |>
  tidyr::crossing(window_start = 0:23) |>
  filter((hour - window_start) %% 24 < 4) |>
  group_by(offense, vic_age_group, window_start) |>
  summarise(group_pct = sum(group_hour_pct),
            other_pct = sum(other_hour_pct),
            group_n   = sum(group_hour_n),
            group_total = first(group_total_n),
            other_n   = sum(other_hour_n),
            other_total = first(other_total_n),
            .groups = "drop") |>
  mutate(gap_pp = group_pct - other_pct,
         vic_age_group = factor(vic_age_group, levels = age_groups))

# Same colour scale for every window, so a colour always means the same gap
gap_limit <- ceiling(max(abs(victim_windows$gap_pp)) / 5) * 5

# Offense order on the heatmap: by the under-18 gap in the 14:00-17:59 window
offense_order <- victim_windows |>
  filter(window_start == 14, vic_age_group == "<18") |>
  arrange(gap_pp) |>
  pull(offense)

window_label <- function(start) {
  sprintf("%02d:00-%02d:59", start, (start + 3) %% 24)
}


# Page
victims_ui <- function() {
  sidebarLayout(
    sidebarPanel(
      sliderInput("victim_window", "4-hour window starts at", min = 0, max = 23,
                  value = 14, step = 1, post = ":00"),
      selectInput("victim_offense", "Offense", rev(offense_order), selected = "Robbery"),
      selectInput("victim_age", "Victim age group", age_groups, selected = "<18"),
      helpText("Click a cell of the heatmap to see that offense and age group hour by hour.",
               "Gap = share of the age group's complaints in the window minus the share",
               "for the other 4 age groups combined, in percentage points (pp).",
               "Only Bronx complaints with a valid victim age are included."),
      tableOutput("victim_quality")
    ),
    mainPanel(
      h3("In the Bronx, at what hours do complaints happen, by victim age group?"),
      plotlyOutput("victim_heatmap", height = 420),
      plotlyOutput("victim_profile", height = 380),
      helpText(caption)
    )
  )
}


# Logic
victims_server <- function(input, output, session) {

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
      filter(window_start == input$victim_window) |>
      mutate(offense = factor(offense, levels = offense_order))
    p <- ggplot(d, aes(x = vic_age_group, y = offense, fill = gap_pp,
                       key = paste(offense, vic_age_group, sep = "|"),
                       text = paste0(offense, ", victims ", vic_age_group,
                                     "\nAge group: ", sprintf("%.1f%%", group_pct),
                                     " (", group_n, " of ", group_total, " complaints)",
                                     "\nOther 4 age groups: ", sprintf("%.1f%%", other_pct),
                                     " (", other_n, " of ", other_total, ")",
                                     "\nGap: ", sprintf("%+.1f pp", gap_pp)))) +
      geom_tile(colour = "white") +
      geom_text(aes(label = sprintf("%+.1f", gap_pp)), size = 3.5, colour = "grey35") +
      scale_fill_gradient2(low = dv_blue, mid = "white", high = dv_orange, midpoint = 0,
                           limits = c(-gap_limit, gap_limit), name = "Gap (pp)") +
      labs(title = paste0("Bronx complaints in the ", window_label(input$victim_window),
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
    d <- filter(victim_hourly, offense == input$victim_offense,
                vic_age_group == input$victim_age)
    start <- input$victim_window
    in_window <- (d$hour - start) %% 24 < 4
    top <- max(d$group_hour_pct, d$other_hour_pct) * 1.05
    shade <- data.frame(xmin = d$hour[in_window] - 0.5, xmax = d$hour[in_window] + 0.5)

    p <- ggplot(d, aes(x = hour)) +
      geom_rect(data = shade, aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = top),
                inherit.aes = FALSE, fill = dv_orange, alpha = 0.12) +
      geom_ribbon(aes(ymin = pmin(group_hour_pct, other_hour_pct),
                      ymax = pmax(group_hour_pct, other_hour_pct)),
                  fill = "grey65", alpha = 0.3) +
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
      labs(title = paste0("Bronx ", tolower(input$victim_offense), " complaints by hour: victims ", input$victim_age,
                          " vs the other 4 age groups"),
           x = "Hour of occurrence", y = "Share of complaints (%)") +
      theme_dv
    ggplotly(p, tooltip = "text") |>
      config(displayModeBar = FALSE) |>
      layout(legend = list(orientation = "h", x = 0, y = -0.2))
  })

  # Share of complaints without a valid victim age, for the selected offense
  output$victim_quality <- renderTable({
    victim_age_quality |>
      filter(offense == input$victim_offense) |>
      transmute(Offense = offense,
                Complaints = format(complaints, big.mark = ","),
                `No valid victim age` = paste0(missing_age_pct, "%"))
  })
}
