# Tab "Why the Bronx": why the analysis focuses on the Bronx
# Data: data/intro_borough.rds and data/intro_places.rds,
#       made by R_Scripts/Subway/DV_Subway_Dashboard_Data.R
# Ids:  every input and output id starts with "intro_"


# Data
intro_borough <- readRDS("data/intro_borough.rds")
intro_places  <- readRDS("data/intro_places.rds")

# Short names for the 6 places (labels at the end of each line)
place_names <- c("STREET"                     = "Street",
                 "TRANSIT - NYC SUBWAY"       = "Subway",
                 "RESIDENCE - APT. HOUSE"     = "Apartment building",
                 "RESIDENCE-HOUSE"            = "House",
                 "RESIDENCE - PUBLIC HOUSING" = "Public housing",
                 "CHAIN STORE"                = "Chain store")
intro_places <- intro_places |>
  mutate(place = place_names[prem_typ_desc],
         focus = place %in% c("Street", "Subway"))


# Page
intro_ui <- function() {
  fluidPage(
    h3("Why the Bronx?"),
    fluidRow(
      column(6, plotOutput("intro_borough_chart", height = 420)),
      column(6, plotOutput("intro_places_chart", height = 420))
    ),
    h4("What each tab shows"),
    tags$ul(
      tags$li(strong("Streets: "), "a map of Bronx street blocks, by offense and precinct; ",
              "click a block to see its offense types and hours."),
      tags$li(strong("Subway: "), "subway complaints by weekday and hour, and the 5 stations with the most ",
              "complaints in each borough (or in the whole city) and their hours."),
      tags$li(strong("Victims: "), "Bronx complaints for 8 offenses, by victim age group and hour of the day.")
    ),
    helpText("Data: NYPD Complaint Data, NYC Open Data (complaints reported 2020-2025; 2026 excluded, its data ends in June).",
             "Population: 2020 US Census.")
  )
}


# Logic
intro_server <- function(input, output, session) {

  # Street complaints per 1,000 residents, by borough; the Bronx in orange
  output$intro_borough_chart <- renderPlot(res = 96, {
    d <- filter(intro_borough, place == "Street")
    ggplot(d, aes(report_year, per_1000, group = borough)) +
      geom_line(colour = "grey70") +
      geom_line(data = filter(d, boro_nm == "BRONX"),
                colour = dv_orange, linewidth = 1.5) +
      geom_text(data = filter(d, report_year == 2025),
                aes(label = borough), hjust = -0.1, size = 3.5) +
      scale_x_continuous(breaks = 2020:2025, expand = expansion(mult = c(0.02, 0.25))) +
      labs(title = "Street complaints per resident, by borough",
           subtitle = "Complaints per 1,000 residents, reported 2020-2025;\nthe Bronx in orange",
           x = "Year reported", y = "Complaints per 1,000 residents") +
      theme_dv
  })

  # Complaints per year in the 6 places with the most complaints (all NYC);
  # street and subway in colour, the other 4 in grey, each line labelled at its end
  output$intro_places_chart <- renderPlot(res = 96, {
    # Line-end labels, pushed apart where lines end close together (at least 9,000 apart)
    ends <- filter(intro_places, report_year == 2025) |> arrange(n)
    ends$label_y <- ends$n
    for (i in seq_len(nrow(ends))[-1]) {
      ends$label_y[i] <- max(ends$n[i], ends$label_y[i - 1] + 9000)
    }
    ggplot(intro_places, aes(report_year, n, group = place)) +
      geom_line(data = filter(intro_places, !focus), colour = "grey75") +
      geom_line(data = filter(intro_places, focus), aes(colour = place), linewidth = 1.5) +
      geom_text(data = filter(ends, !focus), aes(y = label_y, label = place),
                colour = "grey50", hjust = -0.08, size = 3.2) +
      geom_text(data = filter(ends, focus), aes(y = label_y, label = place, colour = place),
                hjust = -0.1, size = 3.8, fontface = "bold") +
      scale_colour_manual(values = c("Street" = dv_navy, "Subway" = dv_blue), guide = "none") +
      scale_x_continuous(breaks = 2020:2025, expand = expansion(mult = c(0.02, 0.38))) +
      scale_y_continuous(labels = scales::label_comma()) +
      labs(title = "The 6 places with the most complaints, all NYC",
           subtitle = "Complaints per year reported, 2020-2025;\nstreet and subway, the two places this dashboard studies, in colour",
           x = "Year reported", y = "Complaints") +
      theme_dv
  })
}
