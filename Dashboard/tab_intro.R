# Tab "Why the Bronx": why the analysis focuses on the Bronx
# Data: data/intro_borough.rds, made by R_Scripts/Subway/DV_Subway_Dashboard_Data.R
# Ids:  every input and output id starts with "intro_"


# Data
intro_borough <- readRDS("data/intro_borough.rds")


# Page
intro_ui <- function() {
  fluidPage(
    h3("Why the Bronx?"),
    plotOutput("intro_borough_chart", height = 420),
    h4("What each tab shows"),
    tags$ul(
      tags$li(strong("Streets: "), "a map of Bronx street blocks, by offense and precinct; ",
              "click a block to see its offense types and hours."),
      tags$li(strong("Subway: "), "subway complaints by weekday and hour, the 5 stations with the most ",
              "complaints in each borough and their hours, and the offense types at the 2 Bronx stations ",
              "with the most complaints."),
      tags$li(strong("Victims: "), "Bronx complaints for 8 offenses, by victim age group and hour of the day.")
    ),
    helpText("Data: NYPD Complaint Data, NYC Open Data. Population: 2020 US Census.")
  )
}


# Logic
intro_server <- function(input, output, session) {

  # Street and subway complaints per 1,000 residents, by borough; the Bronx in orange
  output$intro_borough_chart <- renderPlot(res = 96, {
    ggplot(intro_borough, aes(report_year, per_1000, group = borough)) +
      geom_line(colour = "grey70") +
      geom_line(data = filter(intro_borough, boro_nm == "BRONX"),
                colour = dv_orange, linewidth = 1.5) +
      geom_text(data = filter(intro_borough, report_year == 2025),
                aes(label = borough), hjust = -0.1, size = 3.5) +
      facet_wrap(~place, scales = "free_y") +   # street counts are much larger than subway counts
      scale_x_continuous(breaks = 2020:2025, expand = expansion(mult = c(0.02, 0.25))) +
      labs(title = "Street and subway complaints per resident, by borough",
           subtitle = "Complaints per 1,000 residents, reported 2020-2025 (2026 excluded, its data ends in June); the Bronx in orange",
           x = "Year reported", y = "Complaints per 1,000 residents") +
      theme_dv +
      theme(strip.text = element_text(face = "bold"))
  })
}
