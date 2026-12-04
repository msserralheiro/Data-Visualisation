# Bronx victim age analysis - interactive dashboard

library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)

# load the prepared summary data

offense_plot <- readRDS("Dashboard/data/bronx_offense_gaps.rds")
offense_details <- readRDS("Dashboard/data/bronx_offense_details.rds")

# Step 1 - create filters for offense and year

ui <- fluidPage(
  titlePanel("Bronx Victim Age Analysis"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "selected_offense",
        "Select offense:",
        choices = sort(unique(offense_details$offense)),
        selected = "Felony Assault"
      ),
      
      selectInput(
        "selected_year",
        "Select year:",
        choices = c("2024", "2025", "2026 (Jan-Jun)")
      )
    ),
    
    mainPanel(
      h3("Daytime complaints by victim age"),
      tableOutput("age_comparison")
    )
  )
)

# Step 2 - filter results by selected offense and year

server <- function(input, output, session) {
  
  filtered_data <- reactive({
    offense_details |>
      filter(
        offense == input$selected_offense,
        year_label == input$selected_year
      )
  })
  
  output$age_comparison <- renderTable({
    filtered_data() |>
      select(
        vic_age_group,
        total,
        daytime,
        pct_daytime
      )
  })
}

shinyApp(ui = ui, server = server)