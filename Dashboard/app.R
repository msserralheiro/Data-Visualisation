# Bronx complaints dashboard
# One tab per part of the analysis
#
# Run from the project root (open the .Rproj):  shiny::runApp("Dashboard")
# Every path below is relative to the Dashboard folder.
# Data: Dashboard/data/*.rds, made by the *_Dashboard_Data.R scripts in R_Scripts/
#
# Each tab lives in its own file (tab_*.R) with a *_ui() and a *_server() function.
# Input and output ids start with the tab name (street_, subway_, victim_, intro_)
# so that two tabs never use the same id.

# run once
# install.packages(c("shiny", "leaflet", "plotly", "sf"))

source("common.R")
source("tab_intro.R")
source("tab_streets.R")
source("tab_subway.R")
source("tab_victims.R")


# Page
ui <- navbarPage(
  title = "Complaints in the Bronx",
  id = "tabs",
  tabPanel("Why the Bronx", intro_ui()),
  tabPanel("Streets",       streets_ui()),
  tabPanel("Subway",        subway_ui()),
  tabPanel("Victims",       victims_ui())
)


# Logic
server <- function(input, output, session) {
  intro_server(input, output, session)
  streets_server(input, output, session)
  subway_server(input, output, session)
  victims_server(input, output, session)
}

shinyApp(ui = ui, server = server)
