# Bronx complaints dashboard
# Run from the project root: shiny::runApp("Dashboard")

# run once
# install.packages(c("shiny", "bslib", "leaflet", "plotly", "sf"))

source("common.R")
source("tab_overview.R")
source("tab_streets.R")
source("tab_subway.R")
source("tab_victims.R")

# Page
ui <- page_navbar(
  title = "Complaints in the Bronx",
  id = "tabs",
  theme = dv_theme,
  bg = dv_navy,
  header = dv_css,
  fillable = FALSE,      # pages scroll; each card keeps its own height
  nav_panel("Overview", value = "Overview", overview_ui()),
  nav_panel("Streets",  value = "Streets",  streets_ui()),
  nav_panel("Subway",   value = "Subway",   subway_ui()),
  nav_panel("Victims",  value = "Victims",  victims_ui()))

# Logic
server <- function(input, output, session) {
  # Precinct shared by the Overview and Streets tabs
  street_precinct <- reactiveVal("All precincts")

  overview_server(input, output, session, street_precinct)
  streets_server(input, output, session, street_precinct)
  subway_server(input, output, session)
  victims_server(input, output, session)}

shinyApp(ui = ui, server = server)
