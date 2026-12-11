# Bronx complaints dashboard, version 2 (dashboard look: number tiles and cards)
# The first version is in Dashboard/ and is kept as it was.
#
# Run from the project root (open the .Rproj):  shiny::runApp("Dashboard2")
# Every path below is relative to the Dashboard2 folder.
# Data: Dashboard/data/*.rds (shared with the first version, see common.R),
#       made by the *_Dashboard_Data.R scripts in R_Scripts/
#
# Each tab lives in its own file (tab_*.R) with a *_ui() and a *_server() function.
# Input and output ids start with the tab name (overview_, street_, subway_, victim_)
# so that two tabs never use the same id.
# Every card has an expand button (bottom right) that opens it full screen.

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
  bg = dv_navy,          # navy bar with white tab names
  header = dv_css,
  fillable = FALSE,      # pages scroll; each card keeps its own height
  nav_panel("Overview", value = "Overview", overview_ui()),
  nav_panel("Streets",  value = "Streets",  streets_ui()),
  nav_panel("Subway",   value = "Subway",   subway_ui()),
  nav_panel("Victims",  value = "Victims",  victims_ui())
)


# Logic
server <- function(input, output, session) {
  # Precinct selected on the Streets tab; the Overview map can set it too
  street_precinct <- reactiveVal("All precincts")

  overview_server(input, output, session, street_precinct)
  streets_server(input, output, session, street_precinct)
  subway_server(input, output, session)
  victims_server(input, output, session)
}

shinyApp(ui = ui, server = server)
