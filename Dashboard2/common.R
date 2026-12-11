# Shared by every tab of the dashboard: libraries, data folder, colours, caption,
# ggplot theme and the dashboard look (bslib theme and card style)

library(shiny)
library(bslib)     # cards, number tiles and the page with tabs (installed with shiny)
library(leaflet)
library(plotly)
library(sf)        # the Bronx outline and mask are sf objects
library(ggplot2)
library(dplyr)


# Data: Dashboard2 reads the same .rds files as Dashboard/, so both versions
# always show the same numbers. If Dashboard/ is ever removed, move its data/
# folder in here and change this line to "data".
data_dir <- "../Dashboard/data"
read_data <- function(file) readRDS(file.path(data_dir, file))

# Images (the subway ridership figure) are also taken from Dashboard/www
addResourcePath("img", "../Dashboard/www")


# Colours used in every tab
dv_blue   <- "#2E75B6"
dv_orange <- "#E8792F"
dv_grey   <- "#9AA3AB"
dv_navy   <- "#1B2A4A"

# Data source, shown under every view
caption <- "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)"

# Same look for every ggplot chart
theme_dv <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 1),
        panel.grid.minor = element_blank())

# Bronx outline and a mask that dims everything outside it (used by the maps)
bronx_outline <- read_data("bronx_outline.rds")
bronx_mask    <- read_data("bronx_mask.rds")


# Dashboard look: light grey page, white cards with a navy header bar
dv_theme <- bs_theme(
  version   = 5,
  primary   = dv_navy,
  secondary = dv_blue,
  bg        = "#FFFFFF",
  fg        = "#222222"
)

dv_css <- tags$style(HTML("
  body { background-color: #EEF1F4; }
  .card { border: none; box-shadow: 0 1px 3px rgba(0,0,0,0.12); }
  .bslib-card .card-header { background-color: #1B2A4A !important; color: white !important;
                 text-transform: uppercase; font-weight: 600; font-size: 0.85rem;
                 letter-spacing: 0.03em; }
  .bslib-value-box { border-top: 4px solid #1B2A4A; }
  .bslib-value-box .value-box-title { text-transform: uppercase; font-size: 0.8rem; font-weight: 600; }
  .clickable { cursor: pointer; }
  .clickable:hover { box-shadow: 0 3px 10px rgba(0,0,0,0.25); }
  .small-note { color: #6c757d; font-size: 0.8rem; }
"))

# Card with a header bar and an expand button (bottom right) that opens it full screen
dv_card <- function(title, ..., height = NULL) {
  card(full_screen = TRUE, height = height,
       card_header(title),
       card_body(...))
}
