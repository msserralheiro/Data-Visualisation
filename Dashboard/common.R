# Shared by every tab of the dashboard: libraries, data folder, colours, caption,
# ggplot theme and the dashboard look (bslib theme and card style)

library(shiny)
library(bslib)     # cards, number tiles and the page with tabs (installed with shiny)
library(leaflet)
library(plotly)
library(sf)        # the Bronx outline and mask are sf objects
library(ggplot2)
library(dplyr)


# Data: the .rds files in data/, made by the *_Dashboard_Data.R scripts in R_Scripts/
data_dir <- "data"
read_data <- function(file) readRDS(file.path(data_dir, file))

# Images (the subway ridership figure) are in www/, served as img/
addResourcePath("img", "www")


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
  .chart-title { font-weight: 700; font-size: 1rem; margin: 0; }   /* wraps when the card gets narrow */
  .chart-subtitle { font-size: 0.95rem; margin: 0; }
  .tab-link { font-weight: 700; color: #2E75B6; text-decoration: underline; cursor: pointer; }
  #victim_precinct_map .legend { font-size: 10px; line-height: 12px; padding: 3px 6px; }   /* small map: small legend */
"))

# Card with a header bar and an expand button (bottom right) that opens it full screen
dv_card <- function(title, ..., height = NULL) {
  card(full_screen = TRUE, height = height,
       card_header(title),
       card_body(...))
}

# Chart title as page text above the chart (not inside the plot), so it wraps instead of
# being cut off when the window gets narrow. id = a textOutput made in the server.
dv_chart_title <- function(id) {
  textOutput(id, container = function(...) tags$p(class = "chart-title", ...))
}


# Maps
# Bronx bounds (with a small margin): the maps cannot be panned outside them
bronx_bbox <- sf::st_bbox(bronx_outline)
bronx_bounds <- list(lng1 = bronx_bbox[["xmin"]] - 0.03, lat1 = bronx_bbox[["ymin"]] - 0.02,
                     lng2 = bronx_bbox[["xmax"]] + 0.03, lat2 = bronx_bbox[["ymax"]] + 0.02)

# Map options: no zoom with the mouse wheel or trackpad, only with the +/- buttons,
# and no further in than street level.
# locked = TRUE for the small precinct maps: no zoom and no drag at all, only clicks
dv_map_options <- function(locked = FALSE) {
  if (locked) {
    leafletOptions(zoomControl = FALSE, dragging = FALSE, scrollWheelZoom = FALSE,
                   doubleClickZoom = FALSE, boxZoom = FALSE, touchZoom = FALSE,
                   keyboard = FALSE)
  } else {
    leafletOptions(scrollWheelZoom = FALSE, doubleClickZoom = FALSE, maxZoom = 17,
                   maxBounds = list(c(bronx_bounds$lat1, bronx_bounds$lng1),
                                    c(bronx_bounds$lat2, bronx_bounds$lng2)),
                   maxBoundsViscosity = 1)
  }
}

# The furthest a map can zoom out is the whole Bronx
# (the zoom level is worked out in the browser, as it depends on the size of the map)
dv_bronx_min_zoom <- function(map) {
  htmlwidgets::onRender(map, "
    function(el, x, b) {
      var m = this;
      var bronx = L.latLngBounds([b.lat1, b.lng1], [b.lat2, b.lng2]);
      function limit() { m.setMinZoom(m.getBoundsZoom(bronx)); }
      m.whenReady(limit);
      m.on('resize', limit);   // the expand button makes the map bigger
    }", data = list(lng1 = bronx_bbox[["xmin"]], lat1 = bronx_bbox[["ymin"]],
                    lng2 = bronx_bbox[["xmax"]], lat2 = bronx_bbox[["ymax"]]))
}
