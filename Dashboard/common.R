# Shared by every tab: libraries, colours, theme, card and map helpers

library(shiny)
library(bslib)
library(leaflet)
library(plotly)
library(sf)
library(ggplot2)
library(dplyr)

data_dir <- "data"
read_data <- function(file) readRDS(file.path(data_dir, file))

addResourcePath("img", "www")

# Colours
dv_blue   <- "#2E75B6"
dv_orange <- "#E8792F"
dv_grey   <- "#9AA3AB"
dv_navy   <- "#1B2A4A"

caption <- "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)"

theme_dv <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 1),
        panel.grid.minor = element_blank())

# Bronx outline and a mask that dims everything outside it
bronx_outline <- read_data("bronx_outline.rds")
bronx_mask    <- read_data("bronx_mask.rds")

# Look
dv_theme <- bs_theme(
  version   = 5,
  primary   = dv_navy,
  secondary = dv_blue,
  bg        = "#FFFFFF",
  fg        = "#222222")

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

# Card with an expand button (full screen)
dv_card <- function(title, ..., height = NULL) {
  card(full_screen = TRUE, height = height,
       card_header(title),
       card_body(...))}

# Chart title above the chart, so it wraps on narrow screens
dv_chart_title <- function(id) {
  textOutput(id, container = function(...) tags$p(class = "chart-title", ...))}

# Maps: no panning outside the Bronx
bronx_bbox <- sf::st_bbox(bronx_outline)
bronx_bounds <- list(lng1 = bronx_bbox[["xmin"]] - 0.03, lat1 = bronx_bbox[["ymin"]] - 0.02,
                     lng2 = bronx_bbox[["xmax"]] + 0.03, lat2 = bronx_bbox[["ymax"]] + 0.02)

# Zoom only with +/-; locked = TRUE for the small precinct maps (clicks only)
dv_map_options <- function(locked = FALSE) {
  if (locked) {
    leafletOptions(zoomControl = FALSE, dragging = FALSE, scrollWheelZoom = FALSE,
                   doubleClickZoom = FALSE, boxZoom = FALSE, touchZoom = FALSE,
                   keyboard = FALSE)
  } else {
    leafletOptions(scrollWheelZoom = FALSE, doubleClickZoom = FALSE, maxZoom = 17,
                   maxBounds = list(c(bronx_bounds$lat1, bronx_bounds$lng1),
                                    c(bronx_bounds$lat2, bronx_bounds$lng2)),
                   maxBoundsViscosity = 1) }}

# Zoom out no further than the whole Bronx
dv_bronx_min_zoom <- function(map) {
  htmlwidgets::onRender(map, "
    function(el, x, b) {
      var m = this;
      var bronx = L.latLngBounds([b.lat1, b.lng1], [b.lat2, b.lng2]);
      function limit() { m.setMinZoom(m.getBoundsZoom(bronx)); }
      m.whenReady(limit);
      m.on('resize', limit);   // the expand button makes the map bigger
    }", data = list(lng1 = bronx_bbox[["xmin"]], lat1 = bronx_bbox[["ymin"]],
                    lng2 = bronx_bbox[["xmax"]], lat2 = bronx_bbox[["ymax"]]))}
