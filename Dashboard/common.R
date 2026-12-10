# Shared by every tab of the dashboard: libraries, colours, caption and theme

library(shiny)
library(leaflet)
library(plotly)
library(sf)        # the Bronx outline and mask are sf objects
library(ggplot2)
library(dplyr)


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
bronx_outline <- readRDS("data/bronx_outline.rds")
bronx_mask    <- readRDS("data/bronx_mask.rds")
