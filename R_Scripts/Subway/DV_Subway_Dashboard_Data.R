# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Data for the dashboard: the 2 Bronx subway stations with the most complaints (H1.3)

source("R_Scripts/DV_Subway_Data.R")

library(dplyr)

## 1. Top 2 Bronx stations: location, number of complaints and share in the 14:00-15:59 window
# Station location = median coordinates of its subway complaints
bronx_top2_stations <- subway_data |>
  filter(boro_nm == "BRONX",
         station_name %in% c("3 AVENUE-149 STREET", "HUNTS POINT AVENUE")) |>
  filter(!is.na(latitude), latitude != 0) |>
  group_by(station_name) |>
  summarise(lat = median(latitude),
            lon = median(longitude),
            complaints   = n(),
            share_window = round(100 * mean(hour %in% 14:15, na.rm = TRUE))) |> # % between 14:00 and 15:59
  arrange(desc(complaints)) |>
  mutate(station = tools::toTitleCase(tolower(station_name)))

## 2. Save for the dashboard
saveRDS(bronx_top2_stations, "Dashboard/data/subway_stations.rds")