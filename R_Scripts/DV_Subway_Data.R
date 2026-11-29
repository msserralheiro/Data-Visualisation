# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Shared data for the NYC Subway analysis
#
# Every subway script starts with: source("R_Scripts/DV_Subway_Data.R")

if (!exists("nypd")) source("R_Scripts/DV_Data_Loading.R")

library(dplyr)


## 1. Subway complaints reported from January 2024 to June 2026
subway_data <- nypd |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY",
         report_year >= 2024) |>
  mutate(wday = factor(wday, levels = levels(wday),
                       labels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")))


## 2. Complaints per station and borough
# Rows without borough (NA) or station name ("(null)") are removed
subway_station <- subway_data |>
  filter(!is.na(boro_nm), station_name != "(null)") |>
  count(station_name, boro_nm, sort = TRUE)


## 3. Top 5 stations per borough
top5_stations <- subway_station |>
  group_by(boro_nm) |>
  slice_max(n, n = 5) |>
  ungroup()

# Borough order (most to least subway complaints), used in the facets
boro_order <- (subway_data |> count(boro_nm, sort = TRUE))$boro_nm
