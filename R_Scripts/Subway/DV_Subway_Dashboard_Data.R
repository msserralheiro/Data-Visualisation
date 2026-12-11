# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Data for the dashboard: Subway tab, the stations on the Streets map and the
# borough comparison of the "Why the Bronx" tab
#
# Output: Dashboard/data/subway_*.rds, Dashboard/data/intro_borough.rds and intro_places.rds
# Run once from the project root.

source("R_Scripts/DV_Subway_Data.R")

library(dplyr)
library(tidyr)
library(forcats)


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

## 2. Save for the dashboard (Streets tab)
saveRDS(bronx_top2_stations, "Dashboard/data/subway_stations.rds")


## 3. Subway tab: complaints by weekday and hour, per borough
# (as HeatMap_Subway_Complaints_hour_wday.png in R_Scripts/EDA/DV_EDA_subway.R)
subway_wday_hour <- subway_data |>
  filter(!is.na(boro_nm), !is.na(hour)) |>
  count(boro_nm, wday, hour) |>
  complete(boro_nm, wday, hour = 0:23, fill = list(n = 0))

nrow(subway_wday_hour)  # 5 boroughs x 7 days x 24 hours = 840


## 4. Subway tab: top 5 stations per borough and their hourly profile
# (as Subway_stations_hourly.html in R_Scripts/Subway/DV_Subway_Stations_Hourly.R)
subway_station_hour <- subway_data |>
  semi_join(top5_stations, by = c("boro_nm", "station_name")) |>
  count(boro_nm, station_name, hour) |>
  complete(nesting(boro_nm, station_name), hour = 0:23,
           fill = list(n = 0)) |>          # hours with no complaints get n = 0
  group_by(boro_nm, station_name) |>
  mutate(share = n / sum(n)) |>            # share of the station's complaints in each hour
  ungroup()

# Reference: share of all subway complaints per hour
subway_hour <- subway_data |>
  count(hour) |>
  mutate(share = n / sum(n))


## 5. Subway tab: offense types at the 2 Bronx stations, 14:00-15:59 vs rest of the day
# (as Bronx_Top2_Stations_Offenses_Window.png in R_Scripts/Subway/DV_Subway_Stations_Hourly.R)
offense_window <- subway_data |>
  filter(boro_nm == "BRONX",
         station_name %in% c("3 AVENUE-149 STREET", "HUNTS POINT AVENUE")) |>
  mutate(window = hour %in% 14:15) |>
  mutate(offense = fct_lump_n(ofns_desc, n = 5, other_level = "OTHER TYPES")) |> # top 5 offenses, rest grouped
  count(station_name, window, offense) |>
  group_by(station_name, window) |>
  mutate(share = n / sum(n)) |>
  ungroup() |>
  mutate(period  = factor(if_else(window, "14:00-15:59", "Rest of the day"),
                          levels = c("Rest of the day", "14:00-15:59")),
         offense = tools::toTitleCase(tolower(as.character(offense))),
         offense = fct_relevel(fct_reorder(offense, share), "Other Types"), # "Other types" at the bottom
         station = if_else(station_name == "3 AVENUE-149 STREET", "3 Av-149 St", "Hunts Point Av"))


## 6. Why the Bronx tab: street and subway complaints per 1,000 residents, by borough (2020-2025)
# (as Street_Subway_per_1000_by_Borough.png in R_Scripts/EDA/DV_EDA_subway.R)
pop_2020 <- data.frame(
  boro_nm = c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND"),
  pop = c(1472654, 2736074, 1694251, 2405464, 495747)) # 2020 US Census

street_subway_boro <- nypd |>
  filter(prem_typ_desc %in% c("STREET", "TRANSIT - NYC SUBWAY"),
         !is.na(boro_nm), report_year < 2026) |> # 2026 excluded (data ends in June)
  count(boro_nm, report_year, prem_typ_desc) |>
  left_join(pop_2020, by = "boro_nm") |>
  mutate(per_1000 = n / pop * 1000,
         place = if_else(prem_typ_desc == "STREET", "Street", "Subway"),
         borough = tools::toTitleCase(tolower(boro_nm)))


## 6b. Why the Bronx tab: complaints per year for the 6 places with the most complaints (all NYC, 2020-2025)
# (as Top6Places_Streets_Subway.png in R_Scripts/EDA/DV_EDA_subway.R)
top6_places <- nypd |> count(prem_typ_desc, sort = TRUE) |> slice_head(n = 6) |> pull(prem_typ_desc)

intro_places <- nypd |>
  filter(prem_typ_desc %in% top6_places, report_year < 2026) |>   # 2026 excluded (data ends in June)
  count(report_year, prem_typ_desc) |>
  mutate(place = tools::toTitleCase(tolower(prem_typ_desc)))

count(intro_places, place)  # 6 places x 6 years


## 7. Save for the dashboard
saveRDS(subway_wday_hour,    "Dashboard/data/subway_wday_hour.rds")
saveRDS(top5_stations,       "Dashboard/data/subway_top5.rds")
saveRDS(subway_station_hour, "Dashboard/data/subway_station_hour.rds")
saveRDS(subway_hour,         "Dashboard/data/subway_hour.rds")
saveRDS(offense_window,      "Dashboard/data/subway_offense_window.rds")
saveRDS(street_subway_boro,  "Dashboard/data/intro_borough.rds")
saveRDS(intro_places,        "Dashboard/data/intro_places.rds")
