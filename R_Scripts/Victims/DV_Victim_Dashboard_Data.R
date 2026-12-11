# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Data for the dashboard: Victims tab
# Same tables as Steps 7, 12, 13 and 15 of DV_Bronx_Victim_Analysis_Final.R,
# for the whole Bronx ("All precincts") and for each of the 12 Bronx precincts
#
# Output: Dashboard/data/victim_hourly.rds, Dashboard/data/victim_age_quality.rds
#         and Dashboard/data/bronx_precinct_map.rds (precinct boundaries, needs internet)
# Run once from the project root.

if (!exists("nypd")) source("R_Scripts/DV_Data_Loading.R")

library(dplyr)
library(tidyr)

valid_ages <- c("<18", "18-24", "25-44", "45-64", "65+")

# The 8 offenses selected in the victim analysis, with readable names
offense8 <- c("SEX CRIMES"                   = "Sex Crimes",
              "RAPE"                         = "Rape",
              "ASSAULT 3 & RELATED OFFENSES" = "Assault 3",
              "FELONY ASSAULT"               = "Felony Assault",
              "ROBBERY"                      = "Robbery",
              "GRAND LARCENY"                = "Grand Larceny",
              "PETIT LARCENY"                = "Petit Larceny",
              "HARRASSMENT 2"                = "Harassment 2")


## 1. Bronx complaints reported from January 2024 to June 2026 (Step 7)
bronx_eda <- nypd |>
  filter(boro_nm == "BRONX",
         reported_on >= as.Date("2024-01-01"),
         reported_on <  as.Date("2026-07-01"))

nrow(bronx_eda)  # 319 193

# Each complaint appears twice: once in "All precincts" and once in its own precinct.
# Complaints outside the 12 Bronx precincts are only in "All precincts".
bronx_precincts <- c("40", "41", "42", "43", "44", "45",
                     "46", "47", "48", "49", "50", "52")

bronx_eda <- bind_rows(
  mutate(bronx_eda, precinct = "All precincts"),
  bronx_eda |>
    mutate(precinct = as.character(addr_pct_cd)) |>
    filter(precinct %in% bronx_precincts)
)

count(bronx_eda, precinct)  # "All precincts" = 319 193, then each precinct


## 2. Share of complaints without a valid victim age, per offense (Step 12)
victim_age_quality <- bronx_eda |>
  filter(ofns_desc %in% names(offense8)) |>
  group_by(precinct, ofns_desc) |>
  summarise(complaints = n(),
            missing_age_pct = round(100 * mean(!vic_age_group %in% valid_ages), 1),
            .groups = "drop") |>
  mutate(offense = unname(offense8[ofns_desc]))


## 3. Hourly counts and percentages per offense and victim age group (Step 13)
# Inclusion criteria of the final analysis: valid victim age, victim sex M or F
# (leaves out complaints whose victim is a business, the state, etc.) and a valid hour
victim_hourly <- bronx_eda |>
  filter(ofns_desc %in% names(offense8),
         vic_age_group %in% valid_ages,
         vic_sex %in% c("M", "F"),
         hour %in% 0:23) |>
  count(precinct, ofns_desc, vic_age_group, hour, name = "group_hour_n") |>
  complete(precinct, ofns_desc, vic_age_group, hour = 0:23,
           fill = list(group_hour_n = 0)) |>
  group_by(precinct, ofns_desc, vic_age_group) |>
  mutate(group_total_n = sum(group_hour_n),
         group_hour_pct = 100 * group_hour_n / group_total_n) |>
  ungroup()


## 4. Benchmark: the other 4 age groups combined, per offense and hour (Step 15)
victim_hourly <- victim_hourly |>
  group_by(precinct, ofns_desc, hour) |>
  mutate(all_hour_n = sum(group_hour_n)) |>
  group_by(precinct, ofns_desc) |>
  mutate(all_total_n = sum(group_hour_n)) |>
  ungroup() |>
  mutate(other_hour_n   = all_hour_n - group_hour_n,
         other_total_n  = all_total_n - group_total_n,
         other_hour_pct = 100 * other_hour_n / other_total_n,
         gap_pp         = group_hour_pct - other_hour_pct,
         offense        = unname(offense8[ofns_desc])) |>
  select(precinct, offense, vic_age_group, hour,
         group_hour_n, group_total_n, group_hour_pct,
         other_hour_n, other_total_n, other_hour_pct, gap_pp)

nrow(victim_hourly)  # 13 (all + 12 precincts) x 8 offenses x 5 age groups x 24 hours = 12 480


## 5. Save for the dashboard
saveRDS(victim_hourly,      "Dashboard/data/victim_hourly.rds")
saveRDS(victim_age_quality, "Dashboard/data/victim_age_quality.rds")


## 6. Precinct boundaries for the precinct map (NYC Open Data, "Police Precincts")
# Downloaded once from NYC Open Data; only the 12 Bronx precincts are kept.
# st_simplify() removes detail the small map does not need (in metres, so in UTM 18N).
library(sf)

precinct_url <- "https://data.cityofnewyork.us/api/geospatial/y76i-bdw7?method=export&format=GeoJSON"
precinct_file <- tempfile(fileext = ".geojson")
download.file(precinct_url, precinct_file, mode = "wb")

bronx_precinct_map <- st_read(precinct_file, quiet = TRUE) |>
  filter(precinct %in% bronx_precincts) |>
  select(precinct) |>
  st_transform(32618) |>
  st_simplify(dTolerance = 15) |>
  st_transform(4326)

nrow(bronx_precinct_map)  # 12

saveRDS(bronx_precinct_map, "Dashboard/data/bronx_precinct_map.rds")
