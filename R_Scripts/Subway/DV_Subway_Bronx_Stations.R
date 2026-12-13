# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Subway analysis: the afternoon peak (H1.1 and H1.3)
#
# H1.1: what makes up the Tue-Fri 14:00-17:59 peak in the whole subway?
# H1.3: why do the two Bronx stations with the most complaints (3 Avenue-149 Street and
#       Hunts Point Avenue) peak at 14:00-17:59? School hours, ridership or enforcement?

source("R_Scripts/DV_Subway_Data.R")

library(dplyr)
library(ggplot2)
library(forcats)
library(lubridate)


## H1.1: share of theft of services (fare evasion) in the Tue-Fri 14:00-17:59 window vs the rest of the week
subway_data |>
  mutate(window_h11 = wday %in% c("Tue", "Wed", "Thu", "Fri") & hour %in% 14:17) |>
  group_by(window_h11) |>
  summarise(complaints = n(),
            theft_of_services = mean(grepl("THEFT OF SERVICES", pd_desc)))

# H1.1: share of complaints in the window by year reported (is the pattern stable over time?)
subway_data |>
  group_by(report_year) |>
  summarise(complaints = n(),
            share_window = mean(wday %in% c("Tue", "Wed", "Thu", "Fri") & hour %in% 14:17))

# H1.1: share of complaints in the window, fare evasion vs other offenses
subway_data |>
  mutate(fare_evasion = grepl("THEFT OF SERVICES", pd_desc)) |>
  group_by(fare_evasion) |>
  summarise(complaints = n(),
            share_window = mean(wday %in% c("Tue", "Wed", "Thu", "Fri") & hour %in% 14:17))

# H1.1: share of passenger entries in the same window, whole subway
# MTA hourly ridership summed over all stations per day and hour (transit_mode = "subway"),
# downloaded from data.ny.gov with a query (Jan 2024 - Jun 2026)
mta_all <- bind_rows(read.csv("Data/MTA_all_2024.csv"),
                     read.csv("Data/MTA_all_2025_2026.csv")) |>
  mutate(wd = wday(as_date(ymd_hms(day)), week_start = 1)) # 1 = Mon ... 7 = Sun

mta_all |>
  summarise(share_window = sum(riders[wd %in% 2:5 & hour %in% 14:17]) / sum(riders))

## H1.3 data: complaints at the two Bronx stations with the most complaints
bronx_top2 <- subway_data |>
  filter(boro_nm == "BRONX",
         station_name %in% c("3 AVENUE-149 STREET", "HUNTS POINT AVENUE")) |>
  mutate(window  = hour %in% 14:17, # TRUE between 14:00 and 17:59
         month   = as.integer(format(occurred_on, "%m")),
         summer  = month %in% 7:8,  # TRUE in July and August (school holidays)
         weekend = wday %in% c("Sat", "Sun"))


## Is the peak linked to school hours?
# Test 1: share of suspects and victims under 18, in the 14:00-17:59 window vs the rest of the day
bronx_top2 |>
  group_by(station_name, window) |>
  summarise(n = n(),
            susp_under18 = mean(susp_age_group %in% "<18"),
            vic_under18  = mean(vic_age_group %in% "<18"),
            .groups = "drop")

# Test 2.1: share of complaints in the 14:00-17:59 window, school months vs July and August
bronx_top2 |>
  group_by(station_name, summer) |>
  summarise(n = n(), share_window = mean(window), .groups = "drop")

# Test 2.2: share of complaints in the 14:00-17:59 window, weekdays vs weekend
bronx_top2 |>
  group_by(station_name, weekend) |>
  summarise(n = n(), share_window = mean(window), .groups = "drop")


## Which offenses make up the peak?
# Detailed description of the main offense type, 14:00-17:59 only
bronx_top2 |>
  filter(window, ofns_desc == "OTHER OFFENSES RELATED TO THEFT") |>
  count(station_name, pd_desc, sort = TRUE)

# Offense types, 14:00-17:59 vs rest of the day
offense_window <- bronx_top2 |>
  mutate(offense = fct_lump_n(ofns_desc, n = 5, other_level = "OTHER TYPES")) |> # top 5 offenses, rest grouped
  count(station_name, window, offense) |>
  group_by(station_name, window) |>
  mutate(share = n / sum(n)) |> # share of each offense within the station and time window
  ungroup() |>
  mutate(period  = factor(if_else(window, "14:00-17:59", "Rest of the day"),
                          levels = c("Rest of the day", "14:00-17:59")),
         offense = tools::toTitleCase(tolower(as.character(offense))),
         offense = fct_relevel(fct_reorder(offense, share), "Other Types"), # "Other types" at the bottom
         station = if_else(station_name == "3 AVENUE-149 STREET", "3 Av-149 St", "Hunts Point Av"))

p_offense <- ggplot(offense_window, aes(x = share, y = offense, fill = period)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = scales::percent(share, accuracy = 1)),
            position = position_dodge(width = 0.8), hjust = -0.15, size = 3) +
  facet_wrap(~station) +
  scale_fill_manual(values = c("Rest of the day" = "grey70", "14:00-17:59" = "#E8792F"),
                    breaks = c("14:00-17:59", "Rest of the day")) +
  scale_x_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.15))) +
  labs(title = "At both stations, the afternoon peak is mostly one offense type",
       subtitle = "Share of complaints by offense type, 14:00-17:59 vs the rest of the day",
       x = "Share of the station's complaints", y = NULL, fill = NULL,
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0),
        strip.text = element_text(face = "bold"),
        legend.position = "top",
        panel.grid.major.y = element_blank(),
        panel.grid.minor.x = element_blank())
p_offense

ggsave("Figures/EDA/Subway/Bronx_Top2_Stations_Offenses_Window.png",
       plot = p_offense, width = 10, height = 6, dpi = 300)

# Suspect age groups in fare-evasion complaints, 14:00-17:59
bronx_top2 |>
  filter(window, grepl("THEFT OF SERVICES", pd_desc)) |>
  count(station_name, susp_age_group)


## Is the peak routine or a one-off operation?
# Number of different days with complaints in the window
bronx_top2 |>
  filter(window) |>
  group_by(station_name) |>
  summarise(complaints = n(),
            days = n_distinct(as.Date(occurred_on)))

# 14:00-17:59 complaints by weekday
p_wday <- bronx_top2 |>
  filter(window) |>
  count(station_name, wday) |>
  ggplot(aes(x = wday, y = n)) +
  geom_col(fill = "#E8792F") +
  facet_wrap(~station_name) +
  labs(title = "14:00-17:59 complaints by weekday",
       subtitle = "3 Avenue-149 Street and Hunts Point Avenue (Bronx)",
       x = NULL, y = "Number of complaints",
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0),
        panel.grid.major.x = element_blank())
p_wday

ggsave("Figures/EDA/Subway/Bronx_Top2_weekday.png",
       plot = p_wday, width = 10, height = 5, dpi = 300)


## Does ridership explain the peak? (MTA hourly ridership, Jan2024-Jun2026)
mta_2024 <- read.csv("Data/MTA_Subway_Hourly_Ridership__2024_20261209.csv")
mta_2025 <- read.csv("Data/MTA_Subway_Hourly_Ridership__2025_2026_20261209.csv") |>
  mutate(ridership = as.numeric(gsub(",", "", ridership))) # some values have a thousands comma ("1,055")

# Entries per station and hour of the day, and the share of each hour in the station's day
station_hour_ridership <- bind_rows(mta_2024, mta_2025) |>
  mutate(hour = hour(mdy_hms(transit_timestamp))) |> # timestamps look like "12/25/2024 08:00:00 AM"
  count(station_complex, hour, wt = ridership, name = "ridership") |>
  group_by(station_complex) |>
  mutate(share = ridership / sum(ridership))

# Complaints per station and hour of the day, and the share of each hour in the station's day
station_hour_complaints <- bronx_top2 |>
  count(station_name, hour) |>
  group_by(station_name) |>
  mutate(share = n / sum(n)) |>
  ungroup() |>
  mutate(station_complex = if_else(station_name == "3 AVENUE-149 STREET",
                                   "3 Av-149 St (2,5)", "Hunts Point Av (6)")) # MTA names

# Share of complaints vs share of entries, per station and hour
complaints_vs_ridership <- station_hour_complaints |>
  select(station_complex, hour, complaints = share) |>
  left_join(select(station_hour_ridership, station_complex, hour, ridership = share),
            by = c("station_complex", "hour"))

complaints_vs_ridership |> filter(hour %in% 14:17)

# Complaints per million entries, per station (Jan 2024 - Jun 2026)
station_hour_complaints |>
  count(station_complex, wt = n, name = "complaints") |>
  left_join(station_hour_ridership |>
              ungroup() |>
              count(station_complex, wt = ridership, name = "entries"),
            by = "station_complex") |>
  mutate(per_million = complaints / entries * 1e6)

# Share of complaints vs share of entries by hour
p_ridership <- ggplot(complaints_vs_ridership, aes(x = hour)) +
  geom_line(aes(y = ridership, colour = "Entries (MTA ridership)")) +
  geom_line(aes(y = complaints, colour = "Complaints (NYPD)"), linewidth = 1) +
  facet_wrap(~station_complex) +
  scale_colour_manual(values = c("Complaints (NYPD)" = "#E8792F",
                                 "Entries (MTA ridership)" = "grey50")) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, NA)) +
  labs(title = "At both stations, complaints peak at 14:00-17:59 far more than entries do",
       subtitle = "Share of each station's complaints and entries by hour of the day",
       x = "Hour of the day", y = "Share of the station's daily total", colour = NULL,
       caption = "Data: NYPD Complaint Data and MTA Subway Hourly Ridership, NY Open Data (January 2024 to June 2026)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0),
        strip.text = element_text(face = "bold"),
        legend.position = "top",
        panel.grid.minor = element_blank())
p_ridership

ggsave("Figures/EDA/Subway/Bronx_Top2_Complaints_vs_Ridership.png",
       plot = p_ridership, width = 10, height = 5, dpi = 300)

# Print version for the report: one column wide (3.5 in), all text 10 pt, panels stacked.
# No title, subtitle or caption: in the report this goes in the figure caption (IEEE style).
# The wide version above is the one used in the dashboard (copy in Dashboard/www/).
p_ridership_report <- ggplot(complaints_vs_ridership, aes(x = hour)) +
  annotate("rect", xmin = 13.5, xmax = 17.5, ymin = -Inf, ymax = Inf,
           fill = "#E8792F", alpha = 0.12) + # 14:00-17:59 window, drawn under the lines
  geom_line(aes(y = ridership, colour = "Entries")) +
  geom_line(aes(y = complaints, colour = "Complaints"), linewidth = 0.9) +
  facet_wrap(~station_complex, ncol = 1) +
  scale_colour_manual(values = c("Complaints" = "#E8792F",
                                 "Entries" = "grey50")) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, NA)) +
  labs(x = "Hour of the day", y = "Share of the daily total", colour = NULL) +
  theme_minimal(base_size = 10) +
  theme(axis.title = element_text(size = 10),
        axis.text = element_text(size = 10),
        legend.text = element_text(size = 10),
        strip.text = element_text(face = "bold", size = 10),
        legend.position = "top",
        legend.margin = margin(0, 0, 0, 0),
        panel.grid.minor = element_blank())
p_ridership_report

ggsave("Figures/Article/Bronx_Top2_Complaints_vs_Ridership_Report.png",
       plot = p_ridership_report, width = 3.5, height = 3.8, dpi = 300)


## Do the streets around the two stations also peak at 14:00-17:59?
source("R_Scripts/DV_Bronx_Data.R") # bronx_street: Bronx street complaints, Jan 2024 - Jun 2026

bronx_street |>
  mutate(area = case_when(
    abs(latitude - 40.8161) < 0.002 & abs(longitude + 73.9178) < 0.0025 ~ "Around 3 Av-149 St",    # about 200 m
    abs(latitude - 40.8209) < 0.002 & abs(longitude + 73.8906) < 0.0025 ~ "Around Hunts Point Av",
    TRUE ~ "Rest of the Bronx")) |>
  group_by(area) |>
  summarise(complaints = n(),
            share_window = mean(hour %in% 14:17, na.rm = TRUE)) # share between 14:00 and 17:59

# Who is the victim? Person (M/F) vs State of NY or organization (E/D), and share of fare evasion
bronx_top2 |>
  group_by(station_name, window) |>
  summarise(n = n(),
            victim_person    = mean(vic_sex %in% c("M", "F")),
            victim_state_org = mean(vic_sex %in% c("D", "E")),
            fare_evasion     = mean(grepl("THEFT OF SERVICES", pd_desc)),
            .groups = "drop")