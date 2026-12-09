# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Subway analysis: hourly profile of the busiest stations (interactive)
#
# Clicking a station (bar or line) highlights its hourly profile and compares it
# with the hourly profile of all subway complaints

source("R_Scripts/DV_Subway_Data.R")

library(dplyr)
library(ggplot2)


## 1. Data and interactive figure
library(tidyr)
library(plotly)
library(crosstalk)

# Subway complaints at the top 5 stations per borough, by hour of occurrence
station_hour <- subway_data |>
  semi_join(top5_stations, by = c("boro_nm", "station_name")) |>
  count(boro_nm, station_name, hour) |>
  complete(nesting(boro_nm, station_name), hour = 0:23,
           fill = list(n = 0)) |> # hours with no complaints get n = 0
  group_by(boro_nm, station_name) |>
  mutate(share = n / sum(n)) |> # percentage of complaints per hour of that station
  ungroup()

# Share of all subway complaints per hour (reference)
subway_hour <- subway_data |>
  count(hour) |>
  mutate(share = n / sum(n))

# SharedData links both plots: rows with the same key (borough + station) are 
# highlighted together across plots in the same group
shared_bars  <- SharedData$new(top5_stations, key = ~paste(boro_nm, station_name), group = "stations")
shared_lines <- SharedData$new(station_hour,  key = ~paste(boro_nm, station_name), group = "stations")

p4_shared <- ggplot(shared_bars, aes(x = n, y = reorder(station_name, n))) +
  geom_col(fill = "grey", width = 0.65) +
  geom_text(aes(label = scales::comma(n)), nudge_x = 150, size = 3) +
  facet_wrap(~factor(boro_nm, 
                     levels = boro_order), 
             scales = "free_y", ncol = 1) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.20))) +
  labs(title = "Top 5 Subway Stations per Borough",
       x = NULL, y = NULL,
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 12) + 
  theme(plot.title = element_text(size = 11, face = "bold"),
        strip.text = element_text(face = "bold", size = 9),
        axis.text.y = element_text(size = 7),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.caption = element_text(hjust = 0))

# Hourly profile of the top 5 stations per borough vs all subway
p5 <- ggplot(shared_lines, aes(x = hour, y = share)) +
  # one grey line per station (a station = borough + name)
  geom_line(aes(group = station_name,
                text = paste0(station_name, " (", boro_nm, ")",
                          "\n", hour, ":00 - ", scales::percent(share, accuracy = 0.1),
                          " (", n, " complaints)")),
            colour = "grey", linewidth = 0.4) +
  # reference: share of all subway complaints per hour
  geom_line(data = subway_hour, colour = "black") +
  geom_point(data = subway_hour, colour = "black", size = 1) +
  coord_cartesian(clip = "off") +
  scale_x_continuous(breaks = 0:23, expand = c(0, 0)) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, NA)) +
  labs(title = "Share of each station’s complaints by hour of occurrence",
       subtitle = "Share of each station’s complaints by hour of occurrence",
       x = "Hour of the day", y = "Percentage of subway complaints per station",
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor.x = element_blank(),
        plot.caption = element_text(hjust = 0),
        plot.title = element_text(size = 11, face = "bold"))

# Interactive barplot
bars_inter <- ggplotly(p4_shared, height = 700) |> highlight(color = "#E8792F") |>
  style(hoverinfo = "none")

# Interactive line plot
lines_inter <- ggplotly(p5, tooltip = "text", height = 700) |>
  highlight(color = "#E8792F", selected = attrs_selected(line = list(width = 3)))

# Put both interactive charts together
final_inter <- htmltools::tagList(htmltools::tags$h3("Clicking a station compares its hourly profile 
                                                    with all subway complaints (black line), 
                                                    revealing that many of the busiest stations 
                                                    have their own peaks.", 
                                                     style = "font-family: sans-serif;"),
                                  htmltools::tags$p("Instructions: Click on a bar or a line to highlight
                                                    a station and double-click to reset.", 
                                                    style = "font-family: sans-serif;"),
                                  bscols(widths = c(5, 7), bars_inter, lines_inter),
                                  htmltools::tags$p("Data: NYPD Complaint Data, NYC Open Data 
                                                    (complaints reported from January 2024 to June 2026)",
                                                    style = "font-family: sans-serif; font-size: 13px; color: grey;"))

htmltools::save_html(final_inter, "Figures/Nov22_ProgressCheck/Interactive/Subway_stations_hourly.html")


## H1.3: is the afternoon peak at the two busiest Bronx stations linked to school hours?

# Valid age groups (other values, such as "UNKNOWN" or impossible ages, are excluded)
valid_ages <- c("<18", "18-24", "25-44", "45-64", "65+")

# Complaints at the two Bronx stations with the most complaints
bronx_top2 <- subway_data |>
  filter(boro_nm == "BRONX",
         station_name %in% c("3 AVENUE-149 STREET", "HUNTS POINT AVENUE")) |>
  mutate(window = hour %in% 14:15, # TRUE between 14:00 and 15:59
         month  = as.integer(format(occurred_on, "%m")),
         summer = month %in% 7:8,  # TRUE in July and August (school holidays)
         weekend = wday %in% c("Sat", "Sun"))

# Test 1: share of suspects and victims under 18, in the 14:00-15:59 window vs the rest of the day
bronx_top2 |>
  group_by(station_name, window) |>
  summarise(n = n(),
            susp_under18 = mean(susp_age_group %in% "<18"),
            vic_under18  = mean(vic_age_group %in% "<18"),
            .groups = "drop")

# Test 2.1: share of complaints in the 14:00-15:59 window, school months vs July and August
bronx_top2 |>
  group_by(station_name, summer) |>
  summarise(n = n(), share_window = mean(window),.groups = "drop")

# Test 2.2: share of complaints in the 14:00-15:59 window, school weekdays vs weekend
bronx_top2 |>
  group_by(station_name, weekend) |>
  summarise(n = n(), share_window = mean(window),.groups = "drop")

# Test 3: top 5 offense types in the 14:00-15:59 window vs the rest of the day
bronx_top2 |>
  count(station_name, window, ofns_desc) |>
  group_by(station_name, window) |>
  mutate(share = n / sum(n)) |>
  slice_max(share, n = 5) |>
  arrange(station_name, window, desc(share)) |>
  print(n = Inf)

# Test 4: Detailed description of the main offense type, 14:00-15:59 only
bronx_top2 |>
  filter(window, ofns_desc == "OTHER OFFENSES RELATED TO THEFT") |>
  count(station_name, pd_desc, sort = TRUE)

## Figure: offense types at the two Bronx stations, 14:00-15:59 vs rest of the day
library(forcats)

offense_window <- bronx_top2 |>
  mutate(offense = fct_lump_n(ofns_desc, n = 5, other_level = "OTHER TYPES")) |> # top 5 offenses, rest grouped
  count(station_name, window, offense) |>
  group_by(station_name, window) |>
  mutate(share = n / sum(n)) |> # share of each offense within the station and time window
  ungroup() |>
  mutate(period  = factor(if_else(window, "14:00-15:59", "Rest of the day"),
                          levels = c("Rest of the day", "14:00-15:59")),
         offense = tools::toTitleCase(tolower(as.character(offense))),
         offense = fct_relevel(fct_reorder(offense, share), "Other Types"), # "Other types" at the bottom
         station = if_else(station_name == "3 AVENUE-149 STREET", "3 Av-149 St", "Hunts Point Av"))

p_offense <- ggplot(offense_window, aes(x = share, y = offense, fill = period)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = scales::percent(share, accuracy = 1)),
            position = position_dodge(width = 0.8), hjust = -0.15, size = 3) +
  facet_wrap(~station) +
  scale_fill_manual(values = c("Rest of the day" = "grey70", "14:00-15:59" = "#E8792F"),
                    breaks = c("14:00-15:59", "Rest of the day")) +
  scale_x_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.15))) +
  labs(title = "At both stations, the afternoon peak is mostly one offense type",
       subtitle = "Share of complaints by offense type, 14:00-15:59 vs the rest of the day",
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


