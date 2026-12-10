# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Subway analysis: hourly profile of the busiest stations (interactive)
#
# Clicking a station (bar or line) highlights its hourly profile and compares it
# with the hourly profile of all subway complaints.

source("R_Scripts/DV_Subway_Data.R")

library(dplyr)
library(ggplot2)


## 1. Data and interactive figure
library(tidyr)
library(plotly)
library(crosstalk)

# Victim types in subway complaints (M/F = person, E = State of NY, D = business)
subway_data |> count(vic_sex, sort = TRUE)

# Keep only complaints with a person as victim
subway_data <- subway_data |> filter(vic_sex %in% c("M", "F"))

# Top 5 stations per borough again, now with person-victim complaints only
subway_station <- subway_data |>
  filter(!is.na(boro_nm), station_name != "(null)") |>
  count(station_name, boro_nm, sort = TRUE)

top5_stations <- subway_station |>
  group_by(boro_nm) |>
  slice_max(n, n = 5) |>
  ungroup()

boro_order <- (subway_data |> count(boro_nm, sort = TRUE))$boro_nm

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

htmltools::save_html(final_inter, "Figures/EDA/Subway/Subway_stations_hourly_victims.html")
