# Load the data and the shared subway tables (subway_data, subway_station, top5_stations)
source("R_Scripts/DV_Subway_Data.R")

library(dplyr)
library(ggplot2)

## TOP PLACES - WHY NYC SUBWAY 
# Names of the 6 most frequent places types
top_places <- nypd |> count(prem_typ_desc, sort = TRUE) |> slice_head(n = 6)

# Reports per year for each place
place_year <- nypd |>
  filter(prem_typ_desc %in% top_places$prem_typ_desc) |>
  count(report_year, prem_typ_desc)

# Subway complaints per year
subway_year <- place_year |> filter(prem_typ_desc == "TRANSIT - NYC SUBWAY")

library(forcats)

# Obtain order of places and apply to the chart
legend_order <- place_year |> group_by(prem_typ_desc) |>
  slice_max(report_year, n = 1) |> arrange(desc(n)) |>
  pull(prem_typ_desc)

place_year$prem_typ_desc <- 
  factor(place_year$prem_typ_desc, levels = legend_order)

# Table for this figure only: 2026 is excluded because its data ends in June
place_year_plot <- place_year |>
  filter(report_year < 2026)

p1 <- ggplot(place_year_plot, aes(x = report_year, y = n, color = prem_typ_desc)) +
  geom_line() +
  geom_line(data = place_year_plot |> filter(prem_typ_desc %in% c("STREET", "TRANSIT - NYC SUBWAY")),
    linewidth = 2) +
  labs(x = "Year reported", y = "Number of complaints", color = "Places",
       title = "Top 6 places with the most complaints,\n2020 to 2025",
       subtitle = "2026 excluded (its data ends in June)",
       caption = "Data: NYPD Complaint Data, NYC Open Data\n(complaints reported from January 2020 to December 2025)") +
  scale_x_continuous(breaks = 2020:2025) + 
  scale_y_continuous(labels = scales::label_comma()) +
  theme_minimal(base_size = 14) +
  theme(axis.text = element_text(size = 15),     # bigger axes and legend so they stay readable in print
        axis.title = element_text(size = 16),
        legend.text = element_text(size = 15),
        legend.title = element_text(size = 16),
        plot.caption = element_text(hjust = 0), 
        plot.title = element_text(face = "bold"))
p1
ggsave("Figures/EDA/Subway/Top6Places_Streets_Subway.png", 
       plot = p1, width = 9, height = 5.5, dpi = 300)

## Top places per borough, per 1,000 residents (2020-2025)
pop_2020 <- data.frame(
  boro_nm = c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND"),
  pop = c(1472654, 2736074, 1694251, 2405464, 495747)) # 2020 US Census

place_boro_year <- nypd |>
  filter(prem_typ_desc %in% top_places$prem_typ_desc,
         !is.na(boro_nm), report_year < 2026) |> # 2026 excluded (data ends in June)
  count(boro_nm, report_year, prem_typ_desc) |>
  left_join(pop_2020, by = "boro_nm") |>
  mutate(per_1000 = n / pop * 1000,
         prem_typ_desc = factor(prem_typ_desc, levels = legend_order))

p_boro <- ggplot(place_boro_year, aes(report_year, per_1000, colour = prem_typ_desc)) +
  geom_line() +
  geom_line(data = filter(place_boro_year, prem_typ_desc %in% c("STREET", "TRANSIT - NYC SUBWAY")),
            linewidth = 1.5) +
  facet_wrap(~boro_nm, nrow = 1) +
  scale_x_continuous(breaks = c(2020, 2025)) +
  labs(title = "The Bronx has the most street complaints per resident",
       subtitle = "Complaints per 1,000 residents, top 6 types of place",
       x = "Year reported", y = "Complaints per 1,000 residents", colour = "Places",
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2020 to December 2025); population: 2020 US Census") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0),
        legend.position = "bottom")
p_boro

## Street and subway complaints per 1,000 residents, by borough (2020-2025)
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

p_street_subway <- ggplot(street_subway_boro, aes(report_year, per_1000, group = borough)) +
  geom_line(colour = "grey70") +
  geom_line(data = filter(street_subway_boro, boro_nm == "BRONX"),
            colour = "#E8792F", linewidth = 1.5) +   # Bronx highlighted
  geom_text(data = filter(street_subway_boro, report_year == 2025),
            aes(label = borough), hjust = -0.1, size = 3) +  # borough name at the end of each line
  facet_wrap(~place, scales = "free_y") +   # street counts are much larger than subway counts
  scale_x_continuous(breaks = 2020:2025, expand = expansion(mult = c(0.02, 0.25))) +
  labs(title = "Street and subway complaints per resident, by borough",
       subtitle = "Complaints per 1,000 residents; the Bronx in orange",
       x = "Year reported", y = "Complaints per 1,000 residents",
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2020 to December 2025); population: 2020 US Census") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0),
        strip.text = element_text(face = "bold"),
        panel.grid.minor = element_blank())
p_street_subway

ggsave("Figures/EDA/Subway/Street_Subway_per_1000_by_Borough.png",
       plot = p_street_subway, width = 10, height = 6, dpi = 300)

## EDA ON NYC SUBWAY OCCURRENCES PER MONTH OF OCCURRENCE
# Table with offenses occurred in the subway per month per year 
subway_month <- nypd |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY",
         as.integer(format(occurred_on, "%Y")) == report_year) |>
  mutate(month = as.integer(format(occurred_on, "%m"))) |>
  count(report_year, month)
# Convert month numbers into an ordered factor with names (Jan, Feb, ...)
subway_month <- subway_month |>
  mutate(month = factor(month, levels = 1:12, labels = month.abb))

nypd |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY") |>
  summarise(share_dropped = mean(as.integer(format(occurred_on, "%Y")) != report_year))

# Heatmap of number of complaints in the NYC Subway per month over the years
p2 <- ggplot(subway_month, aes(factor(report_year), factor(month), fill = n)) + 
  geom_tile() +
  scale_y_discrete(limits = rev) +
  labs(title = "Subway complaints increased sharply since 2024",
       subtitle = "Complaints per month of occurrence, by report year\n(2026 data ends in June)", 
       x = "Year reported", y = "Month of occurrence", fill = "Number of\ncomplaints",
       caption = "Data: NYPD Complaint Data, NYC Open Data\n(complaints reported from January 2020 to June 2026)") +
  scale_fill_gradient(low = "#9ecae1", high = "#08306b") + 
  theme_minimal(base_size = 14) + 
  theme(axis.text = element_text(size = 15),     # bigger axes and legend so they stay readable in print
        axis.title = element_text(size = 16),
        legend.text = element_text(size = 15),
        legend.title = element_text(size = 16),
        panel.grid = element_blank(),
        plot.caption = element_text(hjust = 0),
        plot.title = element_text(face = "bold"))
p2

ggsave("Figures/EDA/Subway/HeatMap_Subway_Complaints.png", 
       plot = p2, width = 9, height = 5.5, dpi = 300)


## EDA ON NYC SUBWAY OCCURENCES PER WEEKDAY AND HOUR
## Question: "On which days and at what hours are subway complaints 
##           concentrated (between 2024 and 2026)?"
# subway_data (subway complaints, 2024 to June 2026) is created in R_Scripts/DV_Subway_Data.R
subway_data |> count(wday)
subway_data |> count(hour)

# Check NA values for hour column
nypd |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", report_year >= 2024) |>
  summarise(n_na_hour = sum(is.na(hour)), total = n())

# How many hour-0 rows are exactly 00:00:00 ro 12:00:00?
nypd |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", report_year >= 2024, hour == 0) |>
  count(exact_midnight = cmplnt_fr_tm == "00:00:00")
## NOTE: “We checked whether unknown times are recorded as 00:00:00 or 12:00:00 
##        in subway complaints: exact-hour records vary about 
##        200 and 500 per hour in every hour tested, so we kept all rows.”

p3 <- subway_data |> count(wday, hour) |>
  ggplot(aes(hour, wday, fill = n)) + 
  geom_tile() +
  scale_y_discrete(limits = rev) + scale_x_continuous(breaks = 0:23, expand = c(0, 0)) + 
  scale_fill_gradient(low = "#9ecae1", high = "#08306b") +
  labs(title = "1 in 5 complaints occurs Tuesday to Friday,\n14:00–17:59",
       subtitle = "Subway complaints by weekday and hour of occurrence",
       x = "Hour of the day", y = NULL, fill = "Number of Complaints",
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 14) + 
  theme(axis.text = element_text(size = 15),     # bigger axes and legend so they stay readable in print
        axis.title = element_text(size = 16),
        legend.text = element_text(size = 15),
        legend.title = element_text(size = 16),
        panel.grid = element_blank(), 
        plot.caption = element_text(hjust = 0), 
        plot.title = element_text(face = "bold"))
p3

ggsave("Figures/EDA/Subway/HeatMap_Subway_Complaints_hour_wday.png", 
       plot = p3, width = 9, height = 5.5, dpi = 300)

# Check default times: share of each hour's complaints recorded at exactly HH:00:00
subway_data |>
  mutate(tm = as.character(cmplnt_fr_tm),hour = as.integer(substr(tm, 1, 2))) |>
  group_by(hour) |>
  summarise(n= n(), at_exact_hour = sum(substr(tm, 4, 8) == "00:00"),
            pct_exact = round(100 * at_exact_hour / n, 1)) |>
  print(n = 24)

# Exact 00:00 and 12:00 against the neighboring minutes (professor suggestion)
subway_data |>
  mutate(tm = as.character(cmplnt_fr_tm)) |>
  filter(tm %in% c("23:58:00", "23:59:00", "00:00:00", "00:01:00", "00:02:00",
                   "11:58:00", "11:59:00", "12:00:00", "12:01:00", "12:02:00")) |>
  count(tm)

## Question: "At what hours are subway complaints concentrated?"
p3_hour <- subway_data |> count(hour) |>
  ggplot(aes(hour, n)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = 0:23) +
  scale_y_continuous(labels = scales::label_comma(), limits = c(0, NA)) +
  labs(title = "Subway complaints peak in the afternoon, 14h-17h",
       subtitle = "Subway complaints by hour of occurrence",
       x = "Hour of the day", y = "Number of complaints",
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 14) +
  theme(axis.text = element_text(size = 15),     # bigger axes and legend so they stay readable in print
        axis.title = element_text(size = 16),
        legend.text = element_text(size = 15),
        legend.title = element_text(size = 16),
        plot.caption = element_text(hjust = 0),
        panel.grid.minor.x = element_blank(),
        plot.title = element_text(face = "bold"))
p3_hour
ggsave("Figures/EDA/Subway/Subway_Complaints_hour.png", 
       plot = p3_hour, width = 9, height = 5.5, dpi = 300)

p3_hour_percentage <- subway_data |> 
  count(hour) |> mutate(share = n / sum(n)) |>
  ggplot(aes(hour, share)) +
  geom_line() +
  geom_point(size = 1) +
  scale_x_continuous(breaks = 0:23) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, NA)) +
  labs(title = "Subway complaints peak in the afternoon, 14h-17h",
       subtitle = "Share of all subway complaints by hour of occurrence",
       x = "Hour of the day", y = "Share of subway complaints",
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 12) +
  theme(plot.caption = element_text(hjust = 0),
        panel.grid.minor.x = element_blank(),
        plot.title = element_text(face = "bold"))
p3_hour_percentage

# Percentage of all subway complaints that fall in Tue-Fri, between 14h and 18h (exclusive)
# (compare it with the percentage of the week that block represents: 4 days x 4 hours = 16 of 168 cells, about 9.5%)
subway_data |>
  summarise(share_block = mean(wday %in% c("Tue", "Wed", "Thu", "Fri") & hour %in% 14:17))
# Results: About 21.1% of complaints fall on Tuesday to Friday afternoons.


## EDA ON STATION NAMES AND BOROUGHS
subway_data |> count(station_name, sort = TRUE) # 3 "(null)" rows 
subway_data |> count(boro_nm, sort = TRUE) # 24 NA rows -> remove these lines

# subway_station and top5_stations are created in R_Scripts/DV_Subway_Data.R
# (rows with NA borough or "(null)" station are removed there)

p4 <- ggplot(top5_stations, aes(x = n, y = reorder(station_name, n))) +
  geom_col(fill = "grey", width = 0.65) +
  geom_col(data = top5_stations |> group_by(boro_nm) |> slice_max(n, n = 1),
           fill = "#E8792F", width = 0.65) +
  geom_text(aes(label = scales::comma(n)), hjust = -0.1, size = 4) +
  facet_wrap(~factor(boro_nm, 
                     levels = (subway_data |> count(boro_nm, sort = TRUE))$boro_nm), 
             scales = "free_y", ncol = 1) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.20))) +
  labs(title = "Top 5 Subway Stations per Borough",
       x = NULL, y = NULL,
       caption = "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 12) + 
  theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        strip.text = element_text(face = "bold", size = 12),
        axis.text.y = element_text(size = 10),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.caption = element_text(hjust = 0))
p4

ggsave("Figures/EDA/Subway/Top5_Stations_per_Borough.png", 
       plot = p4, width = 10, height = 14, dpi = 300)
