# Data Visualization - Borough Temporal Analysis
# NYPD Complaint Data: January 2024 - June 2026
#
# Research focus -
# Explore how complaint patterns vary across NYC boroughs
# over time, including monthly, hourly, and weekday patterns.
#
# Date filter definition -
# Use occurrence dates rather than report dates.
#
# Comparison periods -
# 1. Full years: 2024 vs 2025
# 2. January-June: 2024, 2025, and 2026
# 3. Monthly trends: January 2024 - June 2026
#
# Data loading:
# Load the data only if it is not already in memory
if (!exists("nypd")) source("R_Scripts/DV_Data_Loading.R")

### LIBRARIES

library(dplyr)
library(ggplot2)
library(plotly)

# Step 1 - filter data by occurrence date
nypd_temporal <- nypd |>
  filter(
    occurred_on >= as.Date("2024-01-01"),
    occurred_on <= as.Date("2026-06-30")
  )
nrow(nypd_temporal)

# Step 2 - check borough distribution
nypd_temporal |>
  count(boro_nm, sort = TRUE)

# Step 3 - create a separate dataset for borough analysis
# Exclude 2,972 records (0.21%) with missing borough information.
# The new dataset called nypd_borough contains 1,417,263 records.
# The original nypd_temporal dataset remains unchanged.

nypd_borough <- nypd_temporal |>
  filter(!is.na(boro_nm))

nrow(nypd_borough)

### RESEARCH QUESTION 1 - Monthly Complaint Trends by Borough
# How have recorded complaints changed over time across
# NYC's five boroughs from January 2024 to June 2026?

# Analysis - monthly complaint counts by borough
# Visualization - Interactive line chart (ggplot2 + Plotly)

# Step 4 - aggregate complaints by month and borough

monthly_borough <- nypd_borough |>
  mutate(month = as.Date(format(occurred_on, "%Y-%m-01"))) |>
  count(month, boro_nm, name = "complaints")

head(monthly_borough, 10)

# Hypothesis - monthly complaint counts show recurring seasonal
# patterns across the five boroughs, although complaint volumes may differ.

# Step 5 - visualize monthly complaint trends by borough

p_monthly <- ggplot(
  monthly_borough,
  aes(
    x = month,
    y = complaints,
    colour = boro_nm,
    group = boro_nm,
    text = paste0(
      "Borough: ", boro_nm,
      "<br>Month: ", format(month, "%B %Y"),
      "<br>Complaints: ", format(complaints, big.mark = ",")
    )
  )
) +
  geom_line(linewidth = 1) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  labs(
    title = "Monthly NYPD Complaints by Borough",
    subtitle = "Occurrence dates: January 2024 - June 2026",
    x = "Month",
    y = "Number of complaints",
    colour = "Borough"
  ) +
  theme_minimal()

p_monthly

# Step 6 - save monthly complaint chart

ggsave(
  filename = "Figures/Nov22_ProgressCheck/Temporal_Patterns/Monthly_Borough_Complaints.png",
  plot = p_monthly,
  width = 12,
  height = 6,
  dpi = 300
)

### Preliminary Findings - Research Question 1

# Brooklyn has the highest monthly complaint counts in absolute numbers.

# Step 7 - convert monthly complaint chart to interactive Plotly

p_monthly_interactive <- ggplotly(p_monthly, tooltip = "text")

p_monthly_interactive

# Step 8 - save interactive monthly complaint chart

htmlwidgets::saveWidget(
  p_monthly_interactive,
  file = "Figures/Nov22_ProgressCheck/Temporal_Patterns/Monthly_Borough_Complaints.html",
  selfcontained = TRUE
)

### POPULATION-ADJUSTED MONTHLY RATE

# Step 9 - add borough population and compute per-1,000 rate

pop_2020 <- data.frame(
  boro_nm = c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND"),
  pop     = c(1472654, 2736074, 1694251, 2405464, 495747)
)

monthly_rate <- monthly_borough |>
  left_join(pop_2020, by = "boro_nm") |>
  mutate(per_1000 = complaints / pop * 1000,
         bronx    = boro_nm == "BRONX",
         borough  = tools::toTitleCase(tolower(boro_nm)))

months_bronx_top <- monthly_rate |>
  group_by(month) |>
  slice_max(per_1000, n = 1) |>
  ungroup() |>
  summarise(bronx = sum(boro_nm == "BRONX"), months = n())

# Step 10 - visualize population-adjusted monthly complaint rate

end_labels <- monthly_rate |>
  filter(month == max(month))

p_monthly_rate <- ggplot(monthly_rate,
                         aes(x = month, y = per_1000, group = borough,
                             colour    = bronx,
                             linewidth = bronx)) +
  geom_line() +
  geom_text(data = end_labels,
            aes(label = borough), hjust = -0.1, size = 3.6,
            show.legend = FALSE) +
  scale_colour_manual(values    = c(`TRUE` = "#E8792F", `FALSE` = "#9AA3AB"), guide = "none") +
  scale_linewidth_manual(values = c(`TRUE` = 1.3,       `FALSE` = 0.7),       guide = "none") +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y",
               expand = expansion(mult = c(0.01, 0.12))) +
  scale_y_continuous(breaks = 3:8) +
  labs(title    = paste0("The Bronx has the highest complaint rate of any borough in all ",
                         months_bronx_top$months, " months"),
       subtitle = "Complaints per 1,000 residents, by month of occurrence (January 2024 - June 2026)",
       x = NULL, y = "Complaints per 1,000 residents",
       caption  = paste("Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)",
                        "Population: U.S. Census Bureau, 2020 Census (fixed), via NYC Department of City Planning",
                        sep = "\n")) +
  theme_minimal(base_size = 12) +
  theme(plot.title       = element_text(face = "bold"),
        plot.caption     = element_text(hjust = 1),
        panel.grid.minor = element_blank())

p_monthly_rate

# Step 11 - save population-adjusted chart

ggsave(
  filename = "Figures/Nov22_ProgressCheck/Temporal_Patterns/Monthly_Borough_Complaints_Per_1000.png",
  plot = p_monthly_rate,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Step 12 - prepare January-June comparison for 2024, 2025 and 2026
# Use monthly complaint counts already aggregated by borough.
# Compare the same six months across all three years.

monthly_comparison <- monthly_borough |>
  mutate(
    year = as.integer(format(month, "%Y")),
    month_num = as.integer(format(month, "%m"))
  ) |>
  filter(month_num <= 6)

# Step 13 - visualize Jan-Jun complaint trends across three years

p_comparison <- ggplot(
  monthly_comparison,
  aes(
    x = month_num,
    y = complaints,
    colour = factor(year),
    group = year
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ boro_nm, scales = "free_y") +
  scale_x_continuous(
    breaks = 1:6,
    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun")
  ) +
  labs(
    title = "NYPD Complaints: Jan-Jun Comparison",
    subtitle = "2024, 2025 and 2026 | Based on occurrence dates",
    x = "Month",
    y = "Number of complaints",
    colour = "Year"
  ) +
  theme_minimal()

p_comparison

# Step 14 - calculate the number of days in each month
# This allows us to compare average daily complaints across months.

monthly_comparison <- monthly_comparison |>
  mutate(
    days_in_month = as.integer(
      as.Date(format(month + 32, "%Y-%m-01")) - month
    )
  )

# Step 15 - calculate average daily complaints by borough
# Adjust monthly counts for differences in the number of days.

monthly_comparison <- monthly_comparison |>
  mutate(avg_daily = complaints / days_in_month)

# Step 16 - visualize average daily complaints across three years

p_daily_comparison <- ggplot(
  monthly_comparison,
  aes(
    x = month_num,
    y = avg_daily,
    colour = factor(year),
    group = year
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ boro_nm, scales = "free_y") +
  scale_x_continuous(
    breaks = 1:6,
    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun")
  ) +
  labs(
    title = "Average Daily NYPD Complaints: Jan-Jun Comparison",
    subtitle = "2024, 2025 and 2026 | Based on occurrence dates",
    x = "Month",
    y = "Average complaints per day",
    colour = "Year"
  ) +
  theme_minimal()

p_daily_comparison

# Step 17 - save average daily complaint comparison chart

ggsave(
  filename = "Figures/Nov22_ProgressCheck/Temporal_Patterns/Average_Daily_Complaints_Jan_Jun.png",
  plot = p_daily_comparison,
  width = 12,
  height = 7,
  dpi = 300
)

### Additional Findings - Research Question 1

# Monthly complaint totals appear lower in February
# across the five boroughs.

# However, the February decline becomes less consistent
# after adjusting for the number of days in each month
# and calculating average daily complaints.

# Average daily complaints generally increase during spring,
# but the patterns vary across boroughs and years.

# The results provide some support for the seasonality hypothesis,
# but the patterns are not consistent enough to confirm it.

# The Jan-Jun comparison covers three years and doesn't
# establish seasonal patterns across the full calendar year.


### RESEARCH QUESTION 2 - Time-of-Day Complaint Patterns by Borough
# How do complaint patterns vary by time of day across
# NYC's five boroughs?

# Hypothesis - complaints are more frequent during afternoon
# and evening hours, but patterns may differ across boroughs.

# Analysis - complaint counts by hour and borough
# Visualization - hourly complaint trends (ggplot2 + Plotly)

# Step 18 - count complaints by hour and borough
# Use occurrence hour to identify when complaints are concentrated.

hourly_borough <- nypd_borough |>
  count(boro_nm, hour, name = "complaints")

# Step 19 - visualize hourly complaint patterns by borough

p_hourly <- ggplot(
  hourly_borough,
  aes(
    x = hour,
    y = complaints,
    colour = boro_nm,
    group = boro_nm,
    text = paste0(
      "Borough: ", boro_nm,
      "<br>Hour: ", sprintf("%02d:00", hour),
      "<br>Complaints: ", format(complaints, big.mark = ",")
    )
  )
) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +
  labs(
    title = "NYPD Complaints by Hour and Borough",
    subtitle = "Occurrence dates: January 2024 - June 2026",
    x = "Hour of day (24-hour clock)",
    y = "Number of complaints",
    colour = "Borough"
  ) +
  theme_minimal()

p_hourly

### Preliminary Findings - Research Question 2

# Complaint counts are generally lowest in the early morning
# and increase during afternoon and evening hours.

# The patterns are similar across the five boroughs,
# but the hours with the highest number of complaints may differ.

# There is also a noticeable increase in complaints at midnight.
# Of the 60,335 complaints recorded between 00:00 and 00:59,
# 15,333 (25.4%) were recorded at exactly 00:00.

# Some occurrence times may be approximate, but this cannot
# be confirmed from the data. For this analysis, all records
# were retained.

# Step 20 - save hourly complaint chart

ggsave(
  filename = "Figures/Nov22_ProgressCheck/Temporal_Patterns/Hourly_Borough_Complaints.png",
  plot = p_hourly,
  width = 12,
  height = 6,
  dpi = 300
)

# Step 21 - convert hourly complaint chart to interactive Plotly

p_hourly_interactive <- ggplotly(p_hourly, tooltip = "text")

p_hourly_interactive

# Step 22 - save interactive hourly complaint chart

htmlwidgets::saveWidget(
  p_hourly_interactive,
  file = "Figures/Nov22_ProgressCheck/Temporal_Patterns/Hourly_Borough_Complaints.html",
  selfcontained = TRUE
)
