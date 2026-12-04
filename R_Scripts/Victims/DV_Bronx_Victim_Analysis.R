# Data Visualization - Bronx Victim Analysis
# NYPD Complaint Data: 2024-2025

# Hypothesis question -
# In the Bronx, do felony assault complaints involving victims
# aged 65+ have a higher proportion of daytime occurrences
# (08:00-19:59) than those involving victims aged 25-44,
# in both 2024 and 2025?

# Date filter -
# Use occurrence dates rather than report dates.

# Data loading -
# Load the data only if it is not already in memory
if (!exists("nypd")) source("R_Scripts/DV_Data_Loading.R")

### LIBRARIES

library(dplyr)
library(ggplot2)
library(plotly)

# Step 1 - filter Bronx felony assault complaints for 2024-2025
# Use occurrence dates and keep the two victim age groups
# selected for hypothesis.

# Age group selection -
# Ages 25-44 were selected because they represent the largest
# victim age group and provide a reference for comparison.
# Ages 65+ were selected because the initial analysis showed
# a higher percentage of daytime complaints for this group.

# Other age groups were also examined but are not included
# in the main comparison to keep the hypothesis focused.
# Victims under 18 also had a high daytime percentage (65%).

# Step 1 - explore daytime complaints across all victim age groups

victim_age_eda <- nypd |>
  filter(
    boro_nm == "BRONX",
    occurred_on >= as.Date("2024-01-01"),
    occurred_on < as.Date("2026-01-01"),
    ofns_desc == "FELONY ASSAULT",
    vic_age_group %in% c("<18", "18-24", "25-44", "45-64", "65+")
  ) |>
  group_by(vic_age_group) |>
  summarise(
    total = n(),
    daytime = sum(hour >= 8 & hour < 20),
    pct_daytime = round(daytime / total * 100, 1),
    .groups = "drop"
  )

victim_age_eda

# Step 2 - filter data for the two selected age groups (25-44 and 65+)
# These groups will be used to test our hypothesis.

bronx_victims <- nypd |>
  filter(
    boro_nm == "BRONX",
    occurred_on >= as.Date("2024-01-01"),
    occurred_on < as.Date("2026-01-01"),
    ofns_desc == "FELONY ASSAULT",
    vic_age_group %in% c("25-44", "65+")
  )

# Step 3 - calculate daytime complaint percentages by year and age group
# For this analysis, daytime is defined as 08:00-19:59
# and nighttime as 20:00-07:59 (12 hours each).
# Calculate the percentage of daytime complaints within
# each age group for 2024 and 2025.

victim_daytime <- bronx_victims |>
  mutate(
    year = as.integer(format(occurred_on, "%Y")),
    time_period = if_else(hour >= 8 & hour < 20,
                          "Daytime", "Nighttime")
  ) |>
  group_by(year, vic_age_group) |>
  summarise(
    total = n(),
    daytime = sum(time_period == "Daytime"),
    pct_daytime = round(daytime / total * 100, 1),
    .groups = "drop"
  )

victim_daytime

# Step 4 - check if the results change with a different daytime period
# Use 06:00-17:59 instead of 08:00-19:59 to see whether
# the difference between the two age groups remains consistent.

victim_daytime_check <- bronx_victims |>
  mutate(
    year = as.integer(format(occurred_on, "%Y")),
    daytime_alt = hour >= 6 & hour < 18
  ) |>
  group_by(year, vic_age_group) |>
  summarise(
    total = n(),
    daytime = sum(daytime_alt),
    pct_daytime = round(daytime / total * 100, 1),
    .groups = "drop"
  )

victim_daytime_check

# The 65+ group has a higher daytime percentage under both
# definitions in 2024 and 2025. Since the results are consistent,
# the original period (08:00-19:59) will be used for the analysis.

# Step 5 - visualize daytime complaint percentages by age group

p_victim_daytime <- ggplot(
  victim_daytime,
  aes(
    x = factor(year),
    y = pct_daytime,
    fill = vic_age_group
  )
) +
  geom_col(position = position_dodge(width = 0.8), width = 0.65) +
  geom_text(
    aes(label = paste0(pct_daytime, "%")),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c("25-44" = "#A6A6A6", "65+" = "#E8792F"),
    labels = c("25-44" = "Ages 25-44", "65+" = "Ages 65+")
  ) +
  scale_y_continuous(limits = c(0, 80)) +
  labs(
    title = "A Higher Share of Complaints Involving Victims 65+ Occur During Daytime",
    subtitle = "Bronx, 2024-2025 | Daytime: 08:00-19:59",
    x = "Year",
    y = "Percentage of complaints occurring during daytime",
    fill = "Victim age group",
    caption = "Source: NYPD Complaint Data | Based on occurrence dates and valid victim ages"
  ) +
  theme_minimal()

p_victim_daytime

# Step 6 - compare daytime patterns across offense categories

offense_daytime <- nypd |>
  filter(
    boro_nm == "BRONX",
    occurred_on >= as.Date("2024-01-01"),
    occurred_on < as.Date("2026-07-01"),
    vic_age_group %in% c("25-44", "65+"),
    ofns_desc %in% c(
      "FELONY ASSAULT",
      "HARRASSMENT 2",
      "PETIT LARCENY",
      "GRAND LARCENY",
      "CRIMINAL MISCHIEF & RELATED OF"
    )
  ) |>
  mutate(
    year = as.integer(format(occurred_on, "%Y")),
    daytime = hour >= 8 & hour < 20
  ) |>
  group_by(ofns_desc, year, vic_age_group) |>
  summarise(
    total = n(),
    daytime = sum(daytime),
    pct_daytime = round(100 * daytime / total, 1),
    .groups = "drop"
  )

print(offense_daytime, n = Inf)

# calculate the daytime percentage-point gap between age groups

offense_gaps <- offense_daytime |>
  select(ofns_desc, year, vic_age_group, pct_daytime) |>
  tidyr::pivot_wider(
    names_from = vic_age_group,
    values_from = pct_daytime
  ) |>
  mutate(
    gap_pp = round(`65+` - `25-44`, 1)
  ) |>
  arrange(year, desc(gap_pp))

print(offense_gaps, n = Inf)

# Step 7 - prepare offense labels for the comparison chart

offense_plot <- offense_gaps |>
  mutate(
    offense = case_when(
      ofns_desc == "FELONY ASSAULT" ~ "Felony Assault",
      ofns_desc == "GRAND LARCENY" ~ "Grand Larceny",
      ofns_desc == "PETIT LARCENY" ~ "Petit Larceny",
      ofns_desc == "HARRASSMENT 2" ~ "Harassment",
      TRUE ~ "Criminal Mischief"
    ),
    year_label = if_else(
      year == 2026,
      "2026 (Jan-Jun)",
      as.character(year)
    )
  )

print(offense_plot, n = Inf)

# Step 8 - highlight felony assault in the comparison chart

offense_plot <- offense_plot |>
  mutate(
    highlight = if_else(
      offense == "Felony Assault",
      "Felony Assault",
      "Other offenses"
    )
  )

table(offense_plot$highlight)

# Step 9 - compare daytime gaps across offenses and years

p_offense_gaps <- ggplot(
  offense_plot,
  aes(
    x = gap_pp,
    y = reorder(offense, gap_pp),
    fill = highlight
  )
) +
  geom_col(width = 0.65) +
  facet_wrap(~ year_label, nrow = 1) +
  scale_fill_manual(
    values = c(
      "Felony Assault" = "#E8792F",
      "Other offenses" = "#A6A6A6"
    ),
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(0, 25),
    breaks = seq(0, 25, 5)
  ) +
  geom_text(
    aes(label = paste0(gap_pp, " pp")),
    hjust = -0.1,
    size = 3.2
  ) +
  labs(
    title = "Daytime Age Gaps Vary Across Offense Categories",
    subtitle = "Bronx, 2024–June 2026 | Victims aged 65+ versus 25–44",
    x = "Difference in daytime share (percentage points)",
    y = NULL,
    caption = "Daytime: 08:00–19:59 | Source: NYPD Complaint Data"
  ) +
  theme_minimal(base_size = 12)

p_offense_gaps

# Step 10 - compare daytime gaps using a heatmap

p_offense_heatmap <- ggplot(
  offense_plot,
  aes(x = year_label,y = offense,fill = gap_pp)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = paste0(gap_pp, " pp")),
    size = 4) +
  scale_fill_gradient(
    low = "#F5E9DF",
    high = "#C65B16",
    name = "Percentage-\npoint\ngap"
  ) +
  labs(
    title = "Daytime Age Gaps Differ Across Offense Categories",
    subtitle = "Bronx, 2024–June 2026 | Victims aged 65+ versus 25–44",
    x = NULL,
    y = NULL,
    caption = "Daytime: 08:00–19:59 | Source: NYPD Complaint Data"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid = element_blank(),
    legend.title = element_text(size = 10)
  )

p_offense_heatmap


ggsave(
  "Figures/Nov29_ProgressCheck/bronx_daytime_gap_heatmap.png",
  plot = p_offense_heatmap,
  width = 9,
  height = 5.5,
  dpi = 300
)

# Step 11 - convert the heatmap to Plotly

p_offense_interactive <- ggplotly(
  p_offense_heatmap +
    labs(title = NULL, subtitle = NULL, caption = NULL),
  tooltip = c("offense", "year_label", "gap_pp")
) |>
  layout(
    title = list(
      text = paste0(
        "Daytime Age Gaps Differ Across Offense Categories",
        "<br><span style='font-size:13px'>Bronx, 2024–June 2026 | Victims aged 65+ versus 25–44</span>"
      ),
      x = 0.05,
      xanchor = "left",
      font = list(size = 18)
    ),
    margin = list(t = 65)
  ) |>
  config(displaylogo = FALSE)

p_offense_interactive

# Step 12 - save the Plotly heatmap

htmlwidgets::saveWidget(
  p_offense_interactive,
  "Figures/Nov29_ProgressCheck/bronx_daytime_gap_interactive.html",
  selfcontained = TRUE
)

# Step 13 - prepare data for the interactive comparison

offense_details <- offense_daytime |>
  mutate(
    offense = case_when(
      ofns_desc == "FELONY ASSAULT" ~ "Felony Assault",
      ofns_desc == "GRAND LARCENY" ~ "Grand Larceny",
      ofns_desc == "PETIT LARCENY" ~ "Petit Larceny",
      ofns_desc == "HARRASSMENT 2" ~ "Harassment",
      TRUE ~ "Criminal Mischief"
    ),
    year_label = if_else(
      year == 2026,
      "2026 (Jan-Jun)",
      as.character(year)
    )
  )

print(offense_details, n = 6)

# Step 15 - save summary data for the interactive dashboard

saveRDS(
  offense_plot,
  "Dashboard/data/bronx_offense_gaps.rds"
)

saveRDS(
  offense_details,
  "Dashboard/data/bronx_offense_details.rds"
)

# Step 16 - check missing victim ages across selected offenses

victim_age_quality <- nypd |>
  filter(
    boro_nm == "BRONX",
    occurred_on >= as.Date("2024-01-01"),
    occurred_on < as.Date("2026-07-01"),
    ofns_desc %in% unique(offense_daytime$ofns_desc)
  ) |>
  group_by(ofns_desc) |>
  summarise(
    total = n(),
    missing_age = sum(
      is.na(vic_age_group) |
        !vic_age_group %in% c("<18", "18-24", "25-44", "45-64", "65+")
    ),
    missing_pct = round(100 * missing_age / total, 1),
    .groups = "drop"
  )

print(victim_age_quality, n = Inf)