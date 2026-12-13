### Data Visualization - Bronx Victim Analysis
### NYPD Complaint Data

# Initial analysis - victim age and daytime offense patterns
# based on occurrence dates.

# Further exploratory analysis - victim age, offense categories
# and hourly patterns in the Bronx.

# The further analysis uses reporting dates (January 2024 - June 2026)
# in line with the group's methodology. Hourly patterns are based
# on recorded occurrence times.

# The victim age analysis includes only complaints with
# valid victim age groups and victim sex coded as M or F.

### Data loading

# Run this script from the project root.
# Place nypd_2020_2026.rds in the Data folder.
# Run DV_Data_Loading.R before running this script.
# In GitHub, the data-loading script is in R_Scripts.

# AI assistance: ChatGPT was used to help develop and
# explain parts of the R code, charts, and comments.
# The analysis uses methods discussed in class.
# The code and results were reviewed and checked in RStudio.

### LIBRARIES

library(dplyr)
library(ggplot2)
library(plotly)

### OUTPUT FOLDER

# Generated outputs are saved separately in Figures/Final_Project
# to avoid overwriting submitted figures and dashboard data.

dir.create(
  "Figures/Final_Project",
  recursive = TRUE,
  showWarnings = FALSE
)

#### SECTION I - INITIAL INVESTIGATION

# Previous exploratory analysis focused on suspect age patterns
# across Felony Assault and Assault 3 & Related Offenses.
# These offenses were selected due to their high complaint
# volumes, similar suspect age data availability and
# differences in the seriousness of the offenses.

# The focus subsequently shifted to victim age patterns
# due to better data availability, followed by an
# exploration of daytime complaint patterns.

# Initial hypothesis - compare daytime felony assault complaints
# involving victims aged 65+ and 25-44 in 2024 and 2025.

# Age group selection - ages 25-44 represent the largest victim
# age group within felony assault complaints and serve as a reference.
# Ages 65+ were selected due to their higher proportion of daytime
# felony assault complaints observed during the initial EDA.
# Victims under 18 also showed a high daytime proportion (65%)
# within this offense category.

# This analysis uses occurrence dates. The extended comparison
# covers January 2024 - June 2026, with results presented separately
# for 2024, 2025 and January-June 2026.

# Step 1 - explore daytime complaints across all five valid age groups

victim_age_eda <- nypd |>
  filter(
    boro_nm == "BRONX",
    occurred_on >= as.Date("2024-01-01"),
    occurred_on < as.Date("2026-01-01"),
    ofns_desc == "FELONY ASSAULT",
    vic_sex %in% c("M", "F"),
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

# Step 1.1 - visualize daytime complaint percentages by victim age group

victim_age_eda_plot <- ggplot(victim_age_eda, aes(x = vic_age_group, y = pct_daytime)) +
  geom_col() + geom_text(
    aes(label = paste0(pct_daytime, "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  labs(
    title = "Daytime felony assault complaints by victim age group",
    subtitle = "08:00–19:59 | Bronx | 2024–2025",
    x = "Victim age group",
    y = "Daytime share of complaints (%)",
    caption = "Percentages are calculated separately for each victim age group."
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 0, color = "grey35")
  )

victim_age_eda_plot

# Step 1.2 - export daytime complaint percentages by victim age group

ggsave(
  filename = "Figures/Final_Project/DV_Bronx_EDA_Daytime_Felony_Assault.png",
  plot = victim_age_eda_plot,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)

# Step 2 - filter data for the two selected age groups (25-44 and 65+)

felony_assault_2agegrps <- nypd |>
  filter(
    boro_nm == "BRONX",
    occurred_on >= as.Date("2024-01-01"),
    occurred_on < as.Date("2026-01-01"),
    ofns_desc == "FELONY ASSAULT",
    vic_sex %in% c("M", "F"),
    vic_age_group %in% c("25-44", "65+")
  )

# Step 3 - calculate daytime felony assault percentages by year
# and age group (2024 and 2025). Daytime is defined as 08:00-19:59 
# and nighttime as 20:00-07:59 (12 hours each).

felony_assault_2agegrps_day <- felony_assault_2agegrps |>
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

felony_assault_2agegrps_day

# Step 4 - check if the results change using a different daytime
# period (06:00-17:59 instead of 08:00-19:59) and whether
# the difference between the two age groups remains consistent.

felony_assault_2agegrps_day_check <- felony_assault_2agegrps |>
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

felony_assault_2agegrps_day_check

# Step 4.1 - combine results for both daytime definitions

daytime_comparison <- bind_rows(
  felony_assault_2agegrps_day |>
    mutate(time_window = "08:00-19:59"),
  
  felony_assault_2agegrps_day_check |>
    mutate(time_window = "06:00-17:59")
)

daytime_comparison

# Step 4.2 - visualize daytime complaint percentages by year,
# victim age group and daytime definition

daytime_comparison_plot <- ggplot(daytime_comparison, aes(
  x = factor(year),
  y = pct_daytime,
  fill = vic_age_group
)) +
  geom_col(position = position_dodge(width = 0.9)) +
  geom_text(
    aes(label = paste0(pct_daytime, "%")),
    position = position_dodge(width = 0.9),
    vjust = -0.5,
    size = 3.5
  ) +
  facet_wrap(~ factor(
    time_window,
    levels = c("08:00-19:59", "06:00-17:59")
  )) +
  scale_fill_manual(
    values = c(
      "25-44" = "#2E75B6",
      "65+" = "#E8792F"
    )
  ) +
  labs(
    title = "Daytime felony assault complaints by year and victim age",
    subtitle = "Bronx | 2024–2025",
    x = "Year",
    y = "Daytime share of complaints (%)",
    fill = "Victim age group",
    caption = "Percentages are calculated separately for each victim age group."
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 0, color = "grey35")
  )

daytime_comparison_plot

# Step 4.3 - export the daytime definition comparison

ggsave(
  filename = "Figures/Final_Project/DV_Bronx_EDA_Daytime_Comparison.png",
  plot = daytime_comparison_plot,
  width = 9,
  height = 5,
  dpi = 300,
  bg = "white"
)

# Since the pattern remains consistent, retain the original daytime
# window (08:00-19:59) for the comparison across the 5 selected offenses.

# Step 5 - compare daytime patterns across offense categories
# The five most frequent offenses among victims aged 65+ in
# 2024-2025 were selected to check whether the daytime pattern
# observed for felony assault also applies to other offenses.

offense5_day <- nypd |>
  filter(
    boro_nm == "BRONX",
    occurred_on >= as.Date("2024-01-01"),
    occurred_on < as.Date("2026-07-01"),
    vic_sex %in% c("M", "F"),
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

print(offense5_day, n = Inf)

# Step 5.1 - calculate the daytime percentage-point gap between age groups

offense5_day_gaps <- offense5_day |>
  select(ofns_desc, year, vic_age_group, pct_daytime) |>
  tidyr::pivot_wider(
    names_from = vic_age_group,
    values_from = pct_daytime
  ) |>
  mutate(
    gap_pp = round(`65+` - `25-44`, 1)
  ) |>
  arrange(year, desc(gap_pp))

print(offense5_day_gaps, n = Inf, width = Inf)

# Step 5.2 - visualize daytime percentage-point gaps
# (08:00-19:59) between victims aged 65+ and 25-44
# across the 5 selected offenses for 2024, 2025
# and January-June 2026 using occurrence dates

# Step 5.3 - create occurrence period labels
# to set apart full years from the partial year 2026

offense5_day_gaps_plot <- offense5_day_gaps |>
  mutate(
    period = factor(
      year,
      levels = c(2024, 2025, 2026),
      labels = c("2024", "2025", "Jan-Jun 2026")
    )
  )

# Step 5.4 - create a heatmap to compare daytime percentage-point
# gaps between victims aged 65+ and 25-44 across the 5 selected
# offenses for 2024, 2025 and January-June 2026,
# based on occurrence dates

offense5_day_heatmap <- ggplot(
  offense5_day_gaps_plot,
  aes(x = period, y = ofns_desc, fill = gap_pp)
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = sprintf("%+.1f", gap_pp)),
    size = 3.5,
    color = "grey35"
  ) +
  scale_fill_gradient(
    low = "white",
    high = "#E8792F",
    limits = c(0, NA),
    name = "Gap (pp)",
    guide = guide_colorbar(frame.colour = "grey50")
  ) +
  scale_y_discrete(
    limits = c(
      "HARRASSMENT 2",
      "PETIT LARCENY",
      "CRIMINAL MISCHIEF & RELATED OF",
      "FELONY ASSAULT",
      "GRAND LARCENY"
    ),
    labels = c(
      "Harassment 2",
      "Petit Larceny",
      "Criminal Mischief",
      "Felony Assault",
      "Grand Larceny"
    )
  ) +
  labs(
    title = "Daytime complaint patterns across five selected offenses",
    subtitle = "Victims aged 65+ vs. 25-44 | 08:00-19:59 | Bronx",
    x = "Occurrence period",
    y = NULL
  ) +
  theme(
    panel.grid = element_blank(),
    plot.title.position = "plot"
  )

offense5_day_heatmap

# Step 5.5 - export the daytime gap heatmap

ggsave(
  filename = "Figures/Final_Project/DV_Bronx_EDA_Daytime_Gaps.png",
  plot = offense5_day_heatmap,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)

# Step 6 - check victim age data availability and
# inclusion criteria across the 5 selected offenses

offense5_age_quality <- nypd |>
  filter(
    boro_nm == "BRONX",
    occurred_on >= as.Date("2024-01-01"),
    occurred_on < as.Date("2026-07-01"),
    ofns_desc %in% unique(offense5_day$ofns_desc)
  ) |>
  mutate(
    validage_flag = vic_age_group %in%
      c("<18", "18-24", "25-44", "45-64", "65+"),
    validsex_flag = vic_sex %in% c("M", "F")
  ) |>
  group_by(ofns_desc) |>
  summarise(
    total = n(),
    missing_age = sum(!validage_flag),
    missing_pct = round(100 * missing_age / total, 1),
    excluded_sex = sum(validage_flag & !validsex_flag),
    eligible_count = sum(validage_flag & validsex_flag),
    eligible_pct = round(100 * eligible_count / total, 1),
    .groups = "drop"
  )

print(offense5_age_quality, n = Inf, width = Inf)

# Findings:
# Victims aged 65+ show a higher proportion of daytime
# (08:00-19:59) felony assault complaints than victims aged
# 25-44 in both 2024 and 2025. This pattern remains consistent
# when using a different daytime window (06:00-17:59).

# The comparison across the 5 selected offenses shows that
# felony assault does not have the largest daytime gap.
# Grand Larceny shows a larger gap in 2024, 2025 and January-June 2026.

# Based on these findings, we decided to explore complaint
# patterns across all 5 valid victim age groups and all
# offense categories.


#### SECTION II - FURTHER EXPLORATORY ANALYSIS

# Reporting period: January 2024 - June 2026.
# The Bronx was selected based on earlier borough-level comparisons
# of complaints per 1,000 residents.
# This measure reflects recorded complaints, not the likelihood 
# of people in each age group becoming victims of crime

# Step 7 - select Bronx complaints based on report date

bronx_eda <- nypd |>
  filter(
    boro_nm == "BRONX",
    reported_on >= as.Date("2024-01-01"),
    reported_on < as.Date("2026-07-01")
  )

nrow(bronx_eda)

# Step 8 - examine victim age distribution and missing age data

bronx_age_distr <- bronx_eda |>
  count(vic_age_group, name = "agegrp_count") |>
  mutate(
    agegrp_pct = round(100 * agegrp_count / sum(agegrp_count), 2)
  ) |>
  arrange(desc(agegrp_count))

print(bronx_age_distr)

# Step 8.1 - examine victim age data availability
# and the impact of the victim gender inclusion criterion

bronx_victim_quality <- bronx_eda |>
  mutate(
    validage_flag = vic_age_group %in%
      c("<18", "18-24", "25-44", "45-64", "65+"),
    validsex_flag = vic_sex %in% c("M", "F")
  ) |>
  summarise(
    total = n(),
    validage_count = sum(validage_flag),
    validage_pct = round(100 * validage_count / total, 1),
    excluded_sex = sum(validage_flag & !validsex_flag),
    eligible_count = sum(validage_flag & validsex_flag),
    eligible_pct = round(100 * eligible_count / total, 1)
  )

print(bronx_victim_quality)

# Findings:
# Of the 319,193 Bronx complaints reported between January 2024
# and June 2026, 71.3% have valid victim age data.

# Of these, 2,134 complaints have victim gender codes other
# than M or F and are excluded from the victim age analysis.

# A total of 225,353 complaints (70.6%) meet both
# inclusion criteria.

# The next step is to examine victim data availability by
# offense type before selecting offenses for further analysis.

#### SECTION III - OFFENSE COMPOSITION AND SELECTION

# Step 9 - check complaint volumes and availability
# of valid victim age and gender data by offense

bronx_offense_quality <- bronx_eda |>
  group_by(ofns_desc) |>
  summarise(
    offense_count = n(),
    validage_count = sum(
      vic_age_group %in% c("<18", "18-24", "25-44", "45-64", "65+")
    ),
    validage_pct = round(100 * validage_count / offense_count, 1),
    eligible_count = sum(
      vic_age_group %in% c("<18", "18-24", "25-44", "45-64", "65+") &
        vic_sex %in% c("M", "F")
    ),
    eligible_pct = round(100 * eligible_count / offense_count, 1),
    .groups = "drop"
  ) |>
  arrange(desc(offense_count))

head(bronx_offense_quality, 15)

# Step 10 - calculate offense counts and percentages by victim age group

bronx_age_alloffenses <- bronx_eda |>
  filter(
    vic_sex %in% c("M", "F"),
    vic_age_group %in% c("<18", "18-24", "25-44", "45-64", "65+")
  ) |>
  count(vic_age_group, ofns_desc, name = "selectagegrp_offense_count") |>
  group_by(vic_age_group) |>
  mutate(
    selectagegrp_offense_pct = round(100 * selectagegrp_offense_count /
                                       sum(selectagegrp_offense_count), 1)
  ) |>
  ungroup()

# Display the five most frequent offenses for each age group

bronx_age_alloffenses |>
  group_by(vic_age_group) |>
  slice_max(selectagegrp_offense_count, n = 5, with_ties = FALSE) |>
  as.data.frame()

# Step 11 - compare offense percentages for each victim age group
# against the remaining four age groups combined

bronx_age_alloffenses_gaps <- bronx_age_alloffenses |>
  select(vic_age_group, ofns_desc, selectagegrp_offense_count) |>
  group_by(vic_age_group) |>
  mutate(selectagegrp_alloffenses_count = sum(selectagegrp_offense_count)) |>
  group_by(ofns_desc) |>
  mutate(allgrp_offense_count = sum(selectagegrp_offense_count)) |>
  ungroup() |>
  mutate(
    allgrp_alloffenses_count = sum(selectagegrp_offense_count),
    selectagegrp_offense_pct = 100 * selectagegrp_offense_count / selectagegrp_alloffenses_count,
    othergrp_offense_pct = 100 * (allgrp_offense_count - selectagegrp_offense_count) /
      (allgrp_alloffenses_count - selectagegrp_alloffenses_count),
    offense_gap_pp = round(selectagegrp_offense_pct - othergrp_offense_pct, 1)
  )

bronx_age_alloffenses_gaps |>
  select(vic_age_group, ofns_desc, selectagegrp_offense_count,
         selectagegrp_offense_pct, 	othergrp_offense_pct, 	offense_gap_pp) |>
  arrange(desc(offense_gap_pp)) |>
  head(15) |>
  as.data.frame()

# Offense selection - eight offenses were selected based on complaint 
# volumes, differences in offense percentages across victim age groups
# and availability of valid victim age data.

# Selection rationale:
# Harassment 2 - high complaint volume and good age data availability.
# Assault 3, Felony Assault and Robbery - higher representation
# among younger victims.
# Grand Larceny and Petit Larceny - higher representation
# among older victims.
# Rape and Sex Crimes - higher representation among victims under 18.

# The selection was exploratory, without a formal numerical threshold.
# All eight offenses will be retained for the hourly analysis.

# Step 12 - check victim age and gender data availability
# and missing occurrence hours for the 8 selected offenses

offense8_data_quality <- bronx_eda |>
  filter(
    ofns_desc %in% c(
      "SEX CRIMES",
      "RAPE",
      "ASSAULT 3 & RELATED OFFENSES",
      "FELONY ASSAULT",
      "ROBBERY",
      "GRAND LARCENY",
      "PETIT LARCENY",
      "HARRASSMENT 2"
    )
  ) |>
  mutate(
    validage_flag = vic_age_group %in%
      c("<18", "18-24", "25-44", "45-64", "65+"),
    validsex_flag = vic_sex %in% c("M", "F")
  ) |>
  group_by(ofns_desc) |>
  summarise(
    offense_count = n(),
    missing_age_pct = round(100 * sum(!validage_flag) / offense_count, 1),
    excluded_sex = sum(validage_flag & !validsex_flag),
    eligible_count = sum(validage_flag & validsex_flag),
    eligible_pct = round(100 * eligible_count / offense_count, 1),
    missing_hour_count = sum(validage_flag & validsex_flag & is.na(hour)),
    .groups = "drop"
  ) |>
  arrange(desc(offense_count))

print(offense8_data_quality, n = Inf, width = Inf)

# Findings:
# The availability of valid victim age and gender data varies
# across the 8 selected offenses.

# Petit Larceny and Sex Crimes have the lowest percentages
# of complaints with both valid victim age data and gender
# coded as M or F (65.0% and 72.8%, respectively).

# A total of 1,362 complaints with valid victim ages have
# gender codes other than M or F and are excluded.

# The remaining 169,665 eligible complaints have no missing
# occurrence hours.

# All 8 selected offenses are retained for the hourly analysis,
# taking into account differences in victim data availability.


#### SECTION IV - HOURLY COMPLAINT PATTERNS: DISTRIBUTIONS AND BENCHMARKS

# Benchmark - hourly complaint percentage for the remaining
# 4 valid age groups combined, calculated separately for each offense.

# Percentage-point gap (pp) - selected age group percentage
# minus the benchmark percentage.

# Step 13 - calculate hourly complaint counts and percentages
# by victim age group for the 8 selected offenses

offense8_hourly <- bronx_eda |>
  filter(
    ofns_desc %in% offense8_data_quality$ofns_desc,
    vic_sex %in% c("M", "F"),
    vic_age_group %in% c("<18", "18-24", "25-44", "45-64", "65+"),
    hour %in% 0:23
  ) |>
  count(ofns_desc, vic_age_group, hour, name = "selectagegrp_hour_count") |>
  tidyr::complete(
    ofns_desc,
    vic_age_group,
    hour = 0:23,
    fill = list(selectagegrp_hour_count = 0)
  ) |>
  group_by(ofns_desc, vic_age_group) |>
  mutate(
    selectagegrp_allhours_count = sum(selectagegrp_hour_count),
    selectagegrp_hour_pct = 100 * selectagegrp_hour_count /
      selectagegrp_allhours_count
  ) |>
  ungroup()

nrow(offense8_hourly)
head(offense8_hourly, 8)

# Step 14 - verify that each offense and age group has 24 hours
# and that the hourly percentages add up to 100%

offense8_hourly_check <- offense8_hourly |>
  group_by(ofns_desc, vic_age_group) |>
  summarise(
    hours_count = n(),
    selectagegrp_sum_hour_pct = sum(selectagegrp_hour_pct),
    .groups = "drop"
  )

nrow(offense8_hourly_check)
summary(offense8_hourly_check)

# Step 15 - compare hourly complaint percentages for each victim
# age group against the remaining four age groups combined

offense8_hourly_gaps <- offense8_hourly |>
  group_by(ofns_desc, hour) |>
  mutate(
    allgrp_hour_count = sum(selectagegrp_hour_count),
    allgrp_allhours_count = sum(selectagegrp_allhours_count)
  ) |>
  ungroup() |>
  mutate(
    othergrp_hour_count = allgrp_hour_count - selectagegrp_hour_count,
    othergrp_allhours_count = allgrp_allhours_count - selectagegrp_allhours_count,
    othergrp_hour_pct = 100 * othergrp_hour_count / othergrp_allhours_count,
    hour_gap_pp = round(selectagegrp_hour_pct - othergrp_hour_pct, 1)
  )

offense8_hourly_gaps |>
  select(ofns_desc, vic_age_group, hour,
         selectagegrp_hour_pct, othergrp_hour_pct, hour_gap_pp) |>
  head(24) |>
  as.data.frame()

# Step 16 - verify that benchmark hourly percentages add up to 100%
# and that the sum of hourly percentage-point gaps equals zero

offense8_benchmark_check <- offense8_hourly_gaps |>
  group_by(ofns_desc, vic_age_group) |>
  summarise(
    hours_count = n(),
    othergrp_sum_hour_pct = sum(othergrp_hour_pct),
    sum_hour_gap_pp = sum(selectagegrp_hour_pct - othergrp_hour_pct),
    .groups = "drop"
  )

summary(offense8_benchmark_check)

# Step 17 - examine the 15 largest positive hourly percentage-point
# gaps by offense and victim age group

offense8_hourly_gaps |>
  select(
    ofns_desc, vic_age_group, hour,
    selectagegrp_hour_count,
    selectagegrp_allhours_count,
    selectagegrp_hour_pct,
    othergrp_hour_pct,
    hour_gap_pp
  ) |>
  arrange(desc(hour_gap_pp)) |>
  head(15) |>
  as.data.frame()

# Findings:
# Some of the largest hourly gaps for Rape and Sex Crimes among
# victims aged 65+ are based on small complaint numbers, which
# can lead to large percentage-point gaps. Therefore, these patterns
# will not be the main focus of this analysis. However, the complaints
# will be retained in the dataset.

# Positive hourly percentage-point gaps were observed among
# victims under 18 between 14:00 and 17:59, particularly for
# Robbery, Assault 3, Grand Larceny and Harassment 2.

# Step 17.1 - prepare hourly complaint patterns
# for victims under 18 across the 8 selected offenses

offense8_hourly_under18 <- offense8_hourly_gaps |>
  filter(vic_age_group == "<18")

# Step 17.2 - visualize hourly complaint patterns
# for victims under 18 and the benchmark by offense

offense8_hourly_under18_plot <- ggplot(
  offense8_hourly_under18, aes(x = hour)
) +
  geom_line(
    aes(y = selectagegrp_hour_pct, color = "Under 18"),
    linewidth = 1
  ) +
  geom_line(
    aes(y = othergrp_hour_pct, color = "Benchmark"),
    linewidth = 0.9
  ) +
  facet_wrap(~ ofns_desc, ncol = 2) +
  scale_color_manual(
    values = c(
      "Under 18" = "#E8792F",
      "Benchmark" = "grey45"
    ),
    breaks = c("Under 18", "Benchmark"),
    name = NULL
  ) +
  scale_x_continuous(breaks = seq(0, 23, by = 4)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    title = "Hourly complaint patterns for victims under 18",
    subtitle = "Under 18 vs. remaining four age groups combined | Bronx",
    x = "Hour of occurrence",
    y = "Share of complaints (%)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title.position = "plot"
  )

offense8_hourly_under18_plot

# Step 17.3 - export the hourly complaint profiles

ggsave(
  filename = "Figures/Final_Project/DV_Bronx_EDA_Hourly_Under18.png",
  plot = offense8_hourly_under18_plot,
  width = 10,
  height = 8,
  dpi = 300,
  bg = "white"
)

#### SECTION V - COMPARE ALTERNATIVE TIME WINDOWS ACROSS AGE GROUPS

# Compare all 24 4-hour time windows to assess whether other windows
# show similar or larger gaps than the afternoon window (14:00-17:59).
# All time windows are of equal length, overlap and may cross midnight.

# EDA question 1 - Do other age groups show comparable
# percentage-point gaps during other 4-hour time windows?

# Step 18 - generate all possible 4-hour time windows

offense8_4hrwindows <- offense8_hourly_gaps |>
  tidyr::crossing(window_start = 0:23) |>
  filter(((hour - window_start) %% 24) < 4)

nrow(offense8_4hrwindows)

# Step 18.1 - calculate complaint counts, percentages and
# percentage-point gaps for all 4-hour windows

offense8_4hrwindows_gaps <- offense8_4hrwindows |>
  group_by(ofns_desc, vic_age_group, window_start) |>
  summarise(
    selectagegrp_allhours_count = first(selectagegrp_allhours_count),
    selectagegrp_window_pct = sum(selectagegrp_hour_pct),
    othergrp_window_pct = sum(othergrp_hour_pct),
    selectagegrp_window_count = sum(selectagegrp_hour_count),
    othergrp_window_count = sum(othergrp_hour_count),
    othergrp_allhours_count = first(othergrp_allhours_count),
    .groups = "drop"
  ) |>
  mutate(
    window_gap_pp = selectagegrp_window_pct - othergrp_window_pct
  )

nrow(offense8_4hrwindows_gaps)
head(offense8_4hrwindows_gaps)

# Step 19 - identify the 4-hour window with the largest positive
# percentage-point gap for each of the 8 offenses and each of the 5 age groups

offense8_4hrwindows_gaps |>
  group_by(ofns_desc, vic_age_group) |>
  slice_max(window_gap_pp, n = 1, with_ties = FALSE) |>
  ungroup() |>
  arrange(ofns_desc, desc(window_gap_pp)) |>
  as.data.frame()

# If multiple time windows have the same maximum gap, only one is
# displayed. Ties have not been checked separately.

# EDA question 2 - Are the largest gaps supported by enough
# complaints?

# Step 20 - examine complaint counts behind the largest 4-hour
# gaps for each of the 8 offenses and each of the 5 age groups

offense8_4hrwindows_gaps |>
  group_by(ofns_desc, vic_age_group) |>
  slice_max(window_gap_pp, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(
    ofns_desc,
    vic_age_group,
    window_start,
    selectagegrp_window_count,
    selectagegrp_allhours_count,
    window_gap_pp
  ) |>
  arrange(desc(window_gap_pp)) |>
  as.data.frame()

# Findings:
# Other victim age groups also show large percentage-point
# gaps during different 4-hour time windows.

# As noted earlier, complaint counts among victims aged 65+
# are particularly low for Rape (12) and Sex Crimes (47).


#### SECTION VI - EXPLORATION OF UNDER-18 AFTERNOON PATTERNS

# Check if the afternoon pattern observed among victims
# under 18 is consistent across the 8 selected offenses.

# EDA question 3 - Do other 4-hour time windows show larger gaps
# for victims under 18 than the afternoon window (14:00-17:59)?

# Step 21 - identify the 4-hour window with the largest
# percentage-point gap for victims under 18 in each of the 8 offenses

offense8_4hrwindows_gaps |>
  filter(vic_age_group == "<18") |>
  group_by(ofns_desc) |>
  slice_max(window_gap_pp, n = 1, with_ties = FALSE) |>
  ungroup() |>
  arrange(desc(window_gap_pp)) |>
  as.data.frame()

# EDA question 4 - Does the under-18 group stand out compared
# to other victim age groups during the 14:00-17:59 time window?

# Step 22 - compare afternoon complaint percentages (14:00-17:59)
# for each of the 5 age groups against the remaining 4 age groups
# combined, for each of the 8 selected offenses

offense8_afternoon_allgrp <- offense8_hourly_gaps |>
  filter(hour %in% 14:17) |>
  group_by(ofns_desc, vic_age_group) |>
  summarise(
    selectagegrp_allhours_count = first(selectagegrp_allhours_count),
    selectagegrp_afternoon_pct = sum(selectagegrp_hour_pct),
    othergrp_afternoon_pct = sum(othergrp_hour_pct),
    .groups = "drop"
  ) |>
  mutate(
    afternoon_gap_pp = selectagegrp_afternoon_pct - othergrp_afternoon_pct
  ) |>
  arrange(ofns_desc, desc(afternoon_gap_pp))

print(offense8_afternoon_allgrp, n = 40, width = Inf)

# Step 23 - examine hourly percentage-point gaps for victims
# under 18 during the afternoon window (14:00-17:59)
# across the 8 selected offenses

offense8_hourly_gaps |>
  filter(vic_age_group == "<18", hour %in% 14:17) |>
  select(
    ofns_desc, hour,
    selectagegrp_hour_count,
    selectagegrp_allhours_count,
    selectagegrp_hour_pct,
    othergrp_hour_pct,
    hour_gap_pp
  ) |>
  arrange(desc(hour_gap_pp)) |>
  as.data.frame()

# Step 23.1 - compare afternoon complaint percentages for victims
# under 18 against the remaining 4 age groups combined
# across the 8 selected offenses

offense8_hourly_gaps |>
  filter(vic_age_group == "<18", hour %in% 14:17) |>
  group_by(ofns_desc) |>
  summarise(
    selectagegrp_afternoon_pct = sum(selectagegrp_hour_pct),
    othergrp_afternoon_pct = sum(othergrp_hour_pct)
  ) |>
  mutate(
    afternoon_gap_pp = selectagegrp_afternoon_pct - othergrp_afternoon_pct
  ) |>
  arrange(desc(afternoon_gap_pp)) |>
  as.data.frame()

# Step 24 - include afternoon and all-hours complaint counts
# for victims under 18 and the remaining 4 age groups combined

offense8_afternoon_under18 <- offense8_hourly_gaps |>
  filter(vic_age_group == "<18", hour %in% 14:17) |>
  group_by(ofns_desc) |>
  summarise(
    selectagegrp_afternoon_pct = sum(selectagegrp_hour_pct),
    othergrp_afternoon_pct = sum(othergrp_hour_pct),
    selectagegrp_afternoon_count = sum(selectagegrp_hour_count),
    selectagegrp_allhours_count = first(selectagegrp_allhours_count),
    othergrp_afternoon_count = sum(othergrp_hour_count),
    othergrp_allhours_count = first(othergrp_allhours_count)
  ) |>
  mutate(
    afternoon_gap_pp = selectagegrp_afternoon_pct - othergrp_afternoon_pct
  ) |>
  arrange(desc(afternoon_gap_pp))

print(offense8_afternoon_under18, width = Inf)

# Findings:
# Across all 8 selected offenses, complaints involving victims
# under 18 have a higher proportion of afternoon occurrences
# than complaints involving the remaining 4 age groups combined.

# For 6 of the 8 offenses, the afternoon window (14:00-17:59)
# also shows the largest positive gap for this age group.
# Rape and Sex Crimes show larger gaps during other time windows.

# This analysis will focus on how consistent the afternoon pattern
# is across all 8 offenses rather than the size of the gaps.


#### SECTION VII - VALIDATION AND SENSITIVITY ANALYSIS

# Step 25 - validate afternoon complaint percentages (14:00-17:59)
# for victims under 18 using complaint counts within this afternoon
# window and across all 24 hours

offense8_afternoon_under18 |>
  mutate(
    check_selectagegrp_pct =
      selectagegrp_afternoon_count / selectagegrp_allhours_count * 100
  ) |>
  select(
    ofns_desc,
    selectagegrp_afternoon_pct,
    check_selectagegrp_pct
  )

# Step 25.1 - validate afternoon complaint percentages (14:00-17:59)
# for the remaining 4 age groups combined using complaint counts
# within this afternoon window and across all 24 hours

offense8_afternoon_under18 |>
  mutate(
    check_othergrp_pct =
      othergrp_afternoon_count / othergrp_allhours_count * 100
  ) |>
  select(
    ofns_desc,
    othergrp_afternoon_pct,
    check_othergrp_pct
  )

# EDA question 5 - Are afternoon percentage-point gaps affected
# by complaints recorded at exactly midnight (00:00:00)?

# Midnight may be the actual occurrence time or a default value.
# To check its impact on the afternoon gaps, complaints recorded
# at exactly midnight will be excluded from this calculation only.

# Step 26 - calculate the number and percentage of complaints
# recorded at exactly midnight for each of the 8 selected
# offenses and each of the 5 victim age groups

offense8_midnight_check <- bronx_eda |>
  filter(
    ofns_desc %in% offense8_data_quality$ofns_desc,
    vic_sex %in% c("M", "F"),
    vic_age_group %in% c("<18", "18-24", "25-44", "45-64", "65+"),
    hour %in% 0:23
  ) |>
  group_by(ofns_desc, vic_age_group) |>
  summarise(
    selectagegrp_allhours_count = n(),
    exact_midnight_count = sum(
      as.character(cmplnt_fr_tm) == "00:00:00",
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  mutate(
    exact_midnight_pct = round(
      100 * exact_midnight_count / selectagegrp_allhours_count, 1
    )
  ) |>
  arrange(desc(exact_midnight_pct))

print(offense8_midnight_check, n = 40, width = Inf)

# Step 26.1 - calculate exact midnight complaint counts for victims
# under 18 and the remaining 4 age groups combined
# across the 8 selected offenses

offense8_midnight_counts <- offense8_midnight_check |>
  group_by(ofns_desc) |>
  mutate(
    allgrp_exact_midnight_count = sum(exact_midnight_count),
    othergrp_exact_midnight_count =
      allgrp_exact_midnight_count - exact_midnight_count
  ) |>
  ungroup() |>
  filter(vic_age_group == "<18") |>
  select(
    ofns_desc,
    selectagegrp_exact_midnight_count = exact_midnight_count,
    othergrp_exact_midnight_count
  )

offense8_midnight_counts

# Step 26.2 - combine afternoon (14:00-17:59) results with exact
# midnight complaint counts for both comparison groups
# (under 18 and the remaining 4 age groups combined)

offense8_midnight_sensitv <- offense8_afternoon_under18 |>
  left_join(offense8_midnight_counts, by = "ofns_desc")

dim(offense8_midnight_sensitv)

# Step 26.3 - recalculate afternoon (14:00-17:59) percentages and
# percentage-point gaps after excluding exact midnight complaints

offense8_midnight_sensitv <- offense8_midnight_sensitv |>
  mutate(
    selectagegrp_adjusted_pct = 100 * selectagegrp_afternoon_count /
      (selectagegrp_allhours_count - selectagegrp_exact_midnight_count),
    
    othergrp_adjusted_pct = 100 * othergrp_afternoon_count /
      (othergrp_allhours_count - othergrp_exact_midnight_count),
    
    adjusted_gap_pp = selectagegrp_adjusted_pct - othergrp_adjusted_pct,
    
    gap_change_pp = adjusted_gap_pp - afternoon_gap_pp
  )

# Step 26.4 - compare afternoon (14:00-17:59) percentage-point
# gaps before and after excluding exact midnight complaints

offense8_midnight_sensitv |>
  select(
    ofns_desc,
    afternoon_gap_pp,
    adjusted_gap_pp,
    gap_change_pp
  ) |>
  as.data.frame()

# Findings:
# The afternoon (14:00-17:59) percentages were recalculated
# using complaint counts, confirming the original results
# for both comparison groups.

# After excluding exact midnight complaints, afternoon gaps
# remain positive across all 8 selected offenses.

# For 6 offenses, the gaps change by less than 0.5 percentage
# points. Rape and Sex Crimes show larger increases of
# 3.5 and 2.3 percentage points. These changes were not analyzed 
# further since all 8 gaps remain positive and the focus of this 
# analysis is on the consistency of the afternoon pattern rather 
# than the size of the gaps.

#### SECTION VIII - FINAL HYPOTHESIS AND VISUALIZATIONS

# Final hypothesis:
# For each of the 8 selected offense categories in the Bronx,
# complaints involving victims under 18 have a higher proportion
# of recorded afternoon occurrences (14:00-17:59) than complaints
# involving the remaining 4 valid victim age groups combined,
# for the reporting period January 2024 - June 2026.

# Hypothesis evaluation:
# The hypothesis is supported if the afternoon percentage-point
# gaps are positive across all 8 offenses.

# Limitations:
# The hypothesis was developed through EDA and has not been
# tested on new data.
# The analysis compares recorded complaint patterns, not the
# likelihood of people in each age group becoming victims of crime.


# Step 27 - visualization 1: multidimensional heatmap

# Step 27.1 - prepare data for the default afternoon view

heatmap_data <- offense8_4hrwindows_gaps |>
  filter(window_start == 14) |>
  mutate(
    vic_age_group = factor(
      vic_age_group,
      levels = c("<18", "18-24", "25-44", "45-64", "65+")
    )
  )

dim(heatmap_data)

# Step 27.2 - create a consistent color scale across all 24 time windows

heatmap_limit <- ceiling(
  max(abs(offense8_4hrwindows_gaps$window_gap_pp)) / 5
) * 5

heatmap_limit

# Step 27.3 - create the heatmap for the afternoon window (14:00-17:59)

heatmap_offense_order <- heatmap_data |>
  filter(vic_age_group == "<18") |>
  arrange(window_gap_pp) |>
  pull(ofns_desc)

heatmap_data <- heatmap_data |>
  mutate(
    ofns_desc = factor(
      ofns_desc,
      levels = heatmap_offense_order
    )
  )
heatmap_plot <- ggplot(heatmap_data, aes(
  x = vic_age_group,
  y = ofns_desc,
  fill = window_gap_pp,
  text = paste0(
    ofns_desc,
    "\nVictim age group: ", vic_age_group,
    "\nSelected age group: ",
    sprintf("%.1f%%", selectagegrp_window_pct),
    "\nBenchmark: ",
    sprintf("%.1f%%", othergrp_window_pct),
    "\nGap: ", sprintf("%+.1f pp", window_gap_pp),
    "\n\nSelected age group complaints: ",
    selectagegrp_window_count, " / ",
    selectagegrp_allhours_count,
    "\nBenchmark complaints: ",
    othergrp_window_count, " / ",
    othergrp_allhours_count
  )
)) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = sprintf("%+.1f", window_gap_pp)),
    size = 3.5,
    color = "grey35"
  ) +
  scale_fill_gradient2(
    low = "#2E75B6",
    mid = "white",
    high = "#E8792F",
    midpoint = 0,
    limits = c(-heatmap_limit, heatmap_limit),
    name = "Gap (pp)"
  ) +
  labs(
    title = "Afternoon complaint patterns by victim age and offense",
    subtitle = "14:00-17:59 | Bronx | January 2024 - June 2026",
    x = "Victim age group",
    y = NULL
  ) +
  theme_minimal()

# Step 27.4 - make the heatmap interactive

ggplotly(heatmap_plot, tooltip = "text")

# Step 27.5 - prepare heatmap data for all 24 time windows

heatmap_allwindows <- offense8_4hrwindows_gaps |>
  mutate(
    vic_age_group = factor(
      vic_age_group,
      levels = c("<18", "18-24", "25-44", "45-64", "65+")
    ),
    ofns_desc = factor(
      ofns_desc,
      levels = heatmap_offense_order
    ),
    window_label = sprintf(
      "%02d:00-%02d:59",
      window_start,
      (window_start + 3) %% 24
    )
  )

# Step 27.6 - confirm the output from the code above - all 24 time windows

dim(heatmap_allwindows)

heatmap_allwindows |>
  distinct(window_start, window_label) |>
  arrange(window_start)

# Step 27.7 - create hover information for all 24 time windows

heatmap_allwindows <- heatmap_allwindows |>
  mutate(
    hover_text = paste0(
      ofns_desc,
      "<br>Victim age group: ", vic_age_group,
      "<br>Time window: ", window_label,
      "<br><br>Selected age group: ",
      sprintf("%.1f%%", selectagegrp_window_pct),
      "<br>Benchmark: ",
      sprintf("%.1f%%", othergrp_window_pct),
      "<br>Gap: ", sprintf("%+.1f pp", window_gap_pp),
      "<br><br>Selected age group complaints: ",
      selectagegrp_window_count, " / ",
      selectagegrp_allhours_count,
      "<br>Benchmark complaints: ",
      othergrp_window_count, " / ",
      othergrp_allhours_count
    )
  )

# Step 27.8 - create the default heatmap for the afternoon window (14:00-17:59)

window_data <- heatmap_allwindows |>
  filter(window_start == 14) |>
  arrange(ofns_desc, vic_age_group)

heatmap_interactive <- plot_ly(
  x = levels(window_data$vic_age_group),
  y = levels(window_data$ofns_desc),
  z = matrix(
    window_data$window_gap_pp,
    nrow = 8,
    byrow = TRUE
  ),
  type = "heatmap",
  text = matrix(
    sprintf("%+.1f", window_data$window_gap_pp),
    nrow = 8,
    byrow = TRUE
  ),
  texttemplate = "%{text}",
  textfont = list(color = "#595959", size = 14),
  hovertext = matrix(
    window_data$hover_text,
    nrow = 8,
    byrow = TRUE
  ),
  hoverinfo = "text",
  colorscale = list(
    list(0, "#2E75B6"),
    list(0.5, "#FFFFFF"),
    list(1, "#E8792F")
  ),
  zmin = -heatmap_limit,
  zmax = heatmap_limit,
  colorbar = list(title = "Gap (pp)"),
  xgap = 1,
  ygap = 1
)

heatmap_interactive

# Step 27.9 - create slider steps for all 24 time windows

heatmap_steps <- lapply(0:23, function(h) {
  
  window_data <- heatmap_allwindows |>
    filter(window_start == h) |>
    arrange(ofns_desc, vic_age_group)
  
  list(
    label = first(window_data$window_label),
    method = "restyle",
    args = list(
      list(
        z = list(matrix(
          window_data$window_gap_pp,
          nrow = 8,
          byrow = TRUE
        )),
        text = list(matrix(
          sprintf("%+.1f", window_data$window_gap_pp),
          nrow = 8,
          byrow = TRUE
        )),
        hovertext = list(matrix(
          window_data$hover_text,
          nrow = 8,
          byrow = TRUE
        ))
      )
    )
  )
})

# Step 27.10 - add the time-window slider to the heatmap

heatmap_interactive <- heatmap_interactive |>
  layout(
    sliders = list(
      list(
        active = 14,
        currentvalue = list(prefix = "Time window: "),
        steps = heatmap_steps
      )
    ),
    margin = list(b = 100)
  )

# Step 27.11 - finalize heatmap formatting

heatmap_interactive <- heatmap_interactive |>
  layout(
    title = list(
      text = paste0(
        "Complaint patterns by victim age, offense and time of day",
        "<br><span style='font-size:13px;'>",
        "Percentage-point gap vs. remaining four age groups combined",
        "<br>Bronx | NYPD complaint data | January 2024 - June 2026",
        "</span>"
      ),
      x = 0.013,
      xanchor = "left",
      y = 0.93,
      yanchor = "top",
      font = list(size = 18)
    ),
    yaxis = list(
      tickmode = "array",
      tickvals = heatmap_offense_order,
      ticktext = c(
        "Sex Crimes",
        "Rape",
        "Felony Assault",
        "Petit Larceny",
        "Harassment 2",
        "Grand Larceny",
        "Assault 3 & Related Offenses",
        "Robbery"
      )
    ),
    margin = list(t = 120, b = 100)
  )

heatmap_interactive <- heatmap_interactive |>
  config(
    toImageButtonOptions = list(
      format = "png",
      filename = "DV_Bronx_Victim_Heatmap",
      scale = 3
    )
  )

heatmap_interactive

# Step 28 - visualization 2: hourly complaint profile with 
# shaded differences

# Step 28.1 - prepare hourly data for robbery complaints involving 
# victims under 18

temporal_data <- offense8_hourly_gaps |>
  filter(
    ofns_desc == "ROBBERY",
    vic_age_group == "<18"
  ) |>
  arrange(hour)

dim(temporal_data)

head(temporal_data)

# Step 28.2 - create hover information for the hourly complaint profile

temporal_data <- temporal_data |>
  mutate(
    hover_text = paste0(
      "Hour: ", sprintf("%02d:00-%02d:59", hour, hour),
      "\nSelected age group: ",
      sprintf("%.1f%%", selectagegrp_hour_pct),
      "\nBenchmark: ",
      sprintf("%.1f%%", othergrp_hour_pct),
      "\nGap: ", sprintf("%+.1f pp", hour_gap_pp),
      "\n\nSelected age group complaints: ",
      selectagegrp_hour_count, " / ",
      selectagegrp_allhours_count,
      "\nBenchmark complaints: ",
      othergrp_hour_count, " / ",
      othergrp_allhours_count
    )
  )

# Step 28.3 - compare hourly complaint percentages for the selected 
# age group and the remaining four age groups combined

temporal_plot <- ggplot(temporal_data, aes(x = hour)) +
  annotate(
    "rect",
    xmin = 13.5,
    xmax = 17.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "#E8792F",
    alpha = 0.08
  ) +
  geom_ribbon(
    aes(
      ymin = othergrp_hour_pct,
      ymax = selectagegrp_hour_pct
    ),
    fill = "grey65",
    alpha = 0.3
  ) +
  geom_line(
    aes(
      y = selectagegrp_hour_pct,
      color = "Selected age group",
      text = hover_text,
      group = 1
    ),
    linewidth = 1.2
  ) +
  geom_line(
    aes(
      y = othergrp_hour_pct,
      color = "Benchmark",
      text = hover_text,
      group = 1
    ),
    linewidth = 1
  ) +
  scale_color_manual(
    values = c(
      "Selected age group" = "#E8792F",
      "Benchmark" = "grey45"
    ),
    breaks = c("Selected age group", "Benchmark"),
    name = NULL
  ) +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    title = "Hourly robbery complaint patterns",
    subtitle = "Victims under 18 vs. remaining age groups combined",
    x = "Hour of occurrence",
    y = "Share of complaints (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# Step 28.4 - make the hourly complaint profile interactive

temporal_interactive <- ggplotly(
  temporal_plot,
  tooltip = "text"
)

# Step 28.5 - add background shading for the afternoon 
# window (14:00-17:59)

temporal_interactive$x$layout$shapes <- list(
  list(
    type = "rect",
    xref = "x",
    yref = "paper",
    x0 = 13.5,
    x1 = 17.5,
    y0 = 0,
    y1 = 1,
    fillcolor = "#E8792F",
    opacity = 0.12,
    line = list(width = 0),
    layer = "below"
  )
)

# Step 28.6 - add title, subtitle and data source

temporal_interactive$x$layout$title <- list(
  text = paste0(
    "Hourly robbery complaint patterns",
    "<br><sup>Victims under 18 vs. remaining four age groups combined",
    "<br>Bronx | NYPD complaint data | January 2024 - June 2026</sup>"
  ),
  x = 0.02,
  xanchor = "left",
  font = list(size = 18)
)

# Step 28.7 - adjust legend position

temporal_interactive$x$layout$legend <- list(
  orientation = "h",
  x = 0.5,
  xanchor = "center",
  y = 1.02,
  yanchor = "bottom"
)

# Step 28.8 - adjust chart margins and title position

temporal_interactive$x$layout$margin$t <- 135
temporal_interactive$x$layout$margin$b <- 110

temporal_interactive$x$layout$title$y <- 0.92
temporal_interactive$x$layout$title$yanchor <- "top"

# Step 28.9 - explain the shaded areas

temporal_interactive$x$layout$annotations <- list(
  list(
    text = paste0(
      "Gray shading: difference between the two distributions.",
      "<br>Light orange background: selected four-hour window."
    ),
    x = 0,
    y = 0,
    yshift = -70,
    xref = "paper",
    yref = "paper",
    xanchor = "left",
    yanchor = "top",
    showarrow = FALSE,
    align = "left",
    font = list(size = 11, color = "#595959")
  )
)

temporal_interactive

# Step 28.10 - prepare all offense and age group combinations

temporal_choices <- expand.grid(
  vic_age_group = c("<18", "18-24", "25-44", "45-64", "65+"),
  ofns_desc = rev(heatmap_offense_order),
  stringsAsFactors = FALSE
)

dim(temporal_choices)

head(temporal_choices)

# Step 28.11 - create dropdown selections for the hourly complaint profile

temporal_buttons <- lapply(1:nrow(temporal_choices), function(i) {
  
  selected_offense <- temporal_choices$ofns_desc[i]
  selected_age <- temporal_choices$vic_age_group[i]
  
  profile_data <- offense8_hourly_gaps |>
    filter(
      ofns_desc == selected_offense,
      vic_age_group == selected_age
    ) |>
    arrange(hour) |>
    mutate(
      hover_text = paste0(
        "Hour: ", sprintf("%02d:00-%02d:59", hour, hour),
        "<br>Selected age group: ",
        sprintf("%.1f%%", selectagegrp_hour_pct),
        "<br>Benchmark: ",
        sprintf("%.1f%%", othergrp_hour_pct),
        "<br>Gap: ", sprintf("%+.1f pp", hour_gap_pp),
        "<br><br>Selected age group complaints: ",
        selectagegrp_hour_count, " / ",
        selectagegrp_allhours_count,
        "<br>Benchmark complaints: ",
        othergrp_hour_count, " / ",
        othergrp_allhours_count
      )
    )
  
  offense_label <- tools::toTitleCase(tolower(selected_offense))
  
  age_label <- ifelse(selected_age == "<18", "Under 18", selected_age)
  
  list(
    label = paste(offense_label, "|", age_label),
    method = "update",
    args = list(
      list(
        x = list(
          c(profile_data$hour, rev(profile_data$hour)),
          profile_data$hour,
          profile_data$hour
        ),
        y = list(
          c(
            profile_data$selectagegrp_hour_pct,
            rev(profile_data$othergrp_hour_pct)
          ),
          profile_data$selectagegrp_hour_pct,
          profile_data$othergrp_hour_pct
        ),
        text = list(
          "",
          profile_data$hover_text,
          profile_data$hover_text
        )
      ),
      list(
        "title.text" = paste0(
          "Hourly complaint patterns: ", offense_label,
          "<br><span style='font-size:13px;'>",
          "Victim age group: ", age_label,
          " vs. remaining four age groups combined",
          "<br>Bronx | NYPD complaint data | January 2024 - June 2026",
          "</span>"
        ),
        "yaxis.range" = c(
          0,
          max(
            profile_data$selectagegrp_hour_pct,
            profile_data$othergrp_hour_pct
          ) * 1.10
        )
      ),
      c(1, 2, 3)
    )
  )
})

# Step 28.12 - add the offense and age group dropdown

temporal_interactive$x$layout$updatemenus <- list(
  list(
    type = "dropdown",
    active = 0,
    buttons = temporal_buttons,
    x = 0,
    xanchor = "left",
    y = 1.18,
    yanchor = "bottom",
    showactive = TRUE,
    font = list(size = 12)
  )
)

# Step 28.13 - adjust the top margin to accommodate the dropdown

temporal_interactive$x$layout$margin$t <- 180

temporal_interactive

# Step 28.14 - create slider steps for the four-hour highlight

temporal_steps <- lapply(0:23, function(h) {
  
  window_shape <- function(start, end) {
    list(
      type = "rect",
      xref = "x",
      yref = "paper",
      x0 = start,
      x1 = end,
      y0 = 0,
      y1 = 1,
      fillcolor = "#E8792F",
      opacity = 0.12,
      line = list(width = 0),
      layer = "below"
    )
  }
  
  if (h <= 20) {
    window_shapes <- list(
      window_shape(h - 0.5, h + 3.5)
    )
  } else {
    window_shapes <- list(
      window_shape(h - 0.5, 23.5),
      window_shape(-0.5, h + 3.5 - 24)
    )
  }
  
  list(
    label = sprintf(
      "%02d:00-%02d:59",
      h,
      (h + 3) %% 24
    ),
    method = "relayout",
    args = list(list(shapes = window_shapes))
  )
})

# Step 28.15 - add the time-window slider

temporal_interactive <- temporal_interactive |>
  layout(
    sliders = list(
      list(
        active = 14,
        currentvalue = list(prefix = "Time window: "),
        steps = temporal_steps,
        pad = list(t = 50)
      )
    ),
    margin = list(t = 180, b = 190)
  )

temporal_interactive <- plotly_build(temporal_interactive)

# Step 28.16 - hide the original ggplot background rectangle

temporal_interactive$x$data[[1]]$visible <- FALSE

# Step 28.17 - adjust chart height

temporal_interactive$height <- 700
temporal_interactive$x$layout$height <- 700

# Step 28.18 - adjust dropdown position

temporal_interactive$x$layout$updatemenus[[1]]$y <- 1.10

# Step 28.19 - adjust caption position

temporal_interactive$x$layout$annotations[[1]]$yshift <- -145

temporal_interactive

# Step 28.20 - adjust title position

temporal_interactive$x$layout$title$x <- 0.013
temporal_interactive$x$layout$title$y <- 0.93

# Step 28.21 - configure high-resolution PNG export

temporal_interactive <- temporal_interactive |>
  config(
    toImageButtonOptions = list(
      format = "png",
      filename = "DV_Bronx_Hourly_Profile",
      scale = 3
    )
  )

temporal_interactive

# Step 29 - export interactive visualizations as HTML files

# Step 29.1 - export the multidimensional heatmap

htmlwidgets::saveWidget(
  heatmap_interactive,
  file = "Figures/Final_Project/DV_Bronx_Victim_Heatmap.html",
  selfcontained = TRUE
)

# Step 29.2 - export the hourly complaint profile

htmlwidgets::saveWidget(
  temporal_interactive,
  file = "Figures/Final_Project/DV_Bronx_Hourly_Profile.html",
  selfcontained = TRUE
)

# Step 30 - export updated data for Shiny integration

# Step 30.1 - export four-hour window data

saveRDS(
  offense8_4hrwindows_gaps,
  "Figures/Final_Project/bronx_4hrwindows_gaps.rds"
)

# Step 30.2 - export hourly complaint data

saveRDS(
  offense8_hourly_gaps,
  "Figures/Final_Project/bronx_hourly_gaps.rds"
)

#### SECTION IX - GEOGRAPHICAL COMPLAINT PATTERNS

# Step 31 - prepare precinct data for geographical visualization

# Step 31.1 - select complaints using the same inclusion criteria
# as the hourly and four-hour window analyses

offense8_precinct_base <- bronx_eda |>
  filter(
    ofns_desc %in% offense8_data_quality$ofns_desc,
    vic_sex %in% c("M", "F"),
    vic_age_group %in% c("<18", "18-24", "25-44", "45-64", "65+"),
    hour %in% 0:23
  ) |>
  select(ofns_desc, vic_age_group, hour, addr_pct_cd)

nrow(offense8_precinct_base)

# Step 31.2 - retain complaints with valid Bronx precinct codes

bronx_precinct_codes <- as.character(c(40:50, 52))

offense8_precinct_valid <- offense8_precinct_base |>
  filter(addr_pct_cd %in% bronx_precinct_codes)

nrow(offense8_precinct_valid)

# 32 complaints have non-Bronx precinct codes and are excluded
# from the geographical analysis only.
# These complaints are retained in the hourly and four-hour
# time window analyses.

# Step 31.3 - calculate complaint counts by Bronx precinct,
# offense, victim age group and four-hour time window
# using the same time window methodology as Step 18

offense8_precinct_4hrwindows <- offense8_precinct_valid |>
  count(addr_pct_cd, ofns_desc, vic_age_group, hour,
        name = "complaint_count") |>
  tidyr::crossing(window_start = 0:23) |>
  filter(((hour - window_start) %% 24) < 4) |>
  group_by(addr_pct_cd, ofns_desc, vic_age_group, window_start) |>
  summarise(
    complaint_count = sum(complaint_count),
    .groups = "drop"
  )

# Step 31.4 - include zero-count combinations across all
# 12 Bronx precincts, 8 offenses, 5 victim age groups
# and 24 four-hour time windows

offense8_precinct_4hrwindows <- offense8_precinct_4hrwindows |>
  tidyr::complete(
    addr_pct_cd = bronx_precinct_codes,
    ofns_desc,
    vic_age_group,
    window_start = 0:23,
    fill = list(complaint_count = 0)
  )

# Step 31.5 - calculate each precinct's percentage of total
# complaints across the 12 Bronx precincts for each combination
# of 8 offenses, 5 victim age groups and 24 four-hour time windows

offense8_precinct_4hrwindows <- offense8_precinct_4hrwindows |>
  group_by(ofns_desc, vic_age_group, window_start) |>
  mutate(
    total_complaints = sum(complaint_count),
    complaint_pct = if_else(
      total_complaints > 0,
      100 * complaint_count / total_complaints,
      NA_real_
    )
  ) |>
  ungroup()

# Step 31.6 - validate that precinct percentages sum to 100%
# across all 12 Bronx precincts for each combination of the
# 8 selected offenses, 5 victim age groups and 24 four-hour
# time windows with recorded complaints

offense8_precinct_4hrwindows |>
  filter(total_complaints > 0) |>
  group_by(ofns_desc, vic_age_group, window_start) |>
  summarise(
    total_pct = sum(complaint_pct),
    .groups = "drop"
  ) |>
  summarise(
    min_pct = min(total_pct),
    max_pct = max(total_pct)
  )

# Step 31.7 - compare complaint counts across the 12 Bronx
# precincts against the four-hour window counts from Step 18
# for all 960 combinations of the 8 selected offenses,
# 5 victim age groups and 24 four-hour time windows

offense8_precinct_check <- offense8_precinct_4hrwindows |>
  group_by(ofns_desc, vic_age_group, window_start) |>
  summarise(
    precinct_count = sum(complaint_count),
    .groups = "drop"
  ) |>
  left_join(
    offense8_4hrwindows_gaps |>
      select(ofns_desc, vic_age_group, window_start,
             selectagegrp_window_count),
    by = c("ofns_desc", "vic_age_group", "window_start")
  ) |>
  mutate(
    count_difference = selectagegrp_window_count - precinct_count
  )

summary(offense8_precinct_check$count_difference)

sum(offense8_precinct_check$count_difference)

# Validation findings:
# Complaint counts were compared across all 960 combinations
# against the four-hour window analysis from Step 18.
# The total difference of 128 corresponds to the 32 excluded
# complaints, each appearing in 4 overlapping time windows.
# The maximum difference for any individual combination
# is 3 complaints.

# Step 32 - export precinct complaint counts and percentages
# for integration into the Shiny dashboard

# The dataset contains 11,520 rows covering 12 Bronx precincts,
# 8 selected offenses, 5 victim age groups and 24 overlapping
# four-hour time windows.

saveRDS(
  offense8_precinct_4hrwindows,
  "Figures/Final_Project/bronx_precinct_4hrwindows.rds"
)

# Step 33 - explore geographical differences in afternoon
# complaint patterns

# The geographical dimension was introduced during the final
# stage of the project to enable further exploration of the
# temporal findings.

# Step 33.1 - calculate afternoon robbery complaint counts
# and percentages (14:00-17:59) for victims under 18 and
# the remaining 4 age groups combined in each of the
# 12 Bronx precincts

offense8_precinct_robbery <- offense8_precinct_valid |>
  filter(ofns_desc == "ROBBERY") |>
  mutate(
    age_comparison = if_else(
      vic_age_group == "<18",
      "Under 18",
      "Other 4 age groups"
    )
  ) |>
  group_by(addr_pct_cd, age_comparison) |>
  summarise(
    total = n(),
    afternoon_count = sum(hour %in% 14:17),
    afternoon_pct = 100 * afternoon_count / total,
    .groups = "drop"
  )

print(offense8_precinct_robbery, n = Inf)

# Step 33.2 - calculate afternoon robbery percentage-point
# gaps (14:00-17:59) between victims under 18 and the
# remaining 4 age groups combined for each of the
# 12 Bronx precincts

offense8_precinct_robbery_gaps <- offense8_precinct_robbery |>
  tidyr::pivot_wider(
    names_from = age_comparison,
    values_from = c(total, afternoon_count, afternoon_pct)
  ) |>
  mutate(
    gap_pp = round(
      `afternoon_pct_Under 18` -
        `afternoon_pct_Other 4 age groups`, 1
    )
  ) |>
  arrange(desc(gap_pp))

print(offense8_precinct_robbery_gaps, n = Inf, width = Inf)

# Findings:
# Victims under 18 for the robbery offense type show positive afternoon
# percentage-point gaps (14:00-17:59) across all 12 Bronx
# precincts when compared with the remaining 4 age groups
# combined.

# Precinct 50 has a small number of robbery complaints
# involving victims under 18 (29 across all 24 hours).
# Small complaint counts can lead to large percentage-point
# gaps, so we need to be careful with interpretation 

# Step 33.3 - visualize afternoon robbery gaps across
# the 12 Bronx precincts for victims under 18

robbery_precinct_plot <- ggplot(
  offense8_precinct_robbery_gaps,
  aes(
    x = gap_pp,
    y = reorder(addr_pct_cd, gap_pp),
    fill = `total_Under 18` < 30
  )
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = sprintf("%+.1f", gap_pp)),
    hjust = -0.2,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c("FALSE" = "#E8792F", "TRUE" = "grey65"),
    guide = "none"
  ) +
  scale_x_continuous(limits = c(0, 50)) +
  labs(
    title = "Afternoon robbery gaps across Bronx precincts",
    subtitle = "Under 18 vs. remaining four age groups | 14:00-17:59",
    x = "Percentage-point gap",
    y = "Precinct",
    caption = "Gray bar: fewer than 30 complaints involving victims under 18."
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title.position = "plot",
    plot.caption = element_text(hjust = 0)
  )

robbery_precinct_plot

# Step 33.4 - export the afternoon robbery gaps by precinct

ggsave(
  filename = "Figures/Final_Project/DV_Bronx_EDA_Robbery_Precincts.png",
  plot = robbery_precinct_plot,
  width = 8,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Step 33.5 - calculate afternoon complaint counts and
# percentages (14:00-17:59) for victims under 18 and the
# remaining 4 age groups combined across the 8 selected
# offenses and 12 Bronx precincts

offense8_precinct_afternoon <- offense8_precinct_valid |>
  mutate(
    age_comparison = if_else(
      vic_age_group == "<18",
      "Under 18",
      "Other 4 age groups"
    )
  ) |>
  group_by(addr_pct_cd, ofns_desc, age_comparison) |>
  summarise(
    total = n(),
    afternoon_count = sum(hour %in% 14:17),
    afternoon_pct = 100 * afternoon_count / total,
    .groups = "drop"
  )

nrow(offense8_precinct_afternoon)

# Step 33.6 - calculate afternoon percentage-point gaps
# (14:00-17:59) between victims under 18 and the remaining
# 4 age groups combined across the 8 selected offenses
# and 12 Bronx precincts

offense8_precinct_afternoon_gaps <- offense8_precinct_afternoon |>
  tidyr::pivot_wider(
    names_from = age_comparison,
    values_from = c(total, afternoon_count, afternoon_pct)
  ) |>
  mutate(
    gap_pp = round(
      `afternoon_pct_Under 18` -
        `afternoon_pct_Other 4 age groups`, 1
    )
  ) |>
  arrange(ofns_desc, desc(gap_pp))

nrow(offense8_precinct_afternoon_gaps)

# Step 33.7 - count precincts with positive, negative and zero
# afternoon percentage-point gaps (14:00-17:59) for victims
# under 18 compared with the remaining 4 age groups combined,
# separately for each of the 8 selected offenses

offense8_precinct_consistency <- offense8_precinct_afternoon_gaps |>
  group_by(ofns_desc) |>
  summarise(
    positive_gaps = sum(gap_pp > 0),
    negative_gaps = sum(gap_pp < 0),
    zero_gaps = sum(gap_pp == 0),
    min_gap = min(gap_pp),
    max_gap = max(gap_pp),
    .groups = "drop"
  ) |>
  arrange(desc(positive_gaps))

print(offense8_precinct_consistency, n = Inf, width = Inf)

# Step 33.8 - examine complaint counts involving negative
# afternoon percentage-point gaps (14:00-17:59) for
# victims under 18 compared with the remaining 4 age
# groups combined

offense8_precinct_afternoon_gaps |>
  filter(gap_pp < 0) |>
  select(
    addr_pct_cd,
    ofns_desc,
    `total_Under 18`,
    `total_Other 4 age groups`,
    `afternoon_count_Under 18`,
    `afternoon_count_Other 4 age groups`,
    gap_pp
  ) |>
  arrange(ofns_desc, gap_pp) |>
  print(n = Inf, width = Inf)

# Findings:
# For 6 of the 8 selected offenses, victims under 18 show
# positive afternoon percentage-point gaps (14:00-17:59)
# across all 12 Bronx precincts compared with the remaining
# 4 age groups combined.

# Rape shows positive gaps in nine precincts and negative gaps
# in precincts 41, 46 and 48.

# Sex Crimes shows positive gaps in eight precincts and negative
# gaps in precincts 41, 45, 46 and 52.

# In precincts with negative gaps, complaint counts involving
# victims under 18 across all 24 hours are relatively small
# for Rape (31-32) but higher for Sex Crimes (116-226).

# This shows that negative gaps are not limited to precincts
# with small complaint counts.
