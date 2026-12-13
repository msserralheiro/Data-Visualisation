# Victim heatmap for the final paper
# Adapted from Mariana's Dashboard/tab_victims.R
# Only formatting is adjusted for the IEEE template requirements.

# AI assistance: ChatGPT was used to help adapt the R code
# and adjust the heatmap formatting for the IEEE paper.
# The code, calculations and visualizations were reviewed
# and checked in RStudio.

library(dplyr)
library(tidyr)
library(ggplot2)

dir.create(
  "Figures/Final_Project",
  recursive = TRUE,
  showWarnings = FALSE
)

# Step 1 - load the data used in the Shiny dashboard

victim_hourly_paper <- readRDS(
  "Dashboard/data/victim_hourly.rds"
)

names(victim_hourly_paper)

# Step 2 - combine complaint counts across the 8 selected
# offenses and recalculate hourly percentages and
# percentage-point gaps for each victim age group

victim_hourly_paper_all <- bind_rows(
  victim_hourly_paper,
  victim_hourly_paper |>
    group_by(precinct, vic_age_group, hour) |>
    summarise(
      across(
        c(group_hour_n, group_total_n,
          other_hour_n, other_total_n), sum
      ),
      .groups = "drop"
    ) |>
    mutate(
      offense = "All 8 offenses",
      group_hour_pct = 100 * group_hour_n / group_total_n,
      other_hour_pct = 100 * other_hour_n / other_total_n,
      gap_pp = group_hour_pct - other_hour_pct
    )
)

# Step 3 - calculate complaint counts, percentages and
# percentage-point gaps for all 24 overlapping four-hour
# time windows, using the same methodology as Shiny

victim_windows_paper <- victim_hourly_paper_all |>
  tidyr::crossing(window_start = 0:23) |>
  filter((hour - window_start) %% 24 < 4) |>
  group_by(precinct, offense, vic_age_group, window_start) |>
  summarise(
    group_pct = sum(group_hour_pct),
    other_pct = sum(other_hour_pct),
    group_n = sum(group_hour_n),
    group_total = first(group_total_n),
    other_n = sum(other_hour_n),
    other_total = first(other_total_n),
    .groups = "drop"
  ) |>
  mutate(
    gap_pp = group_pct - other_pct,
    vic_age_group = factor(
      vic_age_group,
      levels = c("<18", "18-24", "25-44", "45-64", "65+")
    )
  )

# Step 4 - prepare the heatmap for the afternoon window
# (14:00-17:59) using the same offense order, color scale
# and small complaint count threshold as the Shiny dashboard

gap_limit_paper <- victim_windows_paper |>
  filter(
    precinct == "All precincts",
    offense != "All 8 offenses"
  ) |>
  pull(gap_pp) |>
  abs() |>
  max()

gap_limit_paper <- ceiling(gap_limit_paper / 5) * 5

offense_order_paper <- victim_windows_paper |>
  filter(
    precinct == "All precincts",
    window_start == 14,
    vic_age_group == "<18",
    offense != "All 8 offenses"
  ) |>
  arrange(gap_pp) |>
  pull(offense)

offense_order_paper <- c(offense_order_paper, "All 8 offenses")

victim_heatmap_paper_data <- victim_windows_paper |>
  filter(
    precinct == "All precincts",
    window_start == 14
  ) |>
  mutate(
    offense = factor(offense, levels = offense_order_paper),
    small = group_total < 30,
    fill_gap = ifelse(small, NA, gap_pp),
    label = ifelse(
      small,
      paste0("n=", group_total),
      sprintf("%+.1f", gap_pp)
    )
  )

# Step 5 - adapt the Shiny heatmap for the final paper
# using Times New Roman and larger font sizes for printing

victim_heatmap_paper <- ggplot(
  victim_heatmap_paper_data,
  aes(x = vic_age_group, y = offense, fill = fill_gap)
) +
  geom_tile(colour = "white") +
  geom_tile(
    data = filter(victim_heatmap_paper_data, small),
    fill = "grey85",
    colour = "white"
  ) +
  geom_text(
    aes(label = label),
    size = 3.5,
    colour = "grey35",
    family = "Times New Roman"
  ) +
  scale_fill_gradient2(
    low = "#2E75B6",
    mid = "white",
    high = "#E8792F",
    midpoint = 0,
    limits = c(-gap_limit_paper, gap_limit_paper),
    oob = scales::squish,
    na.value = "grey85",
    name = "Gap (pp)"
  ) +
  labs(
    title = "Afternoon complaint patterns in the Bronx (14:00-17:59)",
    x = "Victim age group",
    y = NULL,
    caption = "Gray cells: fewer than 30 complaints for the victim age group."
  ) +
  theme_minimal(
    base_size = 10,
    base_family = "Times New Roman"
  ) +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(size = 11, face = "bold"),
    axis.text = element_text(size = 9, colour = "black"),
    axis.title = element_text(size = 10),
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 9),
    plot.caption = element_text(size = 8, hjust = 0)
  )

victim_heatmap_paper

# Step 6 - export the heatmap for the final paper
# at 600 dpi across both columns of the IEEE template

ggsave(
  filename = "Figures/Final_Project/DV_Bronx_Victim_Heatmap_Final_Paper.png",
  plot = victim_heatmap_paper,
  width = 7,
  height = 4,
  units = "in",
  dpi = 600,
  bg = "white"
)

# Step 7 - adjust heatmap for single-column paper layout

victim_heatmap_single_column <- victim_heatmap_paper +
  labs(
    title = NULL,
    caption = "Gray cells: fewer than 30 complaints per age group."
  ) +
  guides(
    fill = guide_colorbar(
      barwidth = grid::unit(1.6, "in"),
      barheight = grid::unit(0.12, "in"),
      frame.colour = "grey50"
    )
  ) +
  theme(
    legend.position = "bottom",
    legend.justification = "left",
    legend.box.just = "left",
    legend.title = element_text(size = 8),
    legend.text = element_text(size = 8),
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 9),
    plot.caption.position = "plot",
    plot.caption = element_text(size = 7.5, hjust = 0)
  )

victim_heatmap_single_column

# Step 8 - export single-column heatmap

ggsave(
  filename = "Figures/Final_Project/DV_Bronx_Victim_Heatmap_Single_Column.png",
  plot = victim_heatmap_single_column,
  width = 3.4,
  height = 3.5,
  dpi = 600,
  bg = "white"
)
