# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# How spatially concentrated is each offense type on Bronx streets

if (!exists("bronx_street")) source("R_Scripts/DV_Bronx_Data.R")

library(dplyr)
library(ggplot2)

dv_orange <- "#E8792F"
dv_grey   <- "#9AA3AB"

# Complete names 
full_names <- c("CRIMINAL MISCHIEF & RELATED OF" = "CRIMINAL MISCHIEF & RELATED OFFENSES")


# 1. Number of blocks in the top 1%
n_blocks <- n_distinct(bronx_street$block)
n_blocks  # 6 638

top_n_blocks <- round(n_blocks * 0.01)
top_n_blocks  # 66


# 2. Share of all street complaints in the 66 busiest blocks 
all_share <- bronx_street |>
  count(block) |>
  slice_max(n, n = top_n_blocks, with_ties = FALSE) |>
  summarise(share = sum(n) / nrow(bronx_street)) |>
  pull(share)

all_share  # 0.097

# PPA_Further_Analysis number 8.1%: top 1% of the 4 997 blocks with >= 5 complaints = 50 blocks.
# Here the top 1% is taken among all 6 638 blocks (66), to match the even-spread 1%.
bronx_street |> count(block) |> slice_max(n, n = 50, with_ties = FALSE) |> summarise(share = sum(n) / nrow(bronx_street))  # 0.081

# 3. Same share for each of the 10 most common offense types
top_offenses <- bronx_street |>
  count(ofns_desc, sort = TRUE) |>
  slice_head(n = 10) |>
  pull(ofns_desc)

concentration <- bronx_street |>
  filter(ofns_desc %in% top_offenses) |>
  count(ofns_desc, block) |>
  group_by(ofns_desc) |>
  mutate(total = sum(n)) |>
  slice_max(n, n = top_n_blocks, with_ties = FALSE) |>
  summarise(total = first(total),
            in_top = sum(n),
            share = in_top / total) |>
  ungroup() |>
  mutate(offense = if_else(ofns_desc %in% names(full_names),
                           full_names[ofns_desc], ofns_desc),
         offense = tools::toTitleCase(tolower(offense)),
         offense = reorder(offense, share),
         highest = share == max(share))

concentration |> arrange(desc(share))

# 4. Figure
p_concentration <- ggplot(concentration, aes(x = share, y = offense)) +
  geom_col(aes(fill = highest), width = 0.7) +
  geom_vline(xintercept = all_share, linetype = "dashed", colour = "grey20") +
  annotate("text", x = all_share, y = 0.6, hjust = -0.05, size = 3.5,
           label = paste0("all street complaints: ", sprintf("%.1f", all_share * 100), "%")) +
  geom_text(aes(label = paste0(sprintf("%.1f", share * 100), "%"),
                hjust = if_else(share < all_share, 1.15, -0.15),
                colour = share < all_share),
            size = 3.5) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none") +
  scale_fill_manual(values = c(`TRUE` = dv_orange, `FALSE` = dv_grey), guide = "none") +
  scale_x_continuous(labels = scales::label_percent(),
                     limits = c(0, max(concentration$share) * 1.12),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Drug complaints are far more concentrated than any other street offense",
       subtitle = paste0("Share of each offense type's Bronx street complaints that falls in its own ",
                         top_n_blocks, " busiest blocks\n(top 1% of ",
                         format(n_blocks, big.mark = " "), " blocks of ~100 m). Dashed line: all street complaints together"),
       x = "Share of the offense type's street complaints", y = NULL,
       caption = "Data: NYPD Complaint Data, NYC Open Data (Bronx street complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.title.position = "plot",
        plot.caption = element_text(hjust = 1),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank())

p_concentration

ggsave("Figures/Article/Street_Offense_Concentration_Bronx.png",
       plot = p_concentration, width = 10, height = 6, dpi = 300, bg = "white")


# 5. Do the busiest blocks stay the same from year to year? 2024 and 2025
top_blocks_year <- function(year, offenses = NULL) {
  d <- filter(bronx_street, report_year == year)
  if (!is.null(offenses)) d <- filter(d, ofns_desc %in% offenses)
  d |> count(block) |> slice_max(n, n = top_n_blocks, with_ties = FALSE)}

# All street complaints, then each of the 10 offense types of the figure
persistence_offenses <- c(list("All street complaints" = NULL),
                          setNames(as.list(top_offenses), top_offenses))

persistence <- bind_rows(lapply(
  persistence_offenses,
  function(off) {
    top_2024 <- top_blocks_year(2024, off)
    top_2025 <- top_blocks_year(2025, off)
    d_2025 <- filter(bronx_street, report_year == 2025)
    if (!is.null(off)) d_2025 <- filter(d_2025, ofns_desc %in% off)
    tibble(blocks_in_both = length(intersect(top_2024$block, top_2025$block)),
           # Share of 2025 complaints on the 66 blocks that were the busiest in 2024
           share_2025_on_2024_top = mean(d_2025$block %in% top_2024$block),
           # Same share on 2025's own busiest blocks (the most any 66 blocks could hold)
           share_2025_on_2025_top = sum(top_2025$n) / nrow(d_2025))
  }), .id = "offense")

persistence |> arrange(desc(blocks_in_both))
# blocks_in_both is out of 66; shares are of 2025 street complaints (2024's top vs 2025's own)
#   All street complaints            45 blocks   8.8% vs  9.9%
#   Vehicle and traffic laws         36         14.4% vs 20.1%
#   Dangerous drugs                  32         29.9% vs 41.3%
#   ...
#   Criminal mischief                 8         3.9%  vs 10.9%
