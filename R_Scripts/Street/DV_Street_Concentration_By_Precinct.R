# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Street offense concentration per Bronx precinct, with the subway and victim
# numbers of each precinct
#
# Same measure as DV_Street_Offense_Concentration.R, computed inside each precinct:
# for each offense type, the share of its street complaints in the precinct that
# falls in its own busiest 1% of the precinct's blocks (at least 1 block).
#
# Output: Figures/Article/Street_Offense_Concentration_by_Precinct.png
#         Documents/Precinct_Summary/Precinct_Summary.csv
#         Documents/Precinct_Summary/Precinct_Offense_Concentration.csv
# Run from the project root.

if (!exists("bronx_street")) source("R_Scripts/DV_Bronx_Data.R")

library(dplyr)
library(tidyr)
library(ggplot2)

dv_orange <- "#E8792F"
dv_grey   <- "#9AA3AB"

full_names <- c("CRIMINAL MISCHIEF & RELATED OF" = "CRIMINAL MISCHIEF & RELATED OFFENSES")
readable <- function(x) {
  x <- if_else(x %in% names(full_names), full_names[x], x)
  tools::toTitleCase(tolower(x))
}

# Bronx street complaints inside the 12 precincts (bronx_precincts from DV_Bronx_Data.R)
street_pct <- bronx_street |>
  mutate(precinct = as.character(addr_pct_cd)) |>
  filter(precinct %in% bronx_precincts)

nrow(street_pct)  # all of bronx_street, since step 6 of DV_Bronx_Data.R keeps only these precincts


## 1. Blocks per precinct and the size of each precinct's top 1%
# A block is counted in the precinct of its complaints (a few blocks on a boundary
# have complaints in 2 precincts and count in both)
precinct_blocks <- street_pct |>
  group_by(precinct) |>
  summarise(street_complaints = n(),
            blocks = n_distinct(block),
            .groups = "drop") |>
  mutate(top_blocks = pmax(1, round(blocks * 0.01)))

precinct_blocks


## 2. Concentration of all street complaints in each precinct's own top 1% (the reference)
precinct_all <- street_pct |>
  count(precinct, block) |>
  left_join(precinct_blocks, by = "precinct") |>
  group_by(precinct) |>
  arrange(desc(n), .by_group = TRUE) |>
  filter(row_number() <= top_blocks) |>                    # the precinct's busiest blocks
  summarise(all_share = sum(n) / first(street_complaints), .groups = "drop")


## 3. Same share for the 10 most common Bronx street offense types, in each precinct
top_offenses <- bronx_street |>
  count(ofns_desc, sort = TRUE) |>
  slice_head(n = 10) |>
  pull(ofns_desc)

concentration_pct <- street_pct |>
  filter(ofns_desc %in% top_offenses) |>
  count(precinct, ofns_desc, block) |>
  left_join(select(precinct_blocks, precinct, top_blocks), by = "precinct") |>
  group_by(precinct, ofns_desc) |>
  mutate(total = sum(n)) |>
  arrange(desc(n), .by_group = TRUE) |>
  filter(row_number() <= top_blocks) |>                    # the offense's busiest blocks in the precinct
  summarise(total = first(total),
            in_top = sum(n),
            share = in_top / total,
            .groups = "drop") |>
  left_join(precinct_all, by = "precinct") |>
  mutate(offense = readable(ofns_desc))

# Check: every precinct has the 10 offense types
count(concentration_pct, precinct)  # 10 each


## 4. Subway complaints per precinct (bronx_subway from DV_Bronx_Data.R)
# A station belongs to the precinct where most of its complaints are recorded
station_precinct <- bronx_subway |>
  mutate(precinct = as.character(addr_pct_cd)) |>
  count(station_name, precinct) |>
  group_by(station_name) |>
  mutate(station_total = sum(n)) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(station_name, precinct, station_total)

subway_pct <- station_precinct |>
  group_by(precinct) |>
  arrange(desc(station_total), .by_group = TRUE) |>
  summarise(subway_stations = n(),
            subway_complaints = sum(station_total),
            top_station = readable(first(station_name)),
            top_station_complaints = first(station_total),
            .groups = "drop")

sum(subway_pct$subway_complaints) == nrow(bronx_subway)  # TRUE


## 5. Victims per precinct (the 8 offenses of the victim analysis, valid victim age)
# Same rows as Dashboard/data/victim_hourly.rds (DV_Victim_Dashboard_Data.R)
offense8 <- c("SEX CRIMES", "RAPE", "ASSAULT 3 & RELATED OFFENSES", "FELONY ASSAULT",
              "ROBBERY", "GRAND LARCENY", "PETIT LARCENY", "HARRASSMENT 2")

victims_pct <- bronx |>
  mutate(precinct = as.character(addr_pct_cd)) |>
  filter(precinct %in% bronx_precincts,
         ofns_desc %in% offense8,
         vic_age_group %in% age_groups,
         hour %in% 0:23) |>
  group_by(precinct) |>
  summarise(victim_complaints = n(),
            victims_under18 = sum(vic_age_group == "<18"),
            victims_65plus = sum(vic_age_group == "65+"),
            under18_14_to_17 = sum(vic_age_group == "<18" & hour %in% 14:17),
            .groups = "drop") |>
  mutate(share_under18 = victims_under18 / victim_complaints,
         share_65plus = victims_65plus / victim_complaints,
         share_under18_in_14_to_17 = under18_14_to_17 / victims_under18)


## 6. One row per precinct
most_concentrated <- concentration_pct |>
  group_by(precinct) |>
  slice_max(share, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(precinct, most_concentrated_offense = offense, its_share = share)

top_street_offense <- street_pct |>
  count(precinct, ofns_desc) |>
  group_by(precinct) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  transmute(precinct, top_street_offense = readable(ofns_desc), top_street_offense_n = n)

precinct_summary <- precinct_blocks |>
  left_join(precinct_all, by = "precinct") |>
  left_join(top_street_offense, by = "precinct") |>
  left_join(most_concentrated, by = "precinct") |>
  left_join(subway_pct, by = "precinct") |>
  left_join(victims_pct, by = "precinct") |>
  mutate(share_of_bronx_street = street_complaints / sum(street_complaints),
         subway_stations = coalesce(subway_stations, 0L),
         subway_complaints = coalesce(subway_complaints, 0L)) |>
  arrange(as.numeric(precinct))

precinct_summary |> print(width = Inf)

write.csv(precinct_summary, "Documents/Precinct_Summary/Precinct_Summary.csv", row.names = FALSE)
write.csv(select(concentration_pct, precinct, offense, total, in_top, share, all_share),
          "Documents/Precinct_Summary/Precinct_Offense_Concentration.csv", row.names = FALSE)


## 7. Figure: the concentration chart of DV_Street_Offense_Concentration.R, one panel per precinct
# Offenses in the same order in every panel (Bronx order, from the Bronx-wide chart)
offense_order <- bronx_street |>
  filter(ofns_desc %in% top_offenses) |>
  count(ofns_desc, block) |>
  group_by(ofns_desc) |>
  mutate(total = sum(n)) |>
  slice_max(n, n = round(n_distinct(bronx_street$block) * 0.01), with_ties = FALSE) |>
  summarise(share = sum(n) / first(total)) |>
  arrange(share) |>
  pull(ofns_desc) |>
  readable()

fig_data <- concentration_pct |>
  group_by(precinct) |>
  mutate(highest = share == max(share)) |>
  ungroup() |>
  left_join(select(precinct_blocks, precinct, blocks, top_blocks), by = "precinct") |>
  mutate(offense = factor(offense, levels = offense_order),
         panel = paste0("Precinct ", precinct, " (top ", top_blocks, " of ", blocks, " blocks)"),
         panel = factor(panel, levels = unique(panel[order(as.numeric(precinct))])))

ref_lines <- distinct(fig_data, panel, all_share)

p_precinct <- ggplot(fig_data, aes(x = share, y = offense)) +
  geom_col(aes(fill = highest), width = 0.7) +
  geom_vline(data = ref_lines, aes(xintercept = all_share), linetype = "dashed", colour = "grey20") +
  # Label: share and, in brackets, the number of complaints it is based on
  geom_text(aes(label = paste0(sprintf("%.0f%%", share * 100), " (", total, ")")),
            hjust = -0.1, size = 2.4) +
  facet_wrap(~panel, ncol = 4) +
  scale_fill_manual(values = c(`TRUE` = dv_orange, `FALSE` = dv_grey), guide = "none") +
  scale_x_continuous(labels = scales::label_percent(),
                     expand = expansion(mult = c(0, 0.45))) +
  labs(title = "In 10 of the 12 Bronx precincts, drug complaints are the most concentrated street offense",
       subtitle = paste0("Share of each offense type's street complaints in the precinct that falls in its own ",
                         "busiest 1% of the precinct's blocks (~100 m).\n",
                         "Dashed line: all street complaints of the precinct together. Orange: the most concentrated type in the precinct.\n",
                         "In brackets: the offense type's street complaints in the precinct (small numbers give unstable shares)."),
       x = "Share of the offense type's street complaints in the precinct", y = NULL,
       caption = "Data: NYPD Complaint Data, NYC Open Data (Bronx street complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"),
        plot.title.position = "plot",
        plot.caption = element_text(hjust = 1),
        strip.text = element_text(face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank())

p_precinct

ggsave("Figures/Article/Street_Offense_Concentration_by_Precinct.png",
       plot = p_precinct, width = 14, height = 10, dpi = 300, bg = "white")


## 8. Check: does the ranking hold with victim-reported offenses only?
# Traffic and drug offenses are mostly recorded when police are present, so their
# counts also reflect where police patrol. Robbery, assault, larceny and car theft
# are mostly reported by victims.
victim_reported <- c("ROBBERY", "FELONY ASSAULT", "ASSAULT 3 & RELATED OFFENSES",
                     "GRAND LARCENY", "PETIT LARCENY", "GRAND LARCENY OF MOTOR VEHICLE")
police_initiated <- c("DANGEROUS DRUGS", "VEHICLE AND TRAFFIC LAWS", "DANGEROUS WEAPONS")

ranking <- street_pct |>
  mutate(group = case_when(ofns_desc %in% victim_reported  ~ "victim_reported",
                           ofns_desc %in% police_initiated ~ "police_initiated",
                           TRUE                            ~ "other")) |>
  count(precinct, group) |>
  pivot_wider(names_from = group, values_from = n, values_fill = 0) |>
  left_join(select(precinct_blocks, precinct, blocks), by = "precinct") |>
  mutate(all = victim_reported + police_initiated + other,
         # Per block: larger precincts have more blocks, so raw counts favour them
         victim_per_block = victim_reported / blocks,
         rank_victim_per_block = min_rank(desc(victim_per_block)),
         rank_all = min_rank(desc(all)),
         rank_victim_reported = min_rank(desc(victim_reported)),
         rank_police_initiated = min_rank(desc(police_initiated)),
         police_share = police_initiated / all) |>
  arrange(rank_all)

ranking |> select(precinct, all, rank_all, victim_reported, rank_victim_reported,
                  victim_per_block, rank_victim_per_block,
                  police_initiated, rank_police_initiated, police_share)

# Agreement between the rankings (Spearman correlation, 12 precincts)
cor(ranking$rank_all, ranking$rank_victim_reported, method = "spearman")
cor(ranking$rank_police_initiated, ranking$rank_victim_reported, method = "spearman")

# Same check at block level: how many of the 66 busiest blocks (all offenses)
# are also among the 66 busiest blocks for victim-reported offenses only?
top_blocks_by <- function(data) {
  data |> count(block) |> slice_max(n, n = top_n_blocks, with_ties = FALSE) |> pull(block)
}
top_n_blocks <- round(n_distinct(bronx_street$block) * 0.01)   # 66, as in DV_Street_Offense_Concentration.R

top_all    <- top_blocks_by(bronx_street)
top_victim <- top_blocks_by(filter(bronx_street, ofns_desc %in% victim_reported))
top_police <- top_blocks_by(filter(bronx_street, ofns_desc %in% police_initiated))

length(intersect(top_all, top_victim))     # of 66
length(intersect(top_police, top_victim))  # of 66

write.csv(ranking, "Documents/Precinct_Summary/Precinct_Ranking_Victim_vs_Police.csv", row.names = FALSE)
