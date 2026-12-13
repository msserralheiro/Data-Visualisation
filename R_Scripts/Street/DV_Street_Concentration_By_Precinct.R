# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Street offense concentration inside each Bronx precinct, and a check with victim-reported offenses only

if (!exists("bronx_street")) source("R_Scripts/DV_Bronx_Data.R")

library(dplyr)
library(tidyr)

full_names <- c("CRIMINAL MISCHIEF & RELATED OF" = "CRIMINAL MISCHIEF & RELATED OFFENSES")
readable <- function(x) {
  x <- if_else(x %in% names(full_names), full_names[x], x)
  tools::toTitleCase(tolower(x))}

# Bronx street complaints inside the 12 precincts
street_pct <- bronx_street |>
  mutate(precinct = as.character(addr_pct_cd)) |>
  filter(precinct %in% bronx_precincts)
nrow(street_pct) # 108220

# 1. Blocks per precinct and the size of each precinct's top 1%
precinct_blocks <- street_pct |>
  group_by(precinct) |>
  summarise(street_complaints = n(),
            blocks = n_distinct(block),
            .groups = "drop") |>
  mutate(top_blocks = pmax(1, round(blocks * 0.01)))

# 2. Concentration of all street complaints in each precinct's own top 1% 
precinct_all <- street_pct |>
  count(precinct, block) |>
  left_join(precinct_blocks, by = "precinct") |>
  group_by(precinct) |>
  arrange(desc(n), .by_group = TRUE) |>
  filter(row_number() <= top_blocks) |>
  summarise(all_share = sum(n) / first(street_complaints), .groups = "drop")

range(precinct_all$all_share)
# 5.3% to 11.5% of a precinct's street complaints fall in its own top 1% of blocks

# 3. Same share for the 10 most common Bronx street offense types, in each precinct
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
  filter(row_number() <= top_blocks) |>
  summarise(total = first(total),
            in_top = sum(n),
            share = in_top / total,
            .groups = "drop") |>
  left_join(precinct_all, by = "precinct") |>
  mutate(offense = readable(ofns_desc))

# 4. Figure: the concentration chart, one panel per precinct
library(ggplot2)

dv_orange <- "#E8792F"
dv_grey   <- "#9AA3AB"

top_n_blocks <- round(n_distinct(bronx_street$block) * 0.01)   # 66

offense_order <- bronx_street |>
  filter(ofns_desc %in% top_offenses) |>
  count(ofns_desc, block) |>
  group_by(ofns_desc) |>
  mutate(total = sum(n)) |>
  slice_max(n, n = top_n_blocks, with_ties = FALSE) |>
  summarise(share = sum(n) / first(total)) |>
  arrange(share) |>
  pull(ofns_desc) |>
  readable()

fig_data <- concentration_pct |>
  group_by(precinct) |>
  mutate(highest = share == max(share)) |>
  ungroup() |>
  left_join(select(precinct_blocks, precinct, top_blocks), by = "precinct") |>
  mutate(offense = factor(offense, levels = offense_order),
         label = if_else(total < 200, paste0(round(share * 100), "% (n=", total, ")"),
                         paste0(round(share * 100), "%")),
         panel = paste0("Precinct ", precinct, " (top ", top_blocks, " blocks)"),
         panel = factor(panel, levels = unique(panel[order(as.numeric(precinct))])))

ref_lines <- distinct(fig_data, panel, all_share)

p_precinct <- ggplot(fig_data, aes(x = share, y = offense)) +
  geom_col(aes(fill = highest), width = 0.7) +
  geom_vline(data = ref_lines, aes(xintercept = all_share), linetype = "dashed", colour = "grey20") +
  geom_label(aes(label = label), hjust = 0, nudge_x = 0.008, size = 3.4,
             fill = "white", linewidth = 0, label.padding = unit(0.1, "lines")) +
  facet_wrap(~panel, ncol = 4) +
  scale_fill_manual(values = c(`TRUE` = dv_orange, `FALSE` = dv_grey), guide = "none") +
  scale_x_continuous(labels = scales::label_percent(), breaks = c(0, 0.2, 0.4),
                     limits = c(0, 0.6), expand = expansion(mult = c(0, 0))) +
  labs(title = "In 10 of the 12 Bronx precincts, drug complaints are the most concentrated street offense",
       subtitle = paste0("Share of each offense type's street complaints in the precinct that falls in the precinct's busiest 1% of blocks (~100 m) for that offense.\n",
                         "Dashed line: all street complaints of the precinct. Orange: the most concentrated type. n: complaints, shown when under 200 (less stable share)."),
       x = "Share of the offense type's street complaints in the precinct", y = NULL,
       caption = "Data: NYPD Complaint Data, NYC Open Data (Bronx street complaints reported from January 2024 to June 2026)") +
  theme_minimal(base_size = 15) +
  theme(plot.title = element_text(face = "bold"),
        plot.title.position = "plot",
        plot.caption = element_text(hjust = 1),
        strip.text = element_text(face = "bold", hjust = 0),
        panel.spacing.x = unit(1.5, "lines"),
        panel.spacing.y = unit(1, "lines"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank())

p_precinct

ggsave("Figures/EDA/Streets/Street_Offense_Concentration_by_Precinct.png",
       plot = p_precinct, width = 17, height = 12, dpi = 300, bg = "white")


# 5. Check: does the ranking hold with victim-reported offenses only
victim_reported <- c("ROBBERY", "FELONY ASSAULT", "ASSAULT 3 & RELATED OFFENSES",
                     "GRAND LARCENY", "PETIT LARCENY", "GRAND LARCENY OF MOTOR VEHICLE")
# Offenses without an individual victim, which usually come to police attention through officers
no_person_victim <- c("DANGEROUS DRUGS", "VEHICLE AND TRAFFIC LAWS", "DANGEROUS WEAPONS")

ranking <- street_pct |>
  mutate(group = case_when(ofns_desc %in% victim_reported  ~ "victim_reported",
                           ofns_desc %in% no_person_victim ~ "no_person_victim",
                           TRUE                            ~ "other")) |>
  count(precinct, group) |>
  pivot_wider(names_from = group, values_from = n, values_fill = 0) |>
  left_join(select(precinct_blocks, precinct, blocks), by = "precinct") |>
  mutate(all = victim_reported + no_person_victim + other,
         victim_per_block = victim_reported / blocks,
         rank_victim_per_block = min_rank(desc(victim_per_block)),
         rank_all = min_rank(desc(all)),
         rank_victim_reported = min_rank(desc(victim_reported)),
         rank_no_person_victim = min_rank(desc(no_person_victim)),
         no_victim_share = no_person_victim / all) |>
  arrange(rank_all)

ranking |>
  transmute(precinct,
            rank_all,
            rank_victim = rank_victim_reported,
            moved = rank_all - rank_victim_reported,
            rank_per_block = rank_victim_per_block,
            no_victim = scales::percent(no_victim_share, accuracy = 1)) |>
  print(n = Inf)

# Check: How many of the 66 busiest blocks are also among the 66 
# busiest blocks for victim-reported offenses only
top_blocks_by <- function(data) {
  data |> count(block) |> slice_max(n, n = top_n_blocks, with_ties = FALSE) |> pull(block)}

top_all    <- top_blocks_by(bronx_street)
top_victim <- top_blocks_by(filter(bronx_street, ofns_desc %in% victim_reported))

length(intersect(top_all, top_victim))     # 37 of 66: all vs victim-reported
