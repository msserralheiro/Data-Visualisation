# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Street tab of the dashboard: small tables prepared before the app (Lab 8: count() first)
#
# Run once from the project root; the app only reads the two .rds files it saves.

source("R_Scripts/DV_Bronx_Data.R")

MIN_BLOCK_COUNT <- 5   # same threshold as the C3 map (DV_Street_Offense_Map.R)


## 1. Readable offense names (same as DV_Street_Offense_Map.R)
full_names <- c("CRIMINAL MISCHIEF & RELATED OF" = "CRIMINAL MISCHIEF & RELATED OFFENSES",
                "OFFENSES AGAINST PUBLIC ADMINI" = "OFFENSES AGAINST PUBLIC ADMINISTRATION",
                "OFF. AGNST PUB ORD SENSBLTY &"  = "OFFENSES AGAINST PUBLIC ORDER",
                "HOMICIDE-NEGLIGENT,UNCLASSIFIE" = "HOMICIDE-NEGLIGENT, UNCLASSIFIED",
                "LOITERING/GAMBLING (CARDS, DIC" = "LOITERING/GAMBLING")

bronx_offenses <- bronx_street |>
  mutate(offense = if_else(ofns_desc %in% names(full_names),
                           full_names[ofns_desc], ofns_desc),
         offense = if_else(offense == "(null)" | is.na(offense), "Unknown",
                           tools::toTitleCase(tolower(offense))))


## 2. One row per block
# Precinct of each block = the most common precinct of its complaints
block_precinct <- bronx_offenses |>
  count(block, addr_pct_cd) |>
  group_by(block) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(block, precinct = addr_pct_cd)

# Names of the 10 worst blocks (from Figures/EDA/Street_Top10_Intersections_Bronx.png)
block_names <- data.frame(
  block = c("40.816 -73.918", "40.81 -73.925", "40.862 -73.897",
            "40.838 -73.92", "40.84 -73.918", "40.831 -73.827",
            "40.849 -73.906", "40.869 -73.88", "40.862 -73.891",
            "40.887 -73.847"),
  name  = c("Willis Ave & 3rd Ave", "E 138th St & Alexander Ave", "Grand Concourse",
            "Jerome Ave & E 169th St", "Jerome Ave", "Barkley Ave",
            "Grand Concourse & Monroe Ave", "Mosholu Pkwy", "Webster Ave",
            "E 229th St"))

street_blocks <- bronx_offenses |>
  count(block, block_lat, block_lon, name = "total") |>
  filter(total >= MIN_BLOCK_COUNT) |>          # keep only blocks with a repeated pattern
  left_join(block_precinct, by = "block") |>
  left_join(block_names, by = "block") |>
  mutate(name = if_else(is.na(name),
                        paste0("Block at ", block_lat, ", ", block_lon), name))

nrow(street_blocks) == n_distinct(street_blocks$block)  # TRUE: one row per block
nrow(street_blocks)                                     # blocks on the map
sum(street_blocks$total)                                # complaints on the map


## 3. Complaints per block, offense and hour (only the blocks on the map)
street_counts <- bronx_offenses |>
  filter(block %in% street_blocks$block) |>
  count(block, offense, hour) |>
  left_join(select(street_blocks, block, precinct), by = "block")

sum(street_counts$n) == sum(street_blocks$total)  # TRUE
nrow(street_counts)                               # rows the app filters


## 4. Bronx outline and a mask that dims everything outside it
# Same tract polygons as R_Scripts/EDA/DV_EDA_streets.R (tigris, cartographic boundaries,
# so the outline follows the shoreline). Uses the local tigris cache after the first download.
library(sf)
library(tigris)
options(tigris_use_cache = TRUE)

bronx_outline <- tracts(state = "NY", county = "005", cb = TRUE, class = "sf") |>
  st_transform(crs = 4326) |>
  st_union()

# A box around the Bronx minus the Bronx: drawn half-transparent white over the basemap
bronx_box <- st_as_sfc(st_bbox(c(xmin = -74.25, ymin = 40.55, xmax = -73.50, ymax = 41.10),
                               crs = st_crs(4326)))
bronx_mask <- st_difference(bronx_box, bronx_outline)


## 5. Save for the app
saveRDS(street_blocks, "Dashboard/data/street_blocks.rds")
saveRDS(street_counts, "Dashboard/data/street_counts.rds")
saveRDS(bronx_outline, "Dashboard/data/bronx_outline.rds")
saveRDS(bronx_mask,    "Dashboard/data/bronx_mask.rds")
