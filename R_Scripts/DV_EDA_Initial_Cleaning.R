# Data Visualization - Group Project
# NYPD Complaint Data (2020-2026)
# Initial exploration and cleaning checks (data quality, gaps and oddities)

library(dplyr)
library(tidyr)

# Load the data only if it is not already in memory
if (!exists("nypd")) {source("R_Scripts/DV_Data_Loading.R")}


# Borough (the dictionary reports 5 835 NA)
count(nypd, boro_nm, sort = TRUE)

# Coordinates (the dictionary reports 28 NA)
sum(is.na(nypd$latitude))
sum(is.na(nypd$longitude))

# Completed vs attempted, with percentages
nypd |>
  count(crm_atpt_cptd_cd) |>
  mutate(pct = round(n / sum(n) * 100, 2))


# OFFENSE CODE: is there one description per code (ky_cd -> ofns_desc)?
# 1) reference table with one row per offence code and its description
ky_table <- nypd |>
  count(ky_cd, ofns_desc) |>
  arrange(ky_cd)

# 2) codes with more than one description (an empty result means all good)
ky_table |>
  count(ky_cd) |>
  filter(n > 1)
## We have 12 codes with different descriptions

# 3) add the severity level (law_cat_cd)
ky_law <- nypd |>
  count(ky_cd, ofns_desc, law_cat_cd) |>
  arrange(ky_cd)

# Codes that appear with more than one severity level
nypd |> count(ky_cd, law_cat_cd) |> count(ky_cd) |> filter(n > 1)

# Inspect the codes with more than one description
# (12 codes in our data: 116, 120, 124, 125, 126, 343, 345, 361, 363, 364, 675, 677)
problem_codes <- ky_table |>
  count(ky_cd) |>
  filter(n > 1) |>
  pull(ky_cd)

# To see the cases
ky_table |>
  filter(ky_cd %in% problem_codes) |>
  arrange(ky_cd)
# TO LOOK FOR: same text written differently, NA/(null) or really different offences.
# DECISION: one rule per type of problem (not one per code)


# OCCURENCE DATES: impossible and inconsistent values
# old_occurrence = occurred_on before 2020-01-01 (16 630 rows). 
# It mixes genuine late reports with impossible years (e.g. 1015, 1900).

# Years of the old occurrences, to see where plausible dates end
nypd |>
  filter(old_occurrence) |>
  count(year = as.integer(format(occurred_on, "%Y"))) |>
  arrange(year)
# DECISION: where to cut?

# Offences recorded as occurring after being reported
after_report <- nypd |>
  filter(occurred_on > reported_on) |>
  select(cmplnt_num, occurred_on, reported_on, hour, boro_nm, ofns_desc) |>
  mutate(days_after = as.integer(occurred_on - reported_on)) |>
  arrange(desc(days_after))

nrow(after_report)
head(after_report, 20)


# ATTEMPTED vs COMPLETED by report year
# report_year is used (not occurrence year): it has no impossible dates.
# 2026 only goes up to June, so compare proportions, not raw counts.

# DECISION: drop the 161 rows with "(null)" completion status (about 0.005%)?
status_year <- nypd |>
  filter(crm_atpt_cptd_cd != "(null)") |>
  count(report_year, crm_atpt_cptd_cd)

# Share of attempted offences per year
status_year |>
  group_by(report_year) |>
  mutate(pct = round(n / sum(n) * 100, 2)) |>
  filter(crm_atpt_cptd_cd == "ATTEMPTED")


# Most frequent offence types per report year
# Check the offence column for missing values first
count(nypd, ofns_desc, sort = TRUE) |> slice_head(n = 15)

# Pick the most 5 frequent offence types
top_offences <- nypd |>
  count(ofns_desc, sort = TRUE) |>
  slice_head(n = 5) |>
  pull(ofns_desc)

# Complaints per year for those offences
# (2026 is incomplete: exclude it, flag it in the figure, or use another measure)
offence_year <- nypd |>
  filter(ofns_desc %in% top_offences) |>
  count(report_year, ofns_desc)
