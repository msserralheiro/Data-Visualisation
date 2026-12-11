# Dashboard design

The views, the controls and what each control changes (updated 10 Dec 2026).

All data: NYPD Complaint Data, complaints reported January 2024 to June 2026, unless a view says otherwise.

## Why the Bronx

**Views.** Two line charts side by side, both for complaints reported 2020-2025 (2026 excluded, its data ends in June):

1. Street complaints per 1,000 residents, by borough, with the Bronx in orange and the other boroughs in grey.
2. Complaints per year in the 6 places with the most complaints (all NYC). Street and subway, the two places the dashboard studies, are in colour, and the other 4 are in grey. Each line is labelled at its end instead of in a legend (Gestalt proximity).

A short list says what each tab shows.

**Controls.** None: this is the overview.

## Streets: which offenses happen on each Bronx block, and when?

**Map.** One circle per ~100 m street block (complaints on `STREET`, blocks with at least 5 complaints of the selected offense). Basemap: OpenStreetMap (addTiles), faded, with the Bronx outlined and everything outside it dimmed. The 2 Bronx subway stations with the most complaints are drawn on top.

**Other views**

1. Under the map: a header line with the block (or precinct, or the whole Bronx), its number of complaints and how many are of the selected offense.
2. Under the map: complaints by hour of the day (0-23), a bar chart. It also shows the 0h / 12h recording artefact.
3. In the left column, under the control panel: top offense types, a sorted horizontal bar chart (top 8, plus the selected offense) with short names (full name on hover). It can be clicked.

**Controls and what each one changes**

| Control | What it changes | Why |
|---------|-----------------|-----|
| Offense (`selectInput`, default "All offenses") | Dot colour = count of that offense on each block. The offense chart highlights it and the hour chart shows that offense only. The menu is ordered from most to least street complaints in the area shown and lists only offenses that put at least one dot on the map. | Answers "where does offense X concentrate?" |
| Click on a bar of the offense chart | Selects that offense in the menu; clicking it again goes back to all offenses. | Faster than the menu: the chart becomes the filter |
| Precinct mini-map (left panel, 12 Bronx precincts) | Clicking a precinct keeps only its blocks on the map and in both charts, and turns it orange; clicking it again goes back to the whole Bronx. | Precincts are the unit of the action plan, and the map shows where each one is |
| Click on a block (map) | Both charts show that block (and the selected offense). Before the first click they show the whole Bronx (or the selected precinct). | Overview first, then details on demand (Week 7) |
| Subway stations checkbox | Shows or hides the 2 stations. | Links the street view to the subway tab |

## Subway: when do subway complaints happen, and at which stations?

**Views**

1. Weekday x hour heatmap of the selected borough's subway complaints (or the whole city's).
2. Below the heatmap, across the full width: the hourly share of complaints. Each of the 5 stations with the most complaints is in light grey, all subway complaints in black, and the selected station in orange on top (as in the Nov 22 interactive subway figure). The axes stay the same for every borough and station, so lines can be compared between choices.
3. In the left column, under the control panel: the 5 stations with the most complaints (bar chart, same axis for every borough, can be clicked).
4. Further down: the ridership figure (`Bronx_Top2_Complaints_vs_Ridership.png`, a static image copied into `Dashboard/www/`): the share of complaints and of MTA entries by hour at the 2 Bronx stations with the most complaints.

**Controls and what each one changes**

| Control | What it changes | Why |
|---------|-----------------|-----|
| Borough (`selectInput`, default Bronx, or "All boroughs") | Heatmap, top 5 stations, hourly share and the station menu. "All boroughs" sums the whole city and uses its 5 stations with the most complaints (borough shown under each name). | Compare the Bronx with the other boroughs and with the city |
| Station (`selectInput`, default "All 5 stations") | Highlights that station's line in orange; "All 5 stations" leaves every line grey | Shows that the busiest stations have their own peaks |
| Click on a station's bar | Selects that station; clicking it again goes back to all 5 stations | The bar chart becomes the filter |

## Victims: at what hours do complaints happen, by victim age group?

**Views**

1. Heatmap of offense x victim age group (8 offenses, 5 age groups): the gap, in percentage points, between the age group's share of complaints in the selected 4-hour window and the share for the other 4 age groups combined. Cells with fewer than 30 complaints are grey and show their count.
2. Hour-by-hour profile of the selected offense and age group against the other 4 age groups, with the window shaded. A warning line appears above it when there are fewer than 30 complaints.
3. A small table: the share of the offense's complaints without a valid victim age.

**Controls and what each one changes**

| Control | What it changes | Why |
|---------|-----------------|-----|
| Precinct (`selectInput`, default "All precincts") and precinct map | All three views use only that precinct; the map shows it in orange. Clicking a precinct on the map selects it; clicking it again goes back to the whole Bronx. | Links victims to the precinct action plan |
| 4-hour window (slider, default 14:00) | Heatmap and the shaded window | Find when each age group is most exposed |
| Offense and victim age group (`selectInput`s, or click a heatmap cell) | Hourly profile and the table | Details on demand |

The heatmap colours use the whole-Bronx scale in every precinct, so a colour always means the same gap.

## Place in the dashboard

One app, `Dashboard/app.R`, run from the project root with `shiny::runApp("Dashboard")`.
Tabs: Why the Bronx, Streets, Subway, Victims.

- `app.R`: the `navbarPage` and one `server()` that calls every tab.
- `common.R`: libraries, colours, caption, `theme_dv`, the Bronx outline and mask.
- `tab_*.R`: one file per tab, with a `*_ui()` and a `*_server()` function.
- Every input and output id starts with its tab (`street_`, `subway_`, `victim_`, `intro_`).
- Paths inside the app are relative to `Dashboard/` (`data/...`); the app reads only the small `.rds` files, made by the `*_Dashboard_Data.R` scripts in `R_Scripts/`. The precinct boundaries (`bronx_precinct_map.rds`, NYC Open Data) are made by `R_Scripts/Victims/DV_Victim_Dashboard_Data.R` and used by the Streets and Victims tabs.
