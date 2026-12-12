# Dashboard design

The views, the controls and what each control changes in the dashboard (`Dashboard/`, updated 12 Dec 2026).

All data: NYPD Complaint Data, complaints reported January 2024 to June 2026, unless a view says otherwise.

## Look and layout

The dashboard has one page per question, every view in its own card, and an overview of the tabs at the top of the first page.

| Element | Design | Why |
|---------|--------|-----|
| Page | `bslib::page_navbar` with a navy bar (`#1B2A4A`) and white tab names; light grey background (`#EEF1F4`) | The bar and background frame the white cards, so each view reads as one unit (Gestalt common region) |
| Cards | White, no border, a light shadow and a navy header bar with the title in capitals (`dv_card()` in `common.R`) | Every view has the same frame and its question in the header, so the reader knows what each card answers before reading the chart |
| Expand button | Every card has one (bottom right, `full_screen = TRUE`) that opens it full screen | Dense views (the street map, the victim heatmap) can be read in detail without making the page longer |
| Sidebars | Streets, Subway and Victims put their controls in a sidebar (340 px) that can be collapsed with its arrow | Controls stay together on the left; collapsing the sidebar gives the charts the full width |
| Colours | Orange (`#E8792F`) for the selection or the Bronx, grey (`#9AA3AB`) for the context, blue (`#2E75B6`) for plain counts, navy for the frame | One colour always means the same thing on every tab: orange = "what you picked" |
| Scrolling | `fillable = FALSE`: pages scroll and each card keeps its own height | Charts keep a readable size on small screens instead of being squeezed to fit |
| Chart titles | Written as page text above each chart (`dv_chart_title()` in `common.R`), not inside the plot | They wrap when the window gets narrow instead of being cut off |
| Maps | No zoom with the mouse wheel or trackpad, only with the +/- buttons (`dv_map_options()`); no further out than the whole Bronx (`dv_bronx_min_zoom()`), no further in than street level (zoom 17), and no panning away from the Bronx. The small precinct maps in the sidebars are locked: no zoom and no drag, only clicks. Tooltips are short, on separate lines. | Scrolling the page never zooms a map by accident, and the reader cannot get lost on a world map |

## Overview: why the Bronx, at a glance

The tile, the tab names in the text and every precinct on the map open the tab with the details.

**Top row.** One `value_box` tile (3 of 12 columns): street complaints per 1,000 residents, Bronx, 2025, with its rank among the 5 boroughs; clicking it opens Streets. Beside it (9 columns), the card "What each tab shows": one line per tab, where the tab name (Streets, Subway, Victims) is a link that opens the tab, and the data note with the reporting period of every view.

**Views**

1. Street complaints per 1,000 residents, by borough, 2020-2025: a line chart with the Bronx in orange and the other boroughs in grey, each line labelled at its end.
2. The 6 places with the most complaints, all NYC, 2020-2025: street and subway in colour, the other 4 in grey, each line labelled at its end instead of in a legend (labels pushed apart where lines end close together).
3. Bronx street complaints by precinct: a map of the 12 precincts, darker navy = more street complaints, with the precinct number on each one and a legend. It can be clicked.

Views 1 and 2 are stacked on the left (5 of 12 columns) beside the map (7 columns), so the map is as tall as the two charts together. The offense bar chart was removed from the Overview (12 Dec): the Streets tab already has it.

**Reporting periods (data note).** Borough and place charts and the tile: complaints reported 2020-2025 (2026 left out because its data ends in June); population: 2020 US Census. Precinct map and the Streets, Subway and Victims tabs: complaints reported January 2024 to June 2026.

**Controls and what each one changes**

| Control | What it changes | Why |
|---------|-----------------|-----|
| Click on the tile | Opens Streets | The tile is an entry point to the street question |
| Click on a tab name in "What each tab shows" | Opens that tab | The text that explains a tab also leads to it |
| Click on a precinct (map) | Opens Streets with that precinct selected | Precincts are the unit of the action plan |

## Streets: which offenses happen on each Bronx block, and when?

**Sidebar.** Offense menu, subway stations checkbox, the precinct mini-map (12 precincts) and short help.

**Views**

1. Above the cards: a header line with the block (or precinct, or the whole Bronx), its number of complaints and how many are of the selected offense.
2. The map (8 of 12 columns): one circle per ~100 m street block (complaints on `STREET`, blocks with at least 5 complaints of the selected offense). Basemap: OpenStreetMap, faded, with the Bronx outlined and everything outside it dimmed. The 2 Bronx subway stations with the most complaints are drawn on top in blue.
3. Beside the map (4 columns, same height): top offense types, a sorted horizontal bar chart (top 8, plus the selected offense) with short names (full name on hover). It can be clicked. Its labels wrap at a fixed width and its margins are fixed, so the chart stays in place inside its card when the offense or precinct changes.
4. Under both, across the full width: complaints by hour of the day (0-23), a bar chart. Its caption notes the 0h / 12h recording artefact.

**Controls and what each one changes**

| Control | What it changes | Why |
|---------|-----------------|-----|
| Offense (`selectInput`, default "All offenses") | Dot colour = count of that offense on each block. The offense chart highlights it and the hour chart shows that offense only. The menu is ordered from most to least street complaints in the area shown and lists only offenses that put at least one dot on the map. | Answers "where does offense X concentrate?" |
| Click on a bar of the offense chart | Selects that offense; clicking it again goes back to all offenses. An offense with no dots gives a short message instead. | The chart becomes the filter |
| Precinct mini-map (sidebar) | Clicking a precinct keeps only its blocks on the map and in both charts, and turns it orange; clicking it again goes back to the whole Bronx. The Overview map sets the same precinct. | Precincts are the unit of the action plan |
| Click on a block (map) | Both charts show that block (and the selected offense). Before the first click they show the whole Bronx (or the selected precinct). | Overview first, then details on demand (Week 7) |
| Subway stations checkbox | Shows or hides the 2 stations and their legend | Links the street view to the subway tab |

The dot colours use the same classes for every offense and precinct, so a colour always means the same count.

## Subway: when do subway complaints happen, and at which stations?

**Sidebar.** Borough and station menus, and short help.

**Views**

1. Top 5 stations (5 of 12 columns): the 5 stations with the most complaints, a bar chart with the same axis for every borough. It can be clicked. Station names wrap at a fixed width (at most 2 lines, plus the borough with "All boroughs") and the margins are fixed, so the chart stays in place inside its card when the borough changes.
2. Beside it (7 columns, same height): weekday x hour heatmap of the selected borough's subway complaints (or the whole city's).
3. Across the full width: the hourly share of complaints. Each of the 5 stations in light grey, all subway complaints in black, and the selected station in orange on top. The axes stay the same for every borough and station, so lines can be compared between choices.
4. Last card: the ridership figure (`Bronx_Top2_Complaints_vs_Ridership.png`, a static image): the share of complaints and of MTA entries by hour at the 2 Bronx stations with the most complaints. The card header asks the question it answers: does ridership explain the afternoon peak?

**Controls and what each one changes**

| Control | What it changes | Why |
|---------|-----------------|-----|
| Borough (`selectInput`, default Bronx, or "All boroughs") | Heatmap, top 5 stations, hourly share and the station menu. "All boroughs" sums the whole city and uses its 5 stations with the most complaints (borough shown under each name). | Compare the Bronx with the other boroughs and with the city |
| Station (`selectInput`, default "All 5 stations") | Highlights that station's line in orange; "All 5 stations" leaves every line grey | Shows that the busiest stations have their own peaks |
| Click on a station's bar | Selects that station; clicking it again goes back to all 5 stations | The bar chart becomes the filter |

## Victims: at what hours do complaints happen, by victim age group?

**Sidebar.** Precinct menu and map (legend at the top right, outside the Bronx; tooltips: precinct, % of the Bronx, complaints), the 4-hour window slider, offense and age group menus, short help (it says that only Bronx complaints with a valid victim age and victim sex coded as M or F are included), and the small table with the share of the offense's complaints without a valid victim age.

**Views**

1. Heatmap of offense x victim age group (8 offenses, 5 age groups): the gap, in percentage points, between the age group's share of complaints in the selected 4-hour window and the share for the other 4 age groups combined. Blue = less than the others, orange = more. Cells with fewer than 30 complaints are grey and show their count; a note right under the heatmap explains the grey cells and says that percentages based on small counts should be interpreted with caution.
2. A warning line between the two cards when the selected offense and age group have fewer than 30 complaints.
3. Hour-by-hour profile of the selected offense and age group (orange) against the other 4 age groups (grey), with the window shaded and the gap between the lines filled.

**Controls and what each one changes**

| Control | What it changes | Why |
|---------|-----------------|-----|
| Precinct (`selectInput`, default "All precincts") and precinct map | All views use only that precinct; the map shows it in orange. Clicking a precinct on the map selects it; clicking it again goes back to the whole Bronx. | Links victims to the precinct action plan |
| 4-hour window (slider, default 14:00) | Heatmap and the shaded window | Find when each age group is most exposed |
| Offense and victim age group (`selectInput`s, or click a heatmap cell) | Hourly profile, precinct map, warning and the table | Details on demand |
| "All 8 offenses" (offense menu) | The 8 offenses added up: a top row "All 8 offenses" on the heatmap, and the profile, map and table for all 8 together (the table's share without a valid age is weighted by complaints) | See the age pattern across all victim offenses at once |
| "All age groups" (age group menu) | The profile becomes one blue line, the hourly share of every victim's complaints (no gap: there is no other group to compare with); the map shows each precinct's share of all victims' complaints. The heatmap stays by age group. | See when the offense happens, whoever the victim |

The heatmap colours use the whole-Bronx scale in every precinct, so a colour always means the same gap.

## Links between tabs

| From | To | What it sets |
|------|----|--------------|
| Overview tile | Streets | Opens the tab |
| Overview "What each tab shows" links | Streets, Subway or Victims | Opens the tab |
| Overview precinct map | Streets | The precinct |

The Streets precinct is one shared value (`street_precinct`, a `reactiveVal` made in `app.R`), so the Overview map and the Streets mini-map always agree.

## Place in the project

One app, `Dashboard/app.R`, run from the project root with `shiny::runApp("Dashboard")`.
Tabs: Overview, Streets, Subway, Victims.

- `app.R`: the `page_navbar` and one `server()` that calls every tab and holds the shared precinct.
- `common.R`: libraries, data folder, colours, caption, `theme_dv`, the Bronx outline and mask, the bslib theme, the card style, `dv_card()`, `dv_chart_title()` and the map limits (`dv_map_options()`, `dv_bronx_min_zoom()`).
- `tab_*.R`: one file per tab, with a `*_ui()` and a `*_server()` function.
- Every input and output id starts with its tab (`overview_`, `street_`, `subway_`, `victim_`).
- Data: the `.rds` files in `data/` (`data_dir` in `common.R`), made by the `*_Dashboard_Data.R` scripts in `R_Scripts/`. The ridership image is in `www/` (served as `img/`).
