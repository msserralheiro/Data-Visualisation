# Dashboard design

Run from the project root: `shiny::runApp("Dashboard")`. 
Data: NYPD Complaint Data, complaints reported January 2024 to June 2026, unless a view says otherwise.

## Look

| Element | Design | Why |
|---------|--------|-----|
| Page | navy bar, light grey background, one tab per question | Frames the white cards (common region) |
| Cards | Navy header with the card's question, expand button (full screen) | Every view has the same frame; dense views can be read in detail |
| Colours | Orange = selection or the Bronx, grey = context, blue = plain counts | One colour means the same thing on every tab |
| Chart titles | Page text above the chart | They wrap instead of being cut off |
| Maps | Zoom only with +/-, never further out than the Bronx or past street level; small precinct maps locked | Scrolling never zooms a map by accident |

## Tabs

**Overview.** 
Tile: Street complaints per 1,000 residents
"What each tab shows" with links to the tabs
Borough and Places line charts (2020-2025)
Precinct map coloured by all street complaints recorded in each precinct. 
The tile, the links and a precinct click open the tab with the details (a precinct opens Streets with that precinct selected).

**Streets.** 
Block map (~100 m blocks with at least 5 complaints of the selected offense, same colour classes for every offense)
Top-8 offense bar chart and hourly chart. 
Controls: offense menu (only offenses with dots), click a bar (selects the offense), click a block (charts show that block), precinct mini-map (filters everything), checkbox for the 2 Bronx subway stations with the most complaints.

**Subway.** 
Top-5 stations bar chart
Weekday x hour heatmap 
Hourly share of each station against all subway complaints (with "All boroughs" and "All 5 stations": the top 5 stations of every borough, 20 lines; the bar chart keeps the city's top 5)
Ridership figure 
Controls: borough (or "All boroughs"), station menu, click a station's bar.

**Victims.** 
Offense x age group heatmap of the gap (percentage points) for the selected 4-hour window
Hourly profile of the selected offense and age group against the other 4 groups
Cells with fewer than 30 complaints are grey
Controls: precinct menu and map, 4-hour window slider, offense and age group menus (or click a cell), "All 8 offenses" and "All age groups".

## Files

- `app.R`: the page and one `server()`; holds the precinct shared by Overview and Streets (`street_precinct`).
- `common.R`: libraries, colours, caption, theme, card and map helpers.
- `tab_*.R`: one file per tab (`*_ui()` and `*_server()`); every input and output id starts with its tab name.
- `data/`: `.rds` files made by the `*_Dashboard_Data.R` scripts in `R_Scripts/`; `www/`: the ridership image.
