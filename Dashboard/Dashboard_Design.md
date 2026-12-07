# Dashboard design

the views, the controls and what each control changes.

## Street tab: which offenses happen on each Bronx block, and when?

**Map.** One circle per ~100 m street block (complaints on `STREET`, reported 
Jan 2024 - Jun 2026, blocks with at least 5 complaints).
Basemap: OpenStreetMap (addTiles), faded, with the Bronx outlined and everything 
outside it dimmed.

**Views below the map**

1. A header line: block name, precinct and number of complaints.
2. Top offense types: a sorted horizontal bar chart.
3. Complaints by hour of the day (0-23): a bar chart. It also shows the 0h / 12h recording artefact.

No severity bar.

**Controls and what each one changes**

| Control | What it changes | Why |
|---------|-----------------|-----|
| Offense (`selectInput`, default "All offenses") 
| Dot colour = count of that offense on each block; only blocks with at least 5 
  complaints of that offense are shown. The offense chart highlights it; the hour 
  chart shows that offense only. 
| Answers "where does offense X concentrate?". The old "most common offense" 
  rule hid blocks where X is high but comes second. |

| Precinct (`selectInput`, "All precincts" or one of the 12) 
| The map and both charts keep the blocks of that precinct. 
| Precincts are the unit of the action plan. |

| Click on a block (map) 
| Both charts show that block (and the selected offense). Before the first click 
  they show the whole Bronx (or the selected precinct). 
| Overview first, then details on demand (Week 7). |

No year filter, unless we want the dashboard to answer the PPA feedback on whether blocks stay hot year after year.

## Place in the dashboard

One app, one tab per strand: Streets, Subway, Victims.
