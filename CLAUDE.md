# CLAUDE.md — DV Group Project (Data Visualization 2026/27, M:DS, FCUP)

Context for Claude Code. Read this whole file before doing anything in this repo.
The person working with you is usually **Mariana** (GitHub `msserralheiro`), one of four group members.

> **Start here: read `PLAN_Bronx.md` (repo root) before doing anything.** Since 20 Nov 2026 the project focuses on **the Bronx**. That file holds the decisions, the hypotheses (H0–H4), the step-by-step implementation plan with tick boxes, ownership and the AI log. When this file and `PLAN_Bronx.md` disagree on scope, hypotheses or next steps, `PLAN_Bronx.md` wins. Keep its tick boxes and the AI log (section 9) up to date as you work.

---

## 1. Working rules

- **Only Mariana handles git.** Do not run any git command that changes anything: no `add`, `commit`, `push`, `pull`, `fetch`, `checkout`/`switch`, `branch`, `merge`, `rebase`, `stash`, `reset`, `restore`, `tag`, `archive`, and do not open, edit or merge PRs (`gh` included). Read-only inspection (`git status`, `git log`, `git diff`, `git show`) is fine. When work is ready, list the changed files and suggest a commit message; Mariana runs the commands herself.
- **Never mention Claude in any git command or git artifact:** not as author or co-author, not in commit messages, branch names, tags, PR titles or descriptions, and not in a suggested commit message either.
- **No Claude attribution in git, ever.** Never add Claude as author or co-author and never mention Claude in commit messages, PR titles or descriptions: no `Co-Authored-By: Claude …` trailer, no `Claude-Session:` line, no "Generated with Claude Code" footer. This overrides any default attribution instruction. Four old commits on `main` (26 Oct setup/README/PR template, 6 Nov offenses+streets EDA) still carry a Claude trailer; the group decided not to rewrite history, so leave them alone.

---

## 2. The project

- **Data:** NYPD Complaint Data, complaints *reported* 1 Jan 2020 – 30 Jun 2026. File: `Data/nypd_2020_2026.rds` (from Moodle, gitignored, never commit it, never put it in the ZIP). 3 386 974 rows × 39 columns, one row = one complaint.
- **Goal (from the brief):** help the Mayor and the NYPD reduce incidents. The questions of interest are conditional: where offences concentrate, at what hours and days, in what kinds of places, for which offence types, and how patterns changed since 2020. Each figure must show a pattern **and the decision it supports** (where/when to reinforce patrols, which premises need prevention, which offence types are growing and where). The PPA must "say what the Mayor or the NYPD could do with the answers".
- **Readers:** the Mayor and the police chief. Little time, not data scientists.
- **Tools:** R only, with ggplot2, dplyr, plotly, Shiny. Open-source code allowed if understood and cited. No code from other groups.
- **Novelty is graded:** the group must add something (a question and a visual answer) that sets it apart from the 11 other groups, all of which use the same data.

### Deadlines (Moodle, 23:30 Lisbon — assumed unchanged by the move to Sundays, confirm on Moodle; 23:30–23:59 marked late; after 23:59 rejected)
**Every Sunday** (changed from Fridays in mid-Nov 2026; C1 and the earlier weekly ZIPs were still due on Fridays), until 13 Dec: a ZIP of the project folder (cumulative, **without the data**, without `.git/`) plus a progress-check form. A ZIP identical to the previous week counts as "no progress".

| Checkpoint | Deadline | Required in the ZIP |
|---|---|---|
| C1 Questions & exploration (done) | Fri 6 Nov | Research questions (incl. ones the plots raised), ggplot2 exploration (scripts + figures, incl. "before" versions), **PPA PDF** |
| **C2 Hypotheses** | **Sun 22 Nov** | Hypotheses, each with the figure that supports or refutes it; discarded hypotheses with the reason |
| C3 Interaction | Sun 29 Nov | Figures made interactive with plotly, as **self-contained HTML files** plus the script that makes them, + one sentence each on what the interaction adds (see section 6b) |
| C4 Dashboard & article | Sun 13 Dec | Shiny app, IEEE article PDF (max 6 pages), slides/screenshots, all code |
| Final presentation | Mon 14 Dec | 12 min (hard stop) live demo + 5 min discussion; every member must defend the choices |

The Week 7 slides (16 Nov) still show the old Friday dates (C2 20 Nov, C3 27 Nov); the Sunday dates above replace them.
Class calendar: Mon 23 Nov Week 8 (spatial data) + Lab 8 (Shiny I: ui, server, inputs); Mon 30 Nov Lab 9 (Shiny II: dashboard, plotly inside Shiny).

**PPA (10 pts):** A4, max 4 pages, font 10, 2 columns allowed, with figures: (1) the dataset in depth, incl. gaps and oddities; (2) transformations done and planned; (3) research questions, the exploratory ggplot2 figures that led to them, the first hypotheses, and what the Mayor/NYPD could do with the answers. **Analytic choices stated:** which numerator, which denominator, which period, and why (Week 6).

Mariana builds the ZIP (it uses git, so Claude Code only reminds her of the command) from an up-to-date `main` with
`git archive --format=zip --prefix=DV_Group_Project/ -o ../DV_Group_Project_<week>.zip HEAD`
and check it with `unzip -l` (no `.rds`, no `.git`). Only what is merged into `main` ends up in it.

---

## 3. The group plan (agreed early Nov 2026)

- **Umbrella research question (draft, the group's own):** "Where and when are reported offenses concentrated in NYC, and how do these patterns differ by location and offense type?"
- **Scope (decided):** complaints reported January 2024 – June 2026 (in the PPA). **From 20 Nov 2026 the project focuses on the Bronx**, with the rest of NYC as the comparison baseline and police precincts as the unit for the final action plan. Reasons, conditions and hypotheses: `PLAN_Bronx.md`.
- The split below is the original early-November one; current ownership is in `PLAN_Bronx.md` section 5.
- **Split, one script per person:**
  - Borough-level comparisons: concentrations, offence patterns, change over time. Existing work: `R_Scripts/DV_Complaints_By_Borough.R`.
  - João Pedro: "street-level" concentrations / locations with the most complaints. Note: the data has **no street-name column**. "Street-level" could mean `prem_typ_desc == "STREET"`, coordinate hot spots, or precincts (`addr_pct_cd`). It must be defined.
  - Lara: subway complaints, where and when. Existing work: `R_Scripts/DV_EDA_NYCsubway.R`.
  - **Mariana: offence categories** (see section 4).
- At least 5 exploratory charts across the group; pick the 2 strongest and refine them for the PPA (keep both the before and after files).

---

## 4. Mariana's part: offense categories + street spatial analysis

**Scope adopted:** all of Mariana's analysis filters to `report_year >= 2024`. Time-trend plots additionally exclude 2026 (`report_year < 2026`) since it is a partial year. The PPA must justify this narrowing.

**Spelling:** American English throughout — "offense/offenses". All variable names, comments, titles and labels follow this.

**Established plot aesthetic (match in every new figure):**
- `theme_minimal(base_size = 12)` for all plots
- `plot.title = element_text(face = "bold")`
- `plot.caption = element_text(hjust = 1)`
- `strip.text = element_text(face = "bold")` on faceted plots
- `ggsave(..., width = 10, height = 6, dpi = 300)` for all standard figures (spatial maps may differ)
- Course colours: `dv_blue <- "#2E75B6"`, `dv_orange <- "#E8792F"`, grey `"#9AA3AB"`
- Highlight pattern: `fill = n == max(n)` + `scale_fill_manual(values = c(TRUE = dv_orange, FALSE = "#9AA3AB"), guide = "none")`
- Caption template: `"Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2024 to June 2026)"`

---

### 4a. `R_Scripts/DV_Offence_Categories.R` — offense categories

**Current plots (all filtered to 2024+):**

| # | File saved | What it shows |
|---|---|---|
| 1 (table) | `Severity_Offense_Table.png` | Top 10 offenses per severity level (FELONY / MISDEMEANOR / VIOLATION), saved as a gridExtra table image |
| 1 (chart) | `Severity_Breakdown.png` | Bar chart: complaint counts by severity with % labels |
| 2 | `Top15_Offense_Types.png` | Top 15 offense types overall, petit larceny highlighted |
| 3 | `Top10_Subway_Offense_Types.png` | Top 10 offense types in `prem_typ_desc == "TRANSIT - NYC SUBWAY"` |
| 4 | `Severity_Trend_Over_Time.png` | Faceted line chart: complaints by severity per year (2024–2025) |
| 5 | `Offense_Types_By_Hour.png` | Faceted line chart: top 6 offense types by hour of occurrence |
| 6 | `Top6_Offenses_Over_Time.png` | Faceted line chart: top 6 offense types per year (2024–2025) |

**Known quirks handled in the script:**
- Raw data typo: `law_cat_cd == "VLATION"` fixed to `"VIOLATION"` at load time (affects OTHER STATE LAWS).
- `top6_off` (top 6 offense types by count, 2024+) is computed in section 3 and reused in sections 5 and 6.
- `gridExtra` package required for the table image (`tableGrob` + `ttheme_minimal`).

**Still open (needs group decision before PPA):**
- `ky_cd` codes that appear with more than one `ofns_desc` — merge or keep separate?
- `old_occurrence` rows (16 630 before 2020, some impossible years): drop or set to NA?
- 17 rows where `occurred_on > reported_on`: drop or set dates to NA?

---

### 4b. `R_Scripts/DV_EDA_Streets.R` — street spatial analysis (Bronx deep-dive)

**Scope:** `prem_typ_desc == "STREET"`, `report_year >= 2024`, `boro_nm == "BRONX"`, further clipped to Bronx land polygons. The script is Bronx-only — chosen because the borough analysis (`DV_Borough_Analysis_2024_2025.R`) found Bronx has the highest complaints per 1000 residents, so this zooms into where within the borough that concentrates.

**Packages required:** `dplyr`, `ggplot2`, `scales`, `tigris`, `sf`, `hexbin`. Install once with `install.packages(c("tigris", "sf", "stringi", "hexbin"))` — `stringi` must be installed before `tigris`. First tigris download (Bronx tracts + roads, ~20 MB) is slow; subsequent runs use the local cache.

**Palette:** ColorBrewer YlOrRd range — `scale_fill_gradient(low = "#feb24c", high = "#800026")`. Starts at a saturated orange so low-density bins stay visible against the `#f2f2f2` tract background (the previous blue ramp was too close to grey at the low end). High end is a deep burgundy for a strong "more = darker" pop. Deviates from the subway script's blue palette — figure-set consistency was traded for readability on grey. The intersections bar chart still uses the course highlight pattern (`dv_orange` + `#9AA3AB`).

**Sections and figures:**

| Section | File saved | What it shows |
|---|---|---|
| 1 | (no figure; builds `bronx_tracts`, `bronx_land`, `bronx_roads`) | Downloads Bronx tigris tracts + road polylines; unions tracts into one multipolygon for land-clipping |
| 2 | (no figure; builds `bronx_street`) | Filters NYPD to Bronx street complaints 2024+ and clips coordinates to Bronx land (drops (0, 0) and offshore points) |
| 3 | (no figure; builds `bronx_hotspots`) | Rounds lat/lon to 3 decimals (~100 m) and counts complaints per block; reclips after rounding |
| 4 | (no figure; builds `bronx_top$label`) | Reverse-geocodes the top 10 hotspots to "Street A & Street B" via 30 m buffered spatial join on roads (UTM 18N) |
| 5 | `Street_Hex_Density_Bronx.png` | Bronx hex-density map (60 bins, α = 0.75) over tract polygons (10 × 11 in) — the spatial view. Caption is left-aligned (`hjust = 0`) here; the bar chart caption remains `hjust = 1` per the § 4 aesthetic rule. |
| 6 | `Street_Top10_Intersections_Bronx.png` | Horizontal bar chart of top-10 named intersections, top bar highlighted — the "graph with street names" |

**Key method — hotspot intersections:** coordinates are geocoded to intersection/block midpoints, so rounding lat/lon to 3 decimal places (~100 m) and counting gives offense frequency per intersection. Filtered to `n >= MIN_CLUSTER_COUNT` (= 5) for the map.

**Key method — land clip:** points are filtered by `st_intersects(points, st_union(bronx_tracts))` rather than a numeric bounding box. This removes (0, 0) rows and any complaints whose precinct-based `boro_nm == "BRONX"` but whose coordinates sit over water. Applied to both `bronx_street` (for the hex density) and `bronx_hotspots` (for the dot map, re-applied after rounding).

**Key method — street names:** NYPD data has no street column. For each top hotspot, `label_intersection()` (section 4) buffers 30 m in UTM 18N (EPSG 32618), takes the two closest `FULLNAME`s from `tigris::roads()`, and formats as `"A & B"`. Falls back to the single nearest road if nothing's within the buffer. Only the top 10 hotspots are labelled; names appear in the bar chart, not on the maps.

**tigris county FIPS for NYC:** Bronx 005, Brooklyn (Kings) 047, Manhattan (New York) 061, Queens 081, Staten Island (Richmond) 085. `options(tigris_use_cache = TRUE)` prevents repeated downloads.

**Data-quality findings from the earlier pan-borough diagnostic (6 Nov 2026):**
- Only 4 of 427 621 street rows (all boroughs) have missing lat/lon — trivial.
- Top-20 stacked coordinates decline smoothly (280 → 149 hits) → no geocoder fallback point. No stacking filter needed.
- **Bronx and Manhattan contain (0, 0) coordinates** ("Null Island" off West Africa). The current land-clip (`st_intersects` against `bronx_land`) removes these; the diagnostic prints are no longer in the script since the fix is baked in.

**Still open:**
- The `n >= 5` threshold for the hotspot map is arbitrary — adjust after seeing the data.

**Orphan figures in `Figures/`** (not produced by the current Bronx-only script; decide whether to delete or regenerate before the C1 ZIP):
- From the earlier pan-borough version of this script: `Street_Hotspot_Map_NYC.png`, `Street_Hotspot_Map_Bronx.png`, `Street_Hotspot_Map_Brooklyn.png`, `Street_Hotspot_Map_Manhattan.png`, `Street_Hotspot_Map_Queens.png`, `Street_Hotspot_Map_Staten_Island.png`. (Bronx dot map was dropped because the hex density + named-intersections bar do the same job better.)
- From an earlier script layout entirely: `Top6Places_Streets_Context.png`, `HeatMap_Street_Complaints.png`, `HeatMap_Street_Complaints_hour_wday.png`, `Street_Top20_Precincts.png`, `Street_Top5_Intersections_per_Borough.png`, `Street_Density_Maps_per_Borough.png`.

---

### 4c. Original brief (kept for reference)

Things she has flagged and needs to keep in mind (constraints, not answers):
- "Top offence types" by itself is generic. It is in the data dictionary's first commands and is the teacher's own Week 6 before/after demo (top-10 `ofns_desc`, petit larceny highlighted). Every group will have that chart, so it can't be the novel part.
- There is overlap with the borough slice, which already has top-5 offence charts for the Bronx and Staten Island. Coordinate with them so the work isn't done twice.
- Offence type cuts across every other slice (borough, street, subway). Decide with the group whether it is a separate section or the thread connecting the others.

**Offence columns and known quirks** (some found in `R_Scripts/DV_Data_EDA.R`, which is Mariana's EDA script):
- `law_cat_cd`: FELONY > MISDEMEANOR > VIOLATION (ordinal. If mapped to colour, use a sequential or ordered palette and set the factor levels in this order).
- `ky_cd` / `ofns_desc`: about 70 offence classes, with the published spelling ("HARRASSMENT 2", "CRIMINAL MISCHIEF & RELATED OF"). **Some `ky_cd` codes appear with more than one `ofns_desc`, and some with more than one `law_cat_cd`**: the EDA script has open notes on whether to merge them. `ofns_desc` also contains `"(null)"`.
- `pd_cd` / `pd_desc`: finer internal classes (hundreds of values).
- `crm_atpt_cptd_cd`: COMPLETED / ATTEMPTED, 161 `"(null)"` rows. Attempted offences are a small share.
- `juris_desc` / `jurisdiction_code`: 0 NYPD, 1 transit, 2 housing, 3+ other agencies.
- Long category names need wrapping or horizontal bars to stay readable in print (Week 6: "all labels must be readable in print").

**Open decisions in `DV_Data_EDA.R` that the PPA "transformations" section needs settled:**
- `old_occurrence` (16 630 rows before 2020, some impossible years such as 1015): cut-off year, set to NA, or drop?
- 17 rows where `occurred_on > reported_on`: drop, or set the dates to NA?
- Whether to merge `ky_cd` codes that have several descriptions.

**Script hygiene to fix in `DV_Data_EDA.R`:** the notes are bare strings (`"NOTE: ..."`), which print to the console when the script runs. Make them `#` comments. The second `## EDA ABOUT "WHAT?" COLUMNS` header is a copy-paste. The script doesn't load dplyr or the data; add `if (!exists("nypd")) source("R_Scripts/DV_Data_Loading.R")` and `library(dplyr)`, as the subway script does.

**Suggested shared cleaning script (data manipulation, so allowed):** a `R_Scripts/DV_Data_Cleaning.R` that every member sources, so that totals agree across the four PPA sections. Write it only once the group has decided the rules (years, old dates, `"(null)"`/UNKNOWN/NA handling). Document each rule in a comment with its row count.

---

## 5. Data facts (official data dictionary) and analytic choices

```r
library(dplyr)
nypd <- readRDS("Data/nypd_2020_2026.rds")
nypd <- as.data.frame(nypd)   # avoids a tibble DLL block on some Windows 11 laptops
str(nypd)                     # use str()/head(), not glimpse() or printing the whole frame
nrow(nypd) == 3386974         # must be TRUE
```

- **Time:** use the derived columns `reported_on`, `occurred_on`, `occurred_at`, `hour` (0–23), `wday` (ordered factor Mon–Sun, keep as factor), `report_year`, `old_occurrence`. Don't re-parse the raw text dates.
- **The slice is by report date.** Use occurrence dates for "when offences happen", report date for "police workload". Offences that occurred in June 2026 but were reported in July are missing, so the last months undercount.
- **Round-hour artefact:** unknown times are sometimes recorded as 00:00:00 or **12:00:00**. Check both before trusting a peak.
- **Missing values** appear as NA, as the literal text `"(null)"` and as `UNKNOWN`. Check every column with `count()` first.
- `boro_nm` is NA in 5 835 rows. Staten Island has no NYC subway (it has the Staten Island Railway).
- `addr_pct_cd` is a precinct code (never average it). `cmplnt_num` is an ID.
- `*_race` is recorded by officers, not self-identified. In `vic_sex`, D = business/organisation and E = State of NY, so those victims are not persons.
- Rows are reported complaints: nothing about arrests, outcomes or unreported crime, and one row ≠ one victim.
- **Summarise before plotting** (counts by category, hour, month, precinct), never 3.4M points.

**Forking paths (Week 6, graded in C1):** every choice of numerator (all complaints, felonies only, one offence type), denominator (raw counts, per resident, per rider, per area) and period (2020–26, 2024+) is a fork. The PPA must state the one chosen, why, and show at least one alternative in the exploration. The Week 6 demo gives 2020 census borough populations for per-resident rates (BRONX 1472654, BROOKLYN 2736074, MANHATTAN 1694251, QUEENS 2405464, STATEN ISLAND 495747; source: U.S. Census Bureau, 2020 Census, via NYC Department of City Planning). Cite them if used.

Caption for every figure:
*"Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2020 to June 2026)"* (adjust the period if the figure is filtered).

---

## 6. Course design principles (lectures weeks 1–6): the teacher grades figures by these

- **Munzner's What–Why–How.** Data types: nominal / ordinal / quantitative. Keys vs values.
- **Channel ranking** (Cleveland & McGill): position on a common scale > length > angle > area > shade. Sorted horizontal bars or dot charts rather than pies.
- **Pop-out:** one pre-attentive feature per question, and facets when a question needs two. Grey context + one accent colour, mapped with a logical (`fill = x == "..."`) and `scale_*_manual(..., guide = "none")`. Direct labels instead of legends. Small multiples instead of spaghetti.
- **Colour:** categorical → distinct hues (Okabe–Ito). Sequential → viridis/magma (consider a log transform). Diverging → `scale_*_gradient2()` centred on a meaningful midpoint, never the mean. No rainbow. Check colour-vision deficiency with `colorspace::deutan()` and add a redundant channel when colour carries meaning.
- **Integrity (Tufte):** lie factor ≈ 1, bars start at zero, magnitude by length or position (never area), no dual axes, no 3D, no pies with more than 5 slices, no cherry-picked ranges.
- **Declutter:** high data-ink ratio. Remove grids, boxes, backgrounds and legends that carry no information. Use `theme_minimal()`. The title states the message (not "x vs y"), axes carry units, and the caption names the source.
- **Knaflic loop:** message → chart → strip the noise → colour with purpose → label.
- **Six critique questions:** what data, what task, what idiom, effective channels, integrity, clear story.
- If a table of five numbers answers the question, don't make a chart.
- Export with `ggsave()` setting `width`, `height` and `dpi` explicitly, into the right `Figures/` subfolder: `Figures/EDA/` (exploration), `Figures/Hypotheses/` (C2 tests), `Figures/Interactive/` (HTML).
- Course colours: dark `#1B2A4A`, blue `#2E75B6`, orange `#E8792F`, grey `grey70`/`#9AA3AB`.

---

## 6b. Week 7 (16 Nov): Interaction, plotly and crosstalk — what C3 and C4 will be judged on

**Lecture (`../Handouts (theory)/Week07_Interaction.pdf`):**
- **Why interact:** only when a static chart hits one of four limits — finite screen, too many points, several perspectives needed, questions not known in advance. Name which limit each interactive figure addresses.
- **Shneiderman's mantra:** overview first, zoom and filter, then details on demand. Design the overview first.
- **Yi et al. (2007), 7 intents:** Select, Explore, Filter, Reconfigure, Encode, Abstract/Elaborate, Connect. Classify each interaction by the user's intent, not by the widget. The C3 "one sentence per figure" should name the intent and what it adds.
- **Coordinated views:** brushing & linking = highlight the selection inside the whole (cheap, browser); cross-filtering = recompute the views on the subset (needs R/Shiny). Views must share a key. Small multiples (same chart across groups, static) vs coordinated views (different charts of one dataset, linked).
- **Four principles:** immediate feedback (< 100 ms), reversibility (always a reset), low interaction cost (count the clicks a frequent question needs), smooth transitions. Overview + detail (e.g. `rangeslider()`) beats focus + context when exact values matter.
- **Where the answer is computed:** plotly/crosstalk answer in the browser; Shiny when R must compute (e.g. re-counting the 3.4M complaints after a slider move). Rule: use the lightest tool that answers the question — plotly, then crosstalk, then Shiny.
- **Shiny basics (preview of Labs 8–9):** reactive model = declare what depends on what (like spreadsheet cells); app = `ui` (browser) + `server` (R); sidebar + main panel; choose each widget by the data operation (slider = numeric range, `selectInput` = one category, `checkboxGroupInput` = many, `dateRangeInput` = time interval, `radioButtons` = switch encoding/view). A plotly chart in Shiny is both output and input via `event_data("plotly_click")`.
- **Dashboard design (C4):** a dashboard answers **3 to 5 questions**, not "all 35 columns". Write the questions first, one view each, interaction only for the follow-ups. Main answer top-left (F-pattern), primary chart largest, consistent encodings across views. Aggregate before plotting (pre-aggregate / bin) to stay responsive.

**Lab 7 (`../Labs/W7/DV_Week07_Lab_Demo.pdf` + `.txt` script):** five blocks — (1) `ggplotly(p, tooltip = "text")` with a `text = paste0(...)` aesthetic (`\n` for line breaks; the "unknown aesthetics: text" warning is expected); (2) `plot_ly()` grammar: `~col` formulas, `type`/`mode`, `layout()`, HTML `<br>` in hover; (3) crosstalk filters: `SharedData$new()`, `filter_select()`, `filter_slider()`, `bscols()` — rows are hidden, nothing is recomputed; (4) brushing & linking: `SharedData$new(df, key = ~id)`, `subplot()`, `layout(dragmode = "lasso")`, `highlight(on = "plotly_selected", color = "#E8792F")`; (5) long time series: `hovertemplate = "%{y:,.0f}<extra></extra>"`, `layout(hovermode = "x unified")`, `rangeslider()`.

**Applying it to this project (C3):**
- Always `count()` first, then plot (e.g. `count(boro_nm, hour)` = 120 rows, instant).
- Shortest route: `ggplotly()` on the existing PPA/C2 figures with a written `text` aesthetic; check every hover.
- **Delivery:** `htmlwidgets::saveWidget(fig, "<name>.html", selfcontained = TRUE)` (needs pandoc — run from RStudio). A crosstalk `bscols()` layout is saved with `htmltools::save_html(...)`, which writes its JS into a `lib/` folder next to the HTML: keep those outputs in `Figures/Interactive/` and make sure that folder's `lib/` is committed, otherwise the HTML breaks in the ZIP. Only the root `/lib/` (left over from testing the lab demo) is gitignored.
- Open every HTML in a browser before submitting. The static PNG of the same chart still goes in the PDF: interaction complements, never replaces.
- `R_Scripts/DV_Week07_Lab_Demo.R` is Mariana's local test copy of the lab script: never commit it; she will delete it.

---

Course materials sit next to the repo, in the parent `DV/` folder: `../Handouts (theory)/` (lectures), `../Labs/W2`–`W7`, `../Project/` (`DV_Project_Description.pdf`, `DV_Project_Data_Dictionary.pdf`). Read them when you need the exact wording.

---

## 7. Repo state (as of 17 Nov 2026; see the update at the end of this section)

```
R_Scripts/  DV_Data_Loading.R            loads the data + the dictionary's first count() commands
            DV_EDA_offenses.R            Mariana: offense categories (severity, top types, by hour, over time)
            DV_EDA_streets.R             Mariana: Bronx street spatial analysis (hex density, top intersections)
            DV_EDA_borough.R             borough comparisons, per-1000 rates
            DV_Borough_Year_Comparison.R Piotr: 2024 vs 2025 by borough, occurrence vs report date (13 Nov weekly check)
            DV_Complaints_By_Borough_old.R  older borough script ("before" version)
            DV_EDA_subway.R              Lara: subway premises, heatmaps, top stations
            DV_Week07_Lab_Demo.R         local test copy of the lab demo, untracked, not to be committed
Figures/    EDA/ (exploration PNGs), Hypotheses/ (C2 test figures), Interactive/ (HTML + lib/) — reorganised 21 Nov
Dashboard/  (empty, for C4)
Documents/  data dictionary, PPA_Checkpoint1.pdf, Weekly Progress Check-13Nov.docx
Data/       nypd_2020_2026.rds (gitignored)
```

Sections 4a and 4b above still describe the older file names (`DV_Offence_Categories.R`, `DV_EDA_Streets.R`) and figure names; check the scripts themselves for the current outputs.

- GitHub: `msserralheiro/Data-Visualisation`. Open `DV_Group_Project.Rproj` so relative paths work.
- `main` is protected: branch `name/short-description`, small commits, PR, one teammate approves, merge (all done by the members, never by Claude Code). Before judging what's merged, ask Mariana to update her local `main`; read-only `git log`/`git status` are fine.
- **Update 20 Nov 2026:**
  - Mariana's `mariana/offenses-and-streets-eda` was merged (PR #12, 17 Nov).
  - Lara merged PRs #13–#15 (19 Nov): `DV_EDA_subway.R` now adds `Figures/EDA/Subway_Complaints_hour.png` and the crosstalk page `Figures/Interactive/interactive_substations_hourly.html` (top-5 stations per borough linked to their hourly profiles), with its JS in `Figures/Interactive/lib/` (must stay next to the HTML and go in the ZIP). Leave Lara's files as they are unless Mariana says otherwise.
  - Offense-types analysis is dropped (goes to "discarded hypotheses"); the Bronx focus, hypotheses and next steps are in `PLAN_Bronx.md`.
  - **Still open:** date definition decided 20 Nov — report date for yearly counts, occurrence for time patterns (see `PLAN_Bronx.md` section 1); `DV_EDA_borough.R` mixes periods and its numbers don't match the PPA; C2 format (one HTML report vs figures only) to confirm on Moodle.
- `.RDataTmp` and the root `/lib/` are gitignored. `.RData` is large: turn off "Save workspace on exit".
- `CLAUDE.md` itself is untracked (local only).
