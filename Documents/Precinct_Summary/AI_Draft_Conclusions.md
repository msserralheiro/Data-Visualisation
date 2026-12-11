# Bronx precincts: draft conclusions and plan

> **AI-WRITTEN DRAFT (Claude, 10 Dec 2026).** Mariana chose to waive the group's AI-use policy for this text. It must be declared in the AI log, and the group should check it and rewrite it in its own words before anything goes into the article. All numbers come from `R_Scripts/Street/DV_Street_Concentration_By_Precinct.R` (Bronx complaints reported Jan 2024 to Jun 2026).

## 1. What the numbers show

**a. Three groups of precincts.**

- **South-west core (40, 44, 46):** the most street complaints (12.2%, 10.9% and 10.8% of the Bronx), the busiest subway stations (3 Av-149 St, 161 St-Yankee Stadium, Fordham Rd: 2,000 to 3,800 subway complaints each), and the most victim complaints (15,000 to 18,900). Vehicle & traffic law is their top street offense. These three precincts also hold most of the Bronx's drug complaints (46: 1,772; 40: 1,238).
- **Middle ring (41, 42, 43, 48, 52):** medium volume. 41 has Hunts Point Av (2,000 subway complaints). 43 has the most concentrated drug pattern of all: 34.8% of its drug complaints are on 8 blocks, but the total is only 264 complaints.
- **North and east (45, 47, 49, 50):** fewer complaints, spread over large areas (800 to 1,070 blocks in 45, 47 and 49), few subway complaints (81 to 291, except 47 with 1,251), and petit larceny as the top street offense. Car theft is much more common here: 11% to 15% of street complaints in 45, 47, 49 and 50, against 4% in 40.

**b. Concentration varies far less between precincts than between offense types.** Inside every precinct, the busiest 1% of blocks hold 5% to 12% of street complaints. Dangerous drugs is the most concentrated offense in 10 of the 12 precincts. The exceptions are 45 and 52, where it is vehicle & traffic law. Car theft and larceny are never the most concentrated. The Bronx-wide result (drugs 36% against car theft 7%) holds precinct by precinct.

**c. The under-18 afternoon pattern is borough-wide.** In every precinct, 32% to 41% of complaints with victims under 18 happen between 14:00 and 17:59, a window of 4 hours out of 24 (17%). The share of victims under 18 hardly changes between precincts (5.6% to 8.6%).

**d. Older victims weigh more in the north and east.** Victims aged 65+ make up 10.7% in 50, 9.3% in 45 and 7.0% in 49, against 4.5% to 5.6% in the south-west.

## 2. Draft plan for the Mayor, per precinct

| Precincts | What to do | Why (numbers above) |
|---|---|---|
| **40, 44, 46** | Fixed, block-level deployments on the few blocks where drugs and assaults cluster. Add afternoon presence at 3 Av-149 St, 161 St and Fordham Rd stations, coordinated with the street units around them. | Highest volume on streets, in the subway and for victims; drugs concentrated on a few blocks |
| **41, 43, 48** | Targeted operations on a handful of blocks (drugs in 43 and 41). Afternoon coverage at Hunts Point Av (41). | Medium volume; strong concentration on few blocks |
| **42, 52** | Mixed: traffic enforcement and drug blocks (52 has 744 drug complaints). | Middle on every measure |
| **45, 47, 49, 50** | Area-wide prevention instead of hotspot patrols: car-theft and larceny prevention (lighting, parking areas, plate-theft checks) and outreach to older residents. | Offenses spread out; car theft and 65+ victims above the Bronx average |
| **All precincts** | School-dismissal measures (14:00-17:59) around schools and stations, across the whole borough. | The under-18 afternoon pattern appears in every precinct |

## 3. Limits the plan must state

- These are **reported** complaints. Traffic and drug offenses are mostly recorded when police are present, so their concentration may partly show where police already patrol (Mariana's surveillance hypothesis). **Check done (section 8 of the script):** the precincts were ranked again with victim-reported offenses only (robbery, felony assault, assault 3, grand and petit larceny, car theft).
  - **Raw counts:** the order changes. 43 and 47 move to 1st and 2nd, 44 and 40 move to 3rd and 4th, and 46 drops from 3rd to 8th. 46 is the precinct most driven by police-initiated offenses (36% of its street complaints, against 11% in 49 and 50). The agreement with the all-offense ranking is only partial (Spearman 0.77).
  - **Per block** (victim-reported complaints ÷ blocks with street complaints, since 43 and 47 cover far more blocks): the south-west core comes back on top. 44 is 1st, 46 2nd, 48 3rd, 52 4th and 40 5th; 47, 49 and 45 are at the bottom.
  - **Blocks:** 37 of the 66 busiest Bronx blocks (all offenses) are also among the 66 busiest for victim-reported offenses. Only 20 of the 66 busiest blocks for police-initiated offenses are.
  - **Reading:** the high density of victim-reported offenses in the south-west core does not come from patrol presence alone. But the *drug and traffic* hotspots (and precinct 46's position) partly do, so the plan should treat them as enforcement data. In the north and east, victim-reported offenses are numerous but spread out, which supports area-wide prevention there instead of hotspot patrols.
- A precinct's top 1% is only 4 to 11 blocks, and some shares rest on small counts (drugs: 66 complaints in 50, 98 in 45).
- No denominator: complaints are not divided by population, footfall or area.

## 4. Two more checks (10 Dec)

**Do hotspots stay the same from year to year?** (the teacher's PPA feedback; section 5 of `DV_Street_Offense_Concentration.R`, full years 2024 and 2025)

| Offense | Top-66 blocks in both years | 2025 complaints on 2024's top blocks | 2025 complaints on 2025's own top blocks (the most possible) |
|---|---|---|---|
| All street complaints | 45 of 66 | 8.8% | 9.9% |
| Dangerous drugs | 32 of 66 | 29.9% | 41.3% |
| Car theft | 11 of 66 | 3.7% | 8.6% |

Reading: overall hotspots are stable. A list of blocks drawn up from 2024 would still have covered 8.8% of 2025's street complaints, close to the 9.9% maximum. Drug hotspots are fairly stable too, but car-theft hotspots move from year to year, so fixed hotspot patrols suit drugs and not car theft. This supports the area-wide plan for the north and east.

**One definition of "top 1%" (8.1% in the PPA, 9.7% now).** Suggested sentence for the article: *"In the PPA, the top 1% was taken among the 4,997 blocks with at least 5 complaints (50 blocks, 8.1% of complaints). We now take 1% of all 6,638 blocks with a street complaint (66 blocks, 9.7%), so that it compares directly with the 1% an even spread would give."*
