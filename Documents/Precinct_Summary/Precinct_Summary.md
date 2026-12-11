# Bronx precincts: street concentration, subway and victims

*Made by `R_Scripts/Street/DV_Street_Concentration_By_Precinct.R` (10 Dec 2026). Numbers only: what they mean and what the Mayor should do is for the group to write.*

Bronx complaints reported January 2024 to June 2026. "Top 1% blocks hold" is the share of the precinct's street complaints in its busiest 1% of blocks (~100 m), as in `Street_Offense_Concentration_Bronx.png` but inside each precinct. Victims means the 8 offenses of the victim analysis, with a valid victim age. A subway station is counted in the precinct where most of its complaints are recorded.

| Precinct | Street complaints (% of Bronx) | Top street offense | Top 1% blocks hold | Most concentrated offense (share) | Subway stations / complaints | Busiest station | Victim complaints (8 offenses) | Victims <18 | Of those, 14:00-17:59 | Victims 65+ |
|---|---|---|---|---|---|---|---|---|---|---|
| 40 | 11,755 (10.9%) | Vehicle and Traffic Laws | 11.5% | Dangerous Drugs (27.2%) | 9 / 3,778 | 3 Avenue-149 Street (1,654) | 18,900 | 7.2% | 37.7% | 4.7% |
| 41 | 6,103 (5.6%) | Vehicle and Traffic Laws | 8.6% | Dangerous Drugs (26.3%) | 6 / 2,000 | Hunts Point Avenue (1,157) | 9,497 | 8.6% | 35.3% | 5.0% |
| 42 | 7,822 (7.2%) | Vehicle and Traffic Laws | 6.6% | Dangerous Drugs (15.2%) | 2 / 395 | East 174 Street (331) | 14,471 | 8.2% | 39.5% | 5.9% |
| 43 | 10,314 (9.5%) | Petit Larceny | 7.5% | Dangerous Drugs (34.8%) | 5 / 792 | Elder Avenue (251) | 17,185 | 7.6% | 34.8% | 6.3% |
| 44 | 13,191 (12.2%) | Vehicle and Traffic Laws | 7.6% | Dangerous Drugs (16.2%) | 5 / 2,065 | 161 St.-Yankee Stadium (1,115) | 18,603 | 7.1% | 37.6% | 5.5% |
| 45 | 6,537 (6.0%) | Petit Larceny | 9.6% | Vehicle and Traffic Laws (30.5%) | 5 / 185 | Pelham Bay Park (68) | 9,431 | 8.4% | 41.0% | 9.3% |
| 46 | 11,683 (10.8%) | Vehicle and Traffic Laws | 6.7% | Dangerous Drugs (17.7%) | 6 / 2,247 | Fordham Road (752) | 15,120 | 5.6% | 32.3% | 4.8% |
| 47 | 10,852 (10.0%) | Petit Larceny | 9.6% | Dangerous Drugs (29.4%) | 9 / 1,251 | Gun Hill Road (738) | 18,051 | 7.0% | 33.5% | 6.8% |
| 48 | 8,099 (7.5%) | Petit Larceny | 5.3% | Dangerous Drugs (15.6%) | 3 / 877 | East 180 Street (720) | 14,407 | 7.2% | 37.9% | 4.5% |
| 49 | 7,448 (6.9%) | Petit Larceny | 8.6% | Dangerous Drugs (28.4%) | 4 / 291 | Bronx Park East (113) | 11,806 | 6.7% | 39.6% | 7.0% |
| 50 | 5,105 (4.7%) | Petit Larceny | 7.9% | Dangerous Drugs (25.8%) | 4 / 81 | 242 St.-Van Cortlandt Park (47) | 8,104 | 7.3% | 40.1% | 10.7% |
| 52 | 9,311 (8.6%) | Petit Larceny | 7.4% | Vehicle and Traffic Laws (17.2%) | 7 / 1,190 | Kingsbridge Road (638) | 15,420 | 6.4% | 35.1% | 5.6% |

## Caveats to keep in mind

- Each precinct's top 1% is only 4 to 11 blocks, so one or two busy blocks move the share a lot.
- Some offense shares rest on few complaints (drugs: 66 in precinct 50, 98 in 45). The figure shows these counts in brackets.
- Blocks on a precinct boundary can count in both precincts (6,757 precinct-blocks against 6,638 Bronx blocks).
- These are reported complaints. Offenses such as traffic and drugs are mostly recorded when police are present, so they also reflect where police are.

## Questions for the group (for the plan, not answered here)

- Which column would make the Mayor treat one precinct differently from another?
- Should the plan rank precincts by volume (street complaints) or by concentration (top 1% share)? They give different orders.
- Where do street hotspots and busy subway stations fall in the same precinct, and does that change the kind of action?
- Is the victim column (under-18 share, afternoon window) a different decision (for example schools) from the street one?
