# Sources

## Data attribution and reuse

This educational project uses historical timing, tyre and race-control data from [OpenF1](https://openf1.org/) and results, lap and stop data from [Jolpica F1](https://github.com/jolpica/jolpica-f1). The OpenF1 downloads and a compact Jolpica extract are in `02_Data/Raw`. The R scripts select seasons, join records, flag inconsistencies and calculate the estimates in the processed tables and dashboard.

Jolpica F1 data and adaptations of those data in this project are shared under [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). See the [Jolpica F1 terms](https://github.com/jolpica/jolpica-f1/blob/main/TERMS.md). Details of the original queries, snapshot and cross-checks follow.

## Scope of the public copy

The Jolpica archive supplied here contains only the seven tables used by the R importer. It retains 2023–2025 championship Grands Prix, their entries, lap times and pit stops. It excludes unrelated seasons, practice and qualifying data, as well as unused columns. The archive keeps the original date in its filename so the importer can open it offline. The checksum below refers to the source download. The reduced archive is an adaptation under the same CC BY-NC-SA 4.0 licence.

## Data sources

The 2024 opening-lap restart comparison uses the archived OpenF1 stint order and the Jolpica finish classification. Pirelli confirms seven compound switches at Suzuka and a single driver retaining the opening compound at Monaco. Pirelli's Suzuka text names medium for the two Alpines and Sargeant. The archive records hard, in agreement with Formula 1's Alpine account and Williams' account for Sargeant. The replay uses the archived compounds. [Suzuka race report](https://press.pirelli.com/red-bull-dominant-at-a-spectacular-suzuka/) · [Monaco race report](https://press.pirelli.com/leclerc-completes-his-masterpiece/) · [Formula 1 team reports](https://www.formula1.com/en/latest/article/what-the-teams-said-race-day-in-japan-2024.2qQ7Q65NtGrw8DXSDdLmf3.2qQ7Q65NtGrw8DXSDdLmf3) · [Williams race report](https://www.williamsf1.com/articles/ea8a56b7-5eb6-4dbb-9da6-6a21dcd04d33/report-a-tough-race-in-suzuka)

| Source | Intended use | Documentation |
| --- | --- | --- |
| OpenF1 | Primary source for race sessions, driver metadata, lap timing, stints, pit activity and race-control events | [API documentation](https://openf1.org/docs/) |
| Jolpica F1 | Supplementary classification, race metadata and timing cross-checks | [API documentation](https://github.com/jolpica/jolpica-f1/blob/main/docs/README.md) |
| FIA Formula One regulations | Verify strategy constraints against the regulations applicable to each modelled event | [Formula One regulations](https://www.fia.com/regulation/category/110) |

## Pilot retrieval log

Session 9472, meeting 1229, Sakhir. All CSV responses were saved unchanged under `02_Data/Raw/Bahrain_2024` on 2 December 2026. Times below are UTC file completion times.

| File | UTC | Rows | Request |
| --- | --- | ---: | --- |
| sessions.csv | 17:00:02 | 1 | [Race lookup](https://api.openf1.org/v1/sessions?year=2024&country_name=Bahrain&session_name=Race&csv=true) |
| drivers.csv | 17:00:13 | 20 | [Drivers](https://api.openf1.org/v1/drivers?session_key=9472&csv=true) |
| laps.csv | 17:00:15 | 1,129 | [Laps](https://api.openf1.org/v1/laps?session_key=9472&csv=true) |
| stints.csv | 17:00:33 | 63 | [Stints](https://api.openf1.org/v1/stints?session_key=9472&csv=true) |
| pit.csv | 17:00:35 | 43 | [Pit](https://api.openf1.org/v1/pit?session_key=9472&csv=true) |
| race_control.csv | 17:00:38 | 71 | [Race control](https://api.openf1.org/v1/race_control?session_key=9472&csv=true) |

Finishing position, car number and completed laps were transcribed for all 20 drivers into `01_Research/Bahrain_2024_classification.csv` from the official [Formula 1 race classification](https://www.formula1.com/en/results/2024/races/1229/bahrain/race-result), accessed 2 December 2026.

OpenF1 documents pit-lane duration separately from stationary service time. For the strategy model, estimate time lost relative to a comparable lap or use a clearly documented assumption and sensitivity range. Verify which fields are available for the pilot.

## Tools and literature

Las Vegas provides a cross-check on year-to-year strategy variation. Pirelli reports that most drivers stopped twice in 2024 and identifies a medium-to-hard one-stop as the typical 2025 strategy. [2024 Pirelli race review](https://press.pirelli.com/a-mercedes-one-two-and-a-fourth-crown-for-verstappen/) and [2025 Pirelli comments in the Formula 1 race review](https://www.formula1.com/en/latest/article/what-the-teams-said-race-day-in-las-vegas-2025.5lLfQ4zwljsmYzuO0Tjeqr).

The Bahrain rival-response case uses the pilot's archived OpenF1 laps, stints and stops. The official stop summary confirms Norris on lap 33 and Leclerc on lap 34, checked on 2026-12-04. Timing gaps and alternative stop laps are derived locally. [Formula 1 Bahrain 2024 pit-stop summary](https://www.formula1.com/en/results/2024/races/1229/bahrain/pit-stop-summary)

### Dutch GP 2023 and race procedures

OpenF1 session 9149, meeting 1217. Archived unchanged CSV responses in `02_Data/Raw/Zandvoort_2023` on 2 December 2026. All five queries use `session_key=9149&csv=true`.

| File | Completion UTC | Rows | Source |
| --- | --- | ---: | --- |
| race_control.csv | 17:12:31 | 78 | [Messages](https://api.openf1.org/v1/race_control?session_key=9149&csv=true) |
| stints.csv | 17:12:37 | 121 | [Stints](https://api.openf1.org/v1/stints?session_key=9149&csv=true) |
| laps.csv | 17:12:38 | 1,344 | [Laps](https://api.openf1.org/v1/laps?session_key=9149&csv=true) |
| pit.csv | 17:12:38 | 101 | [Pit](https://api.openf1.org/v1/pit?session_key=9149&csv=true) |
| weather.csv | 17:12:38 | 209 | [Weather](https://api.openf1.org/v1/weather?session_key=9149&csv=true) |

- Race narrative and rolling restart. [Formula 1](https://www.formula1.com/en/latest/article/verstappen-overcomes-wet-weather-chaos-to-make-it-a-hat-trick-of-dutch-gp.4VJ0ULOqjodSSN1zC6kWui.html)
- Tyre-use cross-check, including fitted wet sets. [Pirelli](https://press.pirelli.com/a-record-nine-for-verstappen-at-zandvoort/)
- Zandvoort 2023 race director's event notes, section 26 on wet-weather tyres. [FIA](https://www.fia.com/sites/default/files/decision-document/2023%20Dutch%20Grand%20Prix%20-%20Race%20Director%27s%20Event%20Notes%20V3.pdf)
- Bahrain rules reference, 2024 Sporting Regulations issue 5, articles 30 and 55–58. [FIA](https://api.fia.com/sites/default/files/fia_2024_formula_1_sporting_regulations_-_issue_5_-_2024-02-28.pdf)

The Bahrain conditional SC replay uses the 2024 issue 5 regulations cited above, articles 30.5(l) and 55.11. The comparison uses the 2025 Sakhir matched-stop table for net pit time loss. The official timing lists individual stop laps and time in the pit lane. [FIA 2025 Bahrain race pit-stop summary](https://www.fia.com/sites/default/files/2025_04_brn_f1_r0_timing_racepitstopsummary_v01.pdf)

### R tools

- [Shiny for R](https://shiny.posit.co/r/getstarted/shiny-basics/lesson1/)
- [renv snapshot reference](https://rstudio.github.io/renv/reference/snapshot.html)

Add modelling references under `01_Research/Literature` once selected. Record the author, year, link, and what each reference supports.

### Intermediate-to-slick crossover, reviewed 2026-12-03

- Confirmed stop laps and compounds in Montreal, including Norris on lap 47. [Formula 1 race account](https://www.formula1.com/en/latest/article/verstappen-beats-norris-to-victory-in-thrilling-wet-dry-canadian-gp.6ytkbh7iDTWC3pJBwiaboI) · [Official pit-stop list](https://www.formula1.com/en/results/2024/races/1237/canada/pit-stop-summary)
- The intermediate start in Belgium and the first racing stops. [Formula 1 race account](https://www.formula1.com/en/latest/article/piastri-wins-wet-dry-belgian-gp-after-late-pressure-from-title-rival-and.7QmPcUP90MvR5iX0w3j91) · [Alpine stop records](https://media.alpinecars.com/2025-formula-one-belgian-grand-prix-sunday/?lang=fra)
- The second Safety Car and Haas's delayed switch in Melbourne. [Formula 1 race account](https://www.formula1.com/en/latest/article/norris-beats-verstappen-to-victory-in-dramatic-australian-gp-opener-amid.5rKGxQHJoDl1P8stMSHlIN) · [Team reports](https://www.formula1.com/en/latest/article/what-the-teams-said-race-day-in-australia-2025.3rgmndV9TFD1fAoP88lrvz)
- Hamilton and Norris's stops at Silverstone. [Official pit-stop list](https://www.formula1.com/en/results/2024/races/1240/great-britain/pit-stop-summary) · [McLaren's assessment](https://www.formula1.com/en/latest/article/stella-believes-mclaren-were-greedy-at-silverstone-as-he-reflects-on.13omjpeRGeBJwFL9OabNl9)

### Saudi Arabian GP 2024 strategy case

The Jeddah scenario uses the archived OpenF1 sector durations and Jolpica lap-end positions. The external race and tyre checks below were reviewed on 2026-12-03.

- Hülkenberg's position before and after the lap-33 stop and Magnussen's role. [Haas race report](https://www.haasf1team.com/news/saudi-arabian-grand-prix-race-recap-2)
- Pit-stop laps for both Haas drivers. [Formula 1 stop summary](https://www.formula1.com/en/results/2024/races/1230/saudi-arabia/pit-stop-summary)
- Jeddah compounds and tyre prescriptions. [FIA and Pirelli event notes, document 20](https://www.fia.com/sites/default/files/decision-document/2024%20Saudi%20Arabian%20Grand%20Prix%20-%20Event%20Notes%20-%20Pirelli%20Preview%20V2.pdf)
- Pirelli's race assessment and Leclerc's 43-lap hard set. [Formula 1 race-day statements](https://www.formula1.com/en/latest/article/what-the-teams-said-race-day-in-saudi-arabia-2024.32sHY7QuDEbYpQnpZT9cJA)

### Historical archive, retrieved 2026-12-02

Bottas's out-lap after the lap-3 stop in Qatar 2023 was checked on 2026-12-04. The FIA chart lists car 77 in P15 at the end of lap 4. Sector timing, clock errors and rival crossings in the dashboard are derived from the local archive. [FIA 2023 Qatar GP race lap chart](https://www.fia.com/sites/default/files/2023_18_qat_f1_r0_timing_racelapchart_v01.pdf)

The multi-circuit Safety Car replay uses the archived OpenF1 sector times and Jolpica lap positions below. The third stop for car 43 on lap 65 at Zandvoort was cross-checked on 2026-12-03. The official pit-lane duration and the model's net in/out-lap time loss measure different quantities. [FIA 2025 Dutch GP pit-stop summary](https://www.fia.com/sites/default/files/2025_15_ned_f1_r0_timing_racepitstopsummary_v01.pdf)

The restart reviews below use this archive for race-control messages, drivers and ordered race stints. The linked publications were checked on 2026-12-03.

- Monaco rules on changing tyres during a suspension and conditional race tyre requirements, Articles 57.4(b)(vii) and 30.5(m). [FIA 2024 sporting regulations, issue 6](https://www.fia.com/sites/default/files/fia_2024_formula_1_sporting_regulations_-_issue_6_-_2024-04-30.pdf)
- Nominated C3 and C4, actual starts and restart choices, including Sargeant's retained set. [Monaco tyre prescriptions](https://www.fia.com/sites/default/files/decision-document/2024%20Monaco%20Grand%20Prix%20-%20Event%20Notes%20-%20Pirelli%20Preview.pdf) · [Pirelli race review](https://press.pirelli.com/leclerc-completes-his-masterpiece/)
- Minimum fresh-soft availability for drivers eliminated before Q3, matched to actual qualifying participation. [AutoHebdo pre-race allocation report](https://www.autohebdof1.com/news/f1/what-possible-strategies-for-the-monaco-grand-prix.html) · [Official Monaco qualifying results](https://www.formula1.com/en/results/2024/races/1236/monaco/qualifying)
- Dutch race director's authority to require intermediates and confirmation for the actual rolling restart. [FIA Dutch event notes V3, section 26](https://www.fia.com/sites/default/files/decision-document/2023%20Dutch%20Grand%20Prix%20-%20Race%20Director%27s%20Event%20Notes%20V3.pdf) · [Formula 1 race report](https://www.formula1.com/en/latest/article/verstappen-overcomes-wet-weather-chaos-to-make-it-a-hat-trick-of-dutch-gp.4VJ0ULOqjodSSN1zC6kWui.html)

- The [OpenF1 manifest](../02_Data/Raw/OpenF1_2023_2025/sources.csv) records the source URL and SHA-256 of each original CSV. Local gzip files preserve the original bytes. Meeting-range exports include practice and qualifying, which the R pipeline filters by main-race session key. [OpenF1 documentation](https://openf1.org/docs/)
- The public Jolpica CSV snapshot uploaded 2026-11-17 supplies classification, numbered laps and pit records. The original upstream ZIP, before filtering, has SHA-256 `4782ab6eafefbbba5364b1280a5a77dc517f43c91b1df8a19b3cfd91303cd741`. The delayed download link rotates as new snapshots are published. [Snapshot documentation](https://github.com/jolpica/jolpica-f1/blob/main/docs/database_dumps.md) · [Download endpoint](https://api.jolpi.ca/data/dumps/download/delayed/?dump_type=csv)
