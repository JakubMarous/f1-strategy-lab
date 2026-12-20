# F1 Strategy Lab

**Should you pit when the Safety Car comes out, or stay on track for another lap?** I built an interactive simulator around that decision using 77,826 driver laps from 70 Grands Prix in 2023–2025. R estimates tyre wear and time lost in the pits. JavaScript compares strategies as you change the race.

[Download ZIP](https://github.com/JakubMarous/f1-strategy-lab/archive/refs/heads/main.zip) · [R analysis](main.R) · [Validation results](06_Outputs/Tables/Simulator_stop_validation.csv) · [Data sources](01_Research/Sources.md)

Extract the ZIP and open `docs/index.html` in your browser. No installation is required.

**Try one decision.** Start as Verstappen in Bahrain, advance to lap 15, then tick **Safety Car** and mark **NOR** as pitting. Compare the next stop, tyre choice and projected position with the original plan. Each new grid is random.

![Simulated Bahrain race on lap 15. With the Safety Car out and Norris pitting, the engineer recommends a medium tyre and projects a return in P1.](06_Outputs/Charts/simulator.png)

*One simulated scenario. The Race archive tab shows recorded events and tyre histories.*

## What I did and how I used AI

I chose the question, specified the decisions the simulator should support and tested it as a user. ChatGPT and Codex helped design the analysis, wrote the R and JavaScript implementation, ran checks and drafted documentation. Two examples show how I reviewed the results.

- **A strategy that looked wrong.** Early runs kept recommending two stops, even in Las Vegas. I challenged that pattern. The revised model estimates wear and pit loss by circuit. On a medium start in the Las Vegas example, fresher tyres save 12.45 seconds, while even the lower quartile of the pit cost is 20.69 seconds. The extra stop costs more than it saves.
- **A bug I could reproduce.** After moving back along the timeline, I could no longer switch circuits or end the race. I reported the sequence. Reviewing a past lap now leaves the active race intact. The [browser tests](03_R_Scripts/Validation/simulator_browser.js) exercise that sequence and complete races on all 24 circuits.

## Would waiting one more lap have helped Verstappen?

In Bahrain in 2024, Verstappen stopped on laps 17 and 37. Keeping his first stop and tyre sequence fixed, the [R analysis](04_Strategy_Engine/bahrain_windows.R) estimates that delaying the second stop to lap 38 would save **0.20 seconds**. Varying the two wear estimates independently by ±25% changes that result from a gain of 0.81 seconds to a loss of 0.42 seconds. Either lap is defensible given the uncertainty.

![Estimated race time relative to a lap 37 stop. The sensitivity ranges for laps 36 and 38 both cross zero.](06_Outputs/Charts/Bahrain_2024_VER_windows.png)

For the [pace model](03_R_Scripts/Models/pilot_pace.R), 988 of 1,129 laps passed the cleaning rules. Holding out one complete stint at a time, adding tyre age reduced mean absolute error from **0.633 to 0.350 seconds per lap** across 62 stints. This measures how well the model reconstructs pace within the same race.

## How well did the strategy model travel?

The separate [season replay](03_R_Scripts/Validation/pit_loss_range.R) uses earlier seasons to estimate the parameters, then compares planned and actual stop counts given the recorded starting tyre. The sample covers lead-lap finishers with complete tyre histories in dry, uninterrupted races.

| Test season | Races | Driver starts | Model matched | Always one stop matched |
| --- | ---: | ---: | ---: | ---: |
| 2024 | 8 | 94 | 53 (56.4%) | 25 (26.6%) |
| 2025 | 6 | 80 | 33 (41.3%) | 68 (85.0%) |

The simple rule won in 2025. In 46 of the 47 misses, the model called for two stops and the driver made one. Matching a team's choice measures agreement. It cannot tell us which strategy would have won. The simulator also simplifies traffic, assumes fresh sets are available and holds the selected weather constant until you change it.

## Reproduce the results

Download and extract the [repository ZIP](https://github.com/JakubMarous/f1-strategy-lab/archive/refs/heads/main.zip), then open `F1_Strategy_Lab.Rproj` and run the following in the R console.

```r
source("main.R", encoding = "UTF-8")
```

The main analysis runs offline with standard R packages (tested with R 4.6.1). It rebuilds the processed data, 31 tables, seven charts and [the simulator](docs/index.html). Selected results are included for quick inspection.

- `source("validate.R", encoding = "UTF-8")` runs the extra replays and creates 11 more tables. It needs Node.js for the JavaScript strategy engine.
- `Rscript 03_R_Scripts/Validation/check_simulator.R` runs the browser tests from a terminal. Pass the Chrome or Chromium executable path as the first argument outside the default Windows installation.

[OpenF1](https://openf1.org/) supplies the timing and race control data. [Jolpica F1](https://github.com/jolpica/jolpica-f1) supplies results and cross-checks. The included Jolpica extract and adaptations of its data are shared under [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). [Source notes and queries](01_Research/Sources.md) document the data and filters.
