if (!file.exists("F1_Strategy_Lab.Rproj")) stop("Run main.R from the project root.")
for (folder in c("02_Data/Processed", "06_Outputs/Tables", "06_Outputs/Charts")) {
  if (!dir.exists(folder) && !dir.create(folder, recursive = TRUE)) stop("Cannot create ", folder)
}

# Load the data, analysis and strategy functions used below.
source("03_R_Scripts/Data_Acquisition/bahrain.R")
source("03_R_Scripts/Data_Cleaning/bahrain.R")
source("03_R_Scripts/Data_Cleaning/wet_tyre_family.R")
source("03_R_Scripts/Models/pilot_pace.R")
source("03_R_Scripts/Analysis/pilot_charts.R")
source("04_Strategy_Engine/bahrain_windows.R")
source("04_Strategy_Engine/bahrain_sc_call.R")
source("04_Strategy_Engine/bahrain_rival.R")
source("03_R_Scripts/Analysis/zandvoort_conditions.R")
source("03_R_Scripts/Analysis/historical_races.R")
source("03_R_Scripts/Analysis/pit_conditions.R")
source("03_R_Scripts/Analysis/matched_pit_loss.R")
source("04_Strategy_Engine/jeddah_rejoin.R")
source("04_Strategy_Engine/sc_replays.R")
source("03_R_Scripts/Analysis/wet_crossover.R")
source("04_Strategy_Engine/red_flag_tyres.R")

# Reconstruct the pilot race, estimate tyre wear and test the fit on unseen stints.
raw <- read_pilot_data()
classification <- read.csv("01_Research/Bahrain_2024_classification.csv")
laps <- build_pilot_laps(raw, classification)
model <- pilot_pace(laps)
windows <- bahrain_windows(laps, model, "06_Outputs/Tables")
rival <- bahrain_rival(laps, "06_Outputs/Tables")
zandvoort <- zandvoort_conditions()
write.csv(laps, "02_Data/Processed/Bahrain_2024_driver_laps.csv", row.names = FALSE, na = "")
write.csv(model$coefficients, "06_Outputs/Tables/Bahrain_2024_pace_coefficients.csv", row.names = FALSE)
write.csv(model$validation, "06_Outputs/Tables/Bahrain_2024_stint_validation.csv", row.names = FALSE)
pilot_charts(laps, raw$stints, "06_Outputs/Charts")
message(sprintf("Bahrain 2024: %d driver-laps, %d timed laps in the pace model.", nrow(laps), sum(laps$pace_sample)))
print(model$coefficients, row.names = FALSE)
print(with(model$validation, c(baseline_MAE = weighted.mean(baseline_mae, n),
                               tyre_model_MAE = weighted.mean(tyre_model_mae, n))))

# Reconcile the three seasons and compare pit, weather and restart scenarios.
history <- build_history()
print(build_pit_conditions(history), row.names = FALSE)
bahrain_sc_call(laps, model, history, "06_Outputs/Tables")
jeddah <- jeddah_rejoin(history)
sc <- sc_replays(history)
crossover <- wet_crossover(history)
restart_tyres <- red_flag_tyres(history)

# Build track profiles and embed all data needed for the offline application.
source("03_R_Scripts/Models/simulator_profiles.R")
build_simulator_profiles()
source("05_Shiny_App/dashboard.R")
export_dashboard(destination = "docs/index.html")
message(sprintf("Historical archive: %d Grands Prix, %d driver-lap records, %d pit records.",
                nrow(history), sum(history$lap_records), sum(history$pit_records)))
