# Optional replays. Run main.R first. Each analysis gets a clean R session.
if (!file.exists("06_Outputs/Tables/Simulator_circuits.csv")) {
  stop("Open F1_Strategy_Lab.Rproj and run main.R first.")
}
node <- Sys.which("node")
if (!nzchar(node)) node <- file.path(Sys.getenv("ProgramFiles"), "RStudio/resources/app/bin/node/node.exe")
if (!file.exists(node)) stop("Install Node.js for the optional replays. The main R analysis runs without it.")

# early_wear and pit_loss_range use the baseline forecasts from heldout_stops.
scripts <- c("heldout_stops", "early_wear", "pit_loss_range", "green_rejoin",
             "neutral_gaps", "weather_switch", "restart_replay")
runner <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
for (name in scripts) {
  script <- file.path("03_R_Scripts", "Validation", paste0(name, ".R"))
  message("Running ", script)
  status <- system2(runner, c("--vanilla", shQuote(script)))
  if (status != 0L) stop("Validation failed in ", script)
}

# Report exact matches, retaining all observations from each test season.
tables <- "06_Outputs/Tables"
replay <- read.csv(file.path(tables, "Simulator_pit_loss_replay.csv"))
summarise_stops <- function(x) {
  data.frame(year = unique(x$year), races = length(unique(x$session_key)),
             driver_races = nrow(x), model_matches = sum(x$model_stops == x$actual_stops),
             one_stop_matches = sum(x$actual_stops == 1L))
}
scores <- do.call(rbind, lapply(split(replay, replay$year), summarise_stops))
write.csv(scores, file.path(tables, "Simulator_stop_validation.csv"), row.names = FALSE)
print(scores, row.names = FALSE)
