# From project root: Rscript 03_R_Scripts/Validation/restart_replay.R
# The two 2024 dry opening-lap suspensions have explicit first and restart stints.
source("03_R_Scripts/Models/simulator_profiles.R")
tables <- "06_Outputs/Tables"
events <- subset(read.csv(file.path(tables, "Historical_race_summary.csv")),
                 session_key %in% c(9496L, 9523L))
manifest <- read.csv("02_Data/Raw/OpenF1_2023_2025/sources.csv")
archive <- function(endpoint) {
  path <- manifest$file[manifest$year == 2024 & manifest$endpoint == endpoint]
  stopifnot(length(path) == 1L)
  data <- read.csv(path, encoding = "UTF-8")
  subset(data, session_key %in% events$session_key)
}
stints <- archive("stints")
drivers <- archive("drivers")
audit <- read.csv(file.path(tables, "Historical_classification_audit.csv"))
keys <- c("session_key", "driver_number")
opening <- subset(stints, stint_number == 1L, select = c(keys, "compound", "lap_end"))
names(opening)[3:4] <- c("opening_compound", "opening_last_lap")
restart <- subset(stints, stint_number == 2L, select = c(keys, "compound", "lap_start", "tyre_age_at_start"))
names(restart)[3:5] <- c("restart_compound", "restart_lap", "restart_age")
cases <- merge(opening, restart, by = keys)
cases <- merge(cases, drivers[c(keys, "name_acronym")], by = keys)
cases <- merge(cases, audit[c(keys, "detail", "laps_completed")], by = keys)
cases$circuit <- events$circuit_short_name[match(cases$session_key, events$session_key)]
distance <- tapply(audit$laps_completed, audit$session_key, max, na.rm = TRUE)
cases$distance <- unname(distance[as.character(cases$session_key)])
later <- subset(stints, stint_number > 2L)
cases$actual_later_changes <- vapply(seq_len(nrow(cases)), function(i) {
  sum(later$session_key == cases$session_key[i] & later$driver_number == cases$driver_number[i])
}, integer(1))
stopifnot(!anyDuplicated(cases[keys]), all(cases$restart_lap == cases$opening_last_lap + 1L),
          all(cases$opening_compound %in% c("SOFT","MEDIUM","HARD")),
          all(cases$restart_compound %in% c("SOFT","MEDIUM","HARD")))
# Independent event totals from Pirelli's race reports. The Monaco audit also
# verifies a real initial start even though the recorded opening stint ends on lap zero.
switched <- with(cases, opening_compound != restart_compound)
stopifnot(all(table(cases$session_key) == c(18, 16)),
          all(tapply(switched, cases$session_key, sum) == c(7, 15)))
profiles <- build_simulator_profiles(training_end = 2023L)
node <- Sys.which("node")
if (!nzchar(node)) node <- file.path(Sys.getenv("ProgramFiles"), "RStudio/resources/app/bin/node/node.exe")
inputs <- c(tempfile(), tempfile())
write.table(profiles, inputs[1], sep = "\t", quote = FALSE, row.names = FALSE)
write.table(cases, inputs[2], sep = "\t", quote = FALSE, row.names = FALSE)
out <- system2(node, c("03_R_Scripts/Validation/heldout_plans.cjs", shQuote(inputs), "--restart"), stdout = TRUE)
stopifnot(is.null(attr(out, "status")))
pred <- read.delim(text = paste(out, collapse = "\n"))
results <- merge(cases, pred, by = keys)
stopifnot(nrow(results) == nrow(cases), !anyDuplicated(results[keys]),
          all(results$needs_another == (results$opening_compound == results$restart_compound)),
          all(results$model_later_stops >= results$needs_another))
results$lead_lap_finish <- with(results, detail == "Finished" & laps_completed == distance)
results <- results[order(results$circuit, results$name_acronym), ]
write.csv(results, file.path(tables, "Simulator_restart_replay.csv"), row.names = FALSE, na = "")
print(aggregate(cbind(cars = rep(1,nrow(results)), changed_compound = opening_compound != restart_compound,
                      correct_restart = model_restart == restart_compound) ~ circuit, results, sum))
finished <- subset(results, lead_lap_finish)
print(aggregate(cbind(finishers = rep(1,nrow(finished)), correct_later = model_later_stops == actual_later_changes,
                      no_later_change = actual_later_changes == 0) ~ circuit, finished, sum))
