# From project root: Rscript 03_R_Scripts/Validation/early_wear.R
# Replay the first green stint with track profiles frozen at the end of 2024.
source("03_R_Scripts/Models/simulator_profiles.R")
tables <- "06_Outputs/Tables"
read_result <- function(name) read.csv(file.path(tables, paste0(name, ".csv")))
cases <- read_result("Simulator_2025_heldout_stops")
archive <- read_result("Historical_race_summary")
races <- subset(archive, year == 2025 &
                  circuit_short_name %in% cases$circuit)
profiles <- build_simulator_profiles(training_end = 2024)
all_laps <- read.csv("02_Data/Processed/Historical_driver_laps.csv")
laps <- subset(all_laps, session_key %in% races$session_key)
phases <- read.csv("02_Data/Processed/Historical_lap_conditions.csv")
clean <- simulator_green_laps(subset(laps, stint == 1 & tyre_family == "SLICK"), phases)
finish_time <- function(laps) {
  as.numeric(as.POSIXct(laps$date_start, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")) +
    laps$lap_duration
}
clean$finish <- finish_time(clean)
tyres <- c("SOFT", "MEDIUM", "HARD")

# Compare drivers with themselves across the same two laps, then compare compounds.
# Equal compound weights keep the mean correction zero for each matched lap pair.
update_wear <- function(prefix, prior) {
  corrections <- list()
  for (a in sort(unique(prefix$lap_number))) {
    opening <- subset(prefix, lap_number == a)
    for (b in unique(prefix$lap_number[prefix$lap_number >= a + 3])) {
      pair <- merge(opening, subset(prefix, lap_number == b),
                    by = c("driver_number", "compound"), suffixes = c("_a", "_b"))
      groups <- split((pair$lap_duration_b - pair$lap_duration_a) / (b - a), pair$compound)
      groups <- groups[lengths(groups) >= 3]
      if (length(groups) < 2) next
      residual <- vapply(groups, median, numeric(1)) - prior[names(groups)]
      corrections[[length(corrections) + 1L]] <- residual - mean(residual)
    }
  }
  evidence <- lapply(tyres, function(t) unlist(lapply(corrections, function(x) unname(x[names(x) == t]))))
  delta <- vapply(evidence, function(x) if (length(x)) median(x) else 0, numeric(1))
  list(wear = pmin(.30, pmax(.01, prior + .5 * delta)), pairs = lengths(evidence))
}

snapshots <- list()
for (i in seq_len(nrow(races))) {
  session <- races$session_key[i]
  circuit <- races$circuit_short_name[i]
  field <- subset(laps, session_key == session)
  track <- profiles[profiles$circuit == circuit, ]
  stopifnot(nrow(track) == 1L)
  prior <- setNames(as.numeric(track[1, paste0("wear_", tyres)]), tyres)
  # Outcomes are joined after constructing the field-level inputs.
  for (k in c(0L, 8L, 12L)) {
    prefix <- clean[FALSE, ]
    if (k > 0) {
      crossing <- min(finish_time(subset(field, lap_number == k)), na.rm = TRUE)
      stopifnot(is.finite(crossing))
      prefix <- subset(clean, session_key == session & lap_number <= k & finish <= crossing)
    }
    update <- update_wear(prefix, prior)
    track$checkpoint <- k
    track[paste0("updated_", tyres)] <- as.list(update$wear)
    track[paste0("pairs_", tyres)] <- as.list(update$pairs)
    snapshots[[length(snapshots) + 1L]] <- track
  }
}
snapshots <- do.call(rbind, snapshots)
stopifnot(!anyDuplicated(snapshots[c("circuit", "checkpoint")]))
opening <- subset(laps, stint == 1)
ends <- aggregate(lap_number ~ session_key + driver, opening, max)
ends$circuit <- races$circuit_short_name[match(ends$session_key, races$session_key)]
names(ends)[3] <- "actual_first_stop"
paired <- merge(cases, ends[c("circuit", "driver", "actual_first_stop")], by = c("circuit", "driver"))
stopifnot(nrow(paired) == nrow(cases), all(paired$actual_stops > 0))
paired <- subset(paired, actual_first_stop > 12)
pit_entries <- aggregate(lap_number ~ session_key + driver, subset(laps, pit_records > 0), min)
pit_entries$circuit <- races$circuit_short_name[match(pit_entries$session_key, races$session_key)]
pit_check <- merge(paired, pit_entries, by = c("circuit", "driver"))
stopifnot(nrow(pit_check) == nrow(paired), all(pit_check$actual_first_stop == pit_check$lap_number))

node <- Sys.which("node")
if (!nzchar(node)) node <- file.path(Sys.getenv("ProgramFiles"), "RStudio/resources/app/bin/node/node.exe")
inputs <- c(tempfile(), tempfile())
write.table(snapshots, inputs[1], sep = "\t", quote = FALSE, row.names = FALSE)
write.table(paired, inputs[2], sep = "\t", quote = FALSE, row.names = FALSE)
output <- system2(node, c("03_R_Scripts/Validation/early_wear.cjs", shQuote(inputs)), stdout = TRUE)
stopifnot(is.null(attr(output, "status")))
plans <- read.delim(text = paste(output, collapse = "\n"))
results <- merge(paired, plans, by = c("circuit", "start", "laps"))
stopifnot(nrow(results) == 3 * nrow(paired),
          all(results$prior_stop_lap > results$checkpoint),
          all(results$updated_stop_lap > results$checkpoint),
          with(subset(results, checkpoint == 0), all(prior_stops == model_stops &
               prior_stops == updated_stops & prior_stop_lap == updated_stop_lap)))
results$model_stops <- NULL

# Independent descriptive benchmark. Require three comparable opening stints
# on the same circuit, starting compound and race distance. Expose sparse coverage.
training <- subset(archive, year <= 2024 & circuit_short_name %in% cases$circuit &
                     red_flag == 0 & sc_deploy == 0 & vsc_deploy == 0 &
                     wet_laps == 0 & intermediate_laps == 0)
classified <- subset(read_result("Historical_classification_audit"), detail == "Finished" &
                       session_key %in% training$session_key)
reference <- merge(subset(all_laps, session_key %in% training$session_key),
                   classified[c("session_key", "driver_number", "laps_completed")],
                   by = c("session_key", "driver_number"))
reference <- do.call(rbind, lapply(split(reference, interaction(reference$session_key,
  reference$driver_number, drop = TRUE)), function(car) {
    car <- car[order(car$lap_number), ]
    if (!identical(car$lap_number, seq_len(car$laps_completed[1])) || anyNA(car$stint) ||
        !all(car$tyre_family %in% "SLICK") || car$stint[1] != 1L || max(car$stint) == 1L) return(NULL)
    data.frame(circuit = training$circuit_short_name[match(car$session_key[1], training$session_key)],
               session = car$session_key[1], laps = nrow(car), start = car$compound[1],
               first_stop = max(car$lap_number[car$stint == 1L]))
  }))
benchmarks <- unique(results[c("circuit", "start", "laps", "checkpoint")])
for (i in seq_len(nrow(benchmarks))) {
  key <- benchmarks[i, ]
  history <- subset(reference, circuit == key$circuit & start == key$start &
                      laps == key$laps & first_stop > key$checkpoint)
  benchmarks$history_drivers[i] <- nrow(history)
  benchmarks$history_races[i] <- length(unique(history$session))
  benchmarks$history_stop_lap[i] <- if (nrow(history) >= 3) median(history$first_stop) else NA_real_
}
results <- merge(results, benchmarks, by = c("circuit", "laps", "start", "checkpoint"))
results <- results[order(results$circuit, results$driver, results$checkpoint), ]
write.csv(results, file.path(tables, "Simulator_2025_early_plans.csv"), row.names = FALSE, na = "")
columns <- c("circuit", "checkpoint", paste0("wear_", tyres), paste0("updated_", tyres), paste0("pairs_", tyres))
write.csv(snapshots[columns], file.path(tables, "Simulator_2025_early_wear.csv"), row.names = FALSE)
metrics <- transform(results, drivers = 1, one_stop = actual_stops == 1,
                     prior_correct = prior_stops == actual_stops, updated_correct = updated_stops == actual_stops,
                     prior_error = abs(prior_stop_lap - actual_first_stop),
                     updated_error = abs(updated_stop_lap - actual_first_stop))
print(aggregate(cbind(drivers, one_stop, prior_correct, updated_correct, prior_error, updated_error) ~
                  checkpoint, metrics, sum), row.names = FALSE)
comparable <- subset(metrics, !is.na(history_stop_lap))
print(aggregate(cbind(drivers, prior_error, history_error = abs(history_stop_lap - actual_first_stop)) ~
                  checkpoint, comparable, sum), row.names = FALSE)
