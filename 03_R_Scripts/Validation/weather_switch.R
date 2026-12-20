# From project root: Rscript 03_R_Scripts/Validation/weather_switch.R
# Observed, field-level pace after an actual tyre switch on a green in-lap.
source("03_R_Scripts/Analysis/wet_crossover.R")
tables <- "06_Outputs/Tables"
archive <- read.csv(file.path(tables, "Historical_race_summary.csv"))
events <- subset(archive, year %in% 2024:2025 & intermediate_laps > 0)
laps <- read.csv("02_Data/Processed/Historical_driver_laps.csv")
phases <- read.csv("02_Data/Processed/Historical_lap_conditions.csv")
keys <- c("session_key", "driver_number", "lap_number")
stopifnot(!anyDuplicated(laps[keys]), !anyDuplicated(phases[keys]))
laps <- merge(subset(laps, session_key %in% events$session_key), phases, by = keys, all.x = TRUE)
laps$begin <- as.numeric(as.POSIXct(laps$date_start, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
laps$green <- with(laps, green_s > 0 & sc_s + vsc_s + red_s + restart_s + unknown_s < .001)
clean <- subset(laps, green & lap_number > 1 & pit_records == 0 & is_pit_out_lap == "False" &
                  duration_source == "OpenF1" & is.finite(begin) & lap_duration > 0 &
                  !is.na(rain_at_lap_start) & tyre_family %in% c("SLICK", "INTERMEDIATE"))
outlaps <- subset(laps, is_pit_out_lap == "True", select = c(keys, "tyre_family"))
outlaps$lap_number <- outlaps$lap_number - 1L
switches <- merge(subset(laps, green & pit_records == 1L), outlaps, by = keys,
                  suffixes = c("_in", "_out"))
switches <- subset(switches, tyre_family_in %in% c("SLICK", "INTERMEDIATE") &
                     tyre_family_out %in% c("SLICK", "INTERMEDIATE") & tyre_family_in != tyre_family_out)
windows <- aggregate(driver_number ~ session_key + lap_number + tyre_family_out, switches, length)
names(windows) <- c("session_key", "pit_lap", "new_family", "drivers")
pit <- read.csv(file.path(tables, "Historical_matched_pit_stops.csv"))
pit <- merge(subset(pit, state == "GREEN" & reason == "included"),
             archive[c("year", "session_key", "circuit_short_name")], by = "session_key")
observations <- list()
for (i in seq_len(nrow(events))) {
  event <- events[i, ]
  field <- clean[clean$session_key == event$session_key, ]
  mixed <- intersect(field$lap_number[field$tyre_family == "SLICK"],
                     field$lap_number[field$tyre_family == "INTERMEDIATE"])
  for (lap in sort(mixed)) {
    # The same clean-lap and proximity checks apply before, during and after the pit wave.
    wide <- wet_pace_pairs(field, lap, 30)
    tight <- wet_pace_pairs(field, lap, 15)
    if (is.null(wide)) next
    gap <- median(wide$inter_minus_slick_s)
    tight_n <- length(tight$inter_minus_slick_s)
    tight_gap <- if (tight_n) median(tight$inter_minus_slick_s) else NA_real_
    supported <- nrow(wide) >= 2L && tight_n >= 2L && sign(gap) == sign(tight_gap) && gap != 0
    observations[[length(observations) + 1L]] <- data.frame(session_key = event$session_key,
      circuit = event$circuit_short_name, year = event$year, lap = lap, pairs = nrow(wide),
      tight_pairs = tight_n, inter_minus_slick_s = gap, tight_gap_s = tight_gap, supported = supported)
  }
}
pace <- do.call(rbind, observations)
stopifnot(nrow(pace) > 0, !anyDuplicated(pace[c("session_key", "lap")]))

observed_run <- function(comparisons, pit_lap, direction, loss) {
  available <- sort(comparisons$lap[comparisons$lap > pit_lap])
  # End at the first missing comparison. Later evidence cannot fill a gap in between.
  run <- available[cumprod(available == pit_lap + seq_along(available)) == 1L]
  gain <- direction * comparisons$inter_minus_slick_s[match(run, comparisons$lap)]
  recovered <- which(cumsum(gain) >= loss)
  list(laps = length(run), gain = if (length(run)) sum(gain) else NA_real_,
       recovery = if (length(recovered)) run[recovered[1]] else NA_integer_)
}

for (i in seq_len(nrow(windows))) {
  w <- windows[i, ]
  event <- events[events$session_key == w$session_key, ]
  prior <- pit[pit$year < event$year, ]
  losses <- prior$estimated_loss_s[prior$circuit_short_name == event$circuit_short_name]
  local <- length(losses) >= 3L
  if (!local) losses <- prior$estimated_loss_s
  loss <- median(losses)
  direction <- if (w$new_family == "SLICK") 1 else -1
  local_pace <- pace[pace$session_key == w$session_key, ]
  primary <- observed_run(subset(local_pace, supported), w$pit_lap, direction, loss)
  loose <- observed_run(local_pace, w$pit_lap, direction, loss)
  windows$year[i] <- event$year
  windows$circuit[i] <- event$circuit_short_name
  windows$pit_loss_s[i] <- loss
  windows$pit_loss_source[i] <- if (local) "circuit" else "all circuits"
  windows$comparable_laps[i] <- primary$laps
  windows$cumulative_gain_s[i] <- primary$gain
  windows$first_recovery_lap[i] <- primary$recovery
  windows$loose_laps[i] <- loose$laps
  windows$loose_gain_s[i] <- loose$gain
  windows$loose_recovery_lap[i] <- loose$recovery
}
stopifnot(sum(windows$drivers) == nrow(switches), all(is.finite(windows$pit_loss_s)),
          all(is.na(windows$first_recovery_lap) | windows$first_recovery_lap > windows$pit_lap))
windows <- windows[order(windows$year, windows$session_key, windows$pit_lap), ]
write.csv(windows, file.path(tables, "Simulator_weather_switches.csv"), row.names = FALSE, na = "")
write.csv(pace, file.path(tables, "Simulator_weather_pace.csv"), row.names = FALSE, na = "")
print(aggregate(cbind(windows = rep(1, nrow(windows)), drivers, covered = comparable_laps > 0,
                      recovered = !is.na(first_recovery_lap)) ~ new_family, windows, sum))
print(subset(pace, supported), row.names = FALSE)
