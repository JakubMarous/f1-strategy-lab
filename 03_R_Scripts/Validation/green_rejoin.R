# From project root: Rscript 03_R_Scripts/Validation/green_rejoin.R
source("03_R_Scripts/Models/simulator_profiles.R")
tables <- "06_Outputs/Tables"
races <- read.csv(file.path(tables, "Historical_race_summary.csv"))
laps <- read.csv("02_Data/Processed/Historical_driver_laps.csv")
phases <- read.csv("02_Data/Processed/Historical_lap_conditions.csv")
keys <- c("session_key", "driver_number", "lap_number")
stopifnot(!anyDuplicated(laps[keys]), !anyDuplicated(phases[keys]))
laps <- merge(laps, phases, by = keys, all.x = TRUE)
laps$green_dry <- with(laps, green_s > 0 & sc_s + vsc_s + red_s + restart_s + unknown_s == 0 &
                        rain_at_lap_start == 0 & tyre_family == "SLICK")
laps$begin <- as.numeric(as.POSIXct(laps$date_start, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
laps$end <- laps$begin + laps$lap_duration

# Rank the pre-stop field on equal pace, adding pit time only to the cars called in.
# Starting order breaks an exact tie. Rivals' observed same-lap calls are a scenario input.
project_position <- function(field, target, rival_loss, own_loss) {
  projected <- field$begin + rival_loss
  projected[target] <- field$begin[target] + own_loss
  sum(projected < projected[target] |
        (projected == projected[target] & field$before < field$before[target])) + 1L
}

replay <- function(previous, field, following, track) {
  if (!identical(previous$driver_number, field$driver_number) ||
      !identical(following$driver_number, field$driver_number)) return("Changing field")
  three <- rbind(previous, field, following)
  if (!all(three$green_dry %in% TRUE)) return("Weather, flag or missing conditions")
  if (!all(three$duration_source %in% "OpenF1") || any(!is.finite(three$end)) ||
      any(abs(previous$end - field$begin) > 2 | abs(field$end - following$begin) > 2) ||
      max(field$begin) >= min(field$end)) return("Timing or overlapping laps")
  field$before <- previous$position_lap_end_jolpica
  after <- following$position_lap_end_jolpica
  places <- seq_len(nrow(field))
  if (!identical(sort(field$before, na.last = TRUE), places) ||
      !identical(sort(after, na.last = TRUE), places) ||
      !all(field$before[order(field$begin)] == places)) return("Incomplete or inconsistent order")
  if (anyNA(three$pit_records) || any(previous$pit_records != 0 | following$pit_records != 0) ||
      any(!field$pit_records %in% 0:1)) return("Adjacent or multiple entries")
  stops <- field$pit_records == 1
  changed <- following$stint == field$stint + 1 & following$is_pit_out_lap == "True"
  if (anyNA(changed) || !all(changed[stops]) ||
      !all(following$stint[!stops] == field$stint[!stops])) return("Unconfirmed tyre history")
  loss <- track$loss_GREEN
  do.call(rbind, lapply(which(stops), function(i) {
    conditional <- function(cost) project_position(field, i, stops * loss, cost)
    data.frame(session_key = field$session_key[i], lap = field$lap_number[i],
               driver = field$driver[i], field_size = nrow(field), other_stoppers = sum(stops) - 1L,
               prior_position = field$before[i], actual_outlap_position = after[i],
               rivals_stay_out = project_position(field, i, 0, loss), with_rival_calls = conditional(loss),
               low_loss_position = if (track$green_pits >= 5) conditional(track$green_p25_s) else NA_integer_,
               high_loss_position = if (track$green_pits >= 5) conditional(track$green_p75_s) else NA_integer_,
               pit_loss_s = loss, pit_loss_source = track$source_GREEN)
  }))
}

results <- list()
coverage <- list()
for (year in 2024:2025) {
  tracks <- build_simulator_profiles(training_end = year - 1L)
  for (session in races$session_key[races$year == year]) {
    circuit <- races$circuit_short_name[match(session, races$session_key)]
    track <- tracks[tracks$circuit == circuit, ]
    race <- laps[laps$session_key == session, ]
    race <- race[order(race$driver_number), ]
    by_lap <- split(race, race$lap_number)
    for (lap in unique(race$lap_number[which(race$pit_records > 0)])) {
      field <- by_lap[[as.character(lap)]]
      previous <- by_lap[[as.character(lap - 1L)]]
      following <- by_lap[[as.character(lap + 1L)]]
      result <- if (!nrow(track)) "No prior circuit profile" else if (is.null(previous) ||
          is.null(following)) "Missing adjacent lap" else replay(previous, field, following, track)
      accepted <- is.data.frame(result)
      if (accepted) {
        result$year <- year
        result$circuit <- circuit
        results[[length(results) + 1L]] <- result
      }
      coverage[[length(coverage) + 1L]] <- data.frame(year = year, stops = sum(field$pit_records, na.rm = TRUE),
        status = if (accepted) "Scored" else result)
    }
  }
}
results <- do.call(rbind, results)
coverage <- aggregate(stops ~ year + status, do.call(rbind, coverage), sum)
entries <- read.csv("02_Data/Processed/Historical_pit_records.csv")
entry_year <- races$year[match(entries$session_key, races$session_key)]
stopifnot(all(tapply(coverage$stops, coverage$year, sum) == table(entry_year[entry_year %in% 2024:2025])))
stopifnot(sum(coverage$stops[coverage$status == "Scored"]) == nrow(results),
          !anyDuplicated(results[c("session_key", "driver", "lap")]),
          with(results, all(rivals_stay_out >= with_rival_calls)),
          with(subset(results, other_stoppers == 0), all(rivals_stay_out == with_rival_calls)),
          with(subset(results, !is.na(low_loss_position)),
               all(low_loss_position <= with_rival_calls & with_rival_calls <= high_loss_position)))
results <- results[order(results$year, results$session_key, results$lap, results$prior_position), ]
write.csv(results, file.path(tables, "Simulator_green_rejoins.csv"), row.names = FALSE, na = "")
print(coverage, row.names = FALSE)
score <- function(x) {
  error <- function(col) abs(x[[col]] - x$actual_outlap_position)
  d <- error("with_rival_calls")
  c(stops = nrow(x), races = length(unique(x$session_key)), prior_mae = mean(error("prior_position")),
    solo_mae = mean(error("rivals_stay_out")), conditional_mae = mean(d), exact = sum(d == 0),
    within_one = sum(d <= 1))
}
print(round(rbind(all = score(results), simultaneous = score(subset(results, other_stoppers > 0)),
                  single = score(subset(results, other_stoppers == 0)),
                  two_cars = score(subset(results, other_stoppers == 1)),
                  three_or_more = score(subset(results, other_stoppers >= 2))), 3))
