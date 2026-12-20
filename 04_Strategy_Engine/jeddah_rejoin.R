# The split at the end of sector one is the first archived sector checkpoint
# after pit exit. Use a separate cost distribution for this shorter distance.
rejoin_pairs <- function(laps) {
  key <- function(lap) paste(laps$session_key, laps$driver_number, lap)
  next_row <- match(key(laps$lap_number + 1L), key(laps$lap_number))
  begin <- race_seconds(laps$date_start)
  exit_start <- begin[next_row]
  laps$begin <- begin
  laps$sector_crossing <- exit_start + laps$duration_sector_1[next_row]
  laps$lap_crossing <- exit_start + laps$lap_duration[next_row]
  laps$sector_elapsed <- laps$sector_crossing - begin
  laps$pair_elapsed <- laps$lap_duration + laps$lap_duration[next_row]
  laps$observed_lap_rank <- laps$position_lap_end_jolpica[next_row]
  laps
}

# Leave the target out of both sides of the calibration, including its laps as
# a non-stopping peer. Keep the original three-car minimum after removing it.
rejoin_costs <- function(pairs, stops, car) {
  training <- stops[stops$driver_number != car, ]
  training$sector_loss <- training$pair_loss <- rep(NA_real_, nrow(training))
  for (i in seq_len(nrow(training))) {
    s <- training[i, ]
    field <- pairs[pairs$session_key == s$session_key & pairs$lap_number == s$lap_number, ]
    id <- as.integer(strsplit(s$peer_cars, "/", fixed = TRUE)[[1]])
    controls <- field[field$driver_number %in% setdiff(id, car) & is.finite(field$sector_elapsed) &
                        is.finite(field$pair_elapsed), ]
    if (nrow(controls) < 3L) next
    target <- field[field$driver_number == s$driver_number, ]
    training$sector_loss[i] <- target$sector_elapsed - median(controls$sector_elapsed)
    training$pair_loss[i] <- target$pair_elapsed - median(controls$pair_elapsed)
  }
  training[is.finite(training$sector_loss) & is.finite(training$pair_loss), ]
}

score_rejoin <- function(field, car, baseline, costs, queue_s = 0) {
  target <- field[field$driver_number == car, ]
  rivals <- field[field$driver_number != car, ]
  active <- is.finite(rivals$observed_lap_rank) | is.finite(rivals$sector_crossing)
  rivals <- rivals[active, ]
  stopifnot(nrow(target) == 1, all(is.finite(rivals$sector_crossing)),
            all(is.finite(baseline)), nrow(costs) >= 3)
  q <- c(.25,.5,.75)
  sector_loss <- unname(quantile(costs$sector_loss, q)) + queue_s
  pair_loss <- unname(quantile(costs$pair_loss, q)) + queue_s
  position <- function(clock, crossings) {
    if (any(!is.finite(crossings))) return(rep(NA_integer_, length(clock)))
    vapply(clock, function(t) 1L + sum(crossings < t), integer(1))
  }
  sector_clock <- target$begin + baseline[1] + sector_loss
  lap_clock <- target$begin + baseline[2] + pair_loss
  data.frame(lap = target$lap_number, regime = unique(costs$state), queue_s,
             cost_percentile = c(25L,50L,75L), stops = nrow(costs),
             reference_races = length(unique(costs$session_key)), field_size = nrow(rivals) + 1L,
             pit_loss_s = pair_loss, sector_loss_s = sector_loss,
             projected_rejoin_rank = position(sector_clock, rivals$sector_crossing),
             projected_outlap_end_rank = position(lap_clock, rivals$lap_crossing),
             historical_sector_rank = position(target$sector_crossing, rivals$sector_crossing),
             historical_outlap_end_rank = target$observed_lap_rank)
}

no_stop_reference <- function(field, stop) {
  ids <- as.integer(strsplit(stop$peer_cars, "/", fixed = TRUE)[[1]])
  peer <- field[field$driver_number %in% ids & is.finite(field$sector_elapsed) &
                  is.finite(field$pair_elapsed), ]
  stopifnot(nrow(peer) >= 3L)
  c(median(peer$sector_elapsed), median(peer$pair_elapsed))
}

jeddah_rejoin <- function(history) {
  read <- function(path) read.csv(path, na.strings = c("","NA"))
  tables <- "06_Outputs/Tables"
  sessions <- subset(history, circuit_short_name == "Jeddah" & year <= 2024)$session_key
  laps <- read("02_Data/Processed/Historical_driver_laps.csv")
  pairs <- rejoin_pairs(laps[laps$session_key %in% sessions, ])
  stops <- read(file.path(tables, "Historical_matched_pit_stops.csv"))
  eligible <- subset(stops, session_key %in% sessions & reason == "included" & state %in% c("GREEN","SC"))
  current <- subset(pairs, session_key == 9480)
  actual <- subset(eligible, session_key == 9480)
  driver <- subset(current, driver_number == 27)
  stopifnot(identical(driver$lap_number, 1:50), identical(driver$lap_number[driver$pit_records > 0], 33L),
            all(driver$compound[1:33] == "MEDIUM"), all(driver$compound[34:50] == "HARD"),
            all(driver$rain_at_lap_start == 0, na.rm = TRUE),
            any(actual$driver_number == 20 & actual$lap_number == 7 & actual$state == "SC"),
            sum(current$driver_number == 1 & current$compound == "HARD") == 43)
  # In the observed green stop, estimate the no-stop traversal from matching
  # rivals. In the hypothetical SC stop, the driver's real stay-out lap is known.
  costs <- rejoin_costs(pairs, eligible, 27L)
  green <- subset(costs, state == "GREEN")
  sc <- subset(costs, state == "SC")
  field <- subset(current, lap_number == 33)
  baseline <- no_stop_reference(field, subset(actual, driver_number == 27))
  late <- score_rejoin(field, 27L, baseline, green)
  early_field <- subset(current, lap_number == 7)
  stayed_out <- subset(early_field, driver_number == 27)
  early <- lapply(c(0,2,5), function(delay)
    score_rejoin(early_field, 27L, c(stayed_out$sector_elapsed, stayed_out$pair_elapsed), sc, delay))
  scenarios <- rbind(late, do.call(rbind, early))
  scenarios$scenario <- ifelse(scenarios$lap == 33, "observed stop replay", "alternative stop")
  scenarios$hard_stint_laps <- 50L - scenarios$lap
  scenarios$pit_saving_vs_green_median_s <- median(green$pair_loss) - scenarios$pit_loss_s
  # Held-out replay on every supported historical tyre change in the event.
  validation <- list()
  for (i in seq_len(nrow(actual))) {
    s <- actual[i, ]
    field <- current[current$lap_number == s$lap_number, ]
    calibration <- rejoin_costs(pairs, eligible, s$driver_number)
    calibration <- calibration[calibration$state == s$state, ]
    if (nrow(calibration) < 3L) next
    replay <- score_rejoin(field, s$driver_number, no_stop_reference(field, s), calibration)
    mid <- replay[replay$cost_percentile == 50L, ]
    mid$driver_number <- s$driver_number
    mid$rejoin_error_places <- mid$projected_rejoin_rank - mid$historical_sector_rank
    mid$outlap_end_error_places <- mid$projected_outlap_end_rank - mid$historical_outlap_end_rank
    validation[[length(validation) + 1L]] <- mid
  }
  checks <- do.call(rbind, validation)
  stopifnot(nrow(checks) == nrow(actual), late$historical_sector_rank[2] == 11L,
            late$historical_outlap_end_rank[2] == 11L)
  write.csv(scenarios, file.path(tables, "Jeddah_2024_HUL_strategy.csv"), row.names = FALSE, na = "")
  write.csv(checks, file.path(tables, "Jeddah_2024_rejoin_validation.csv"), row.names = FALSE, na = "")
  plot_jeddah_rejoin(scenarios)
  invisible(scenarios)
}

plot_jeddah_rejoin <- function(scenarios) {
  mid <- subset(scenarios, cost_percentile == 50L)
  low <- subset(scenarios, cost_percentile == 25L)
  high <- subset(scenarios, cost_percentile == 75L)
  y <- rev(seq_len(nrow(mid)))
  labels <- c("Lap 33   Green", "Lap 7   SC", "Lap 7   SC + 2 s", "Lap 7   SC + 5 s")
  colors <- c("#287059",rep("#205878",3))
  png("06_Outputs/Charts/Jeddah_2024_HUL_strategy.png", width = 1450, height = 700, res = 132)
  on.exit(dev.off())
  par(mfrow = c(1,2), mar = c(4,8,2,2), oma = c(2,0,3,0), las = 1, bty = "l")
  plot(NA, xlim = c(0,26), ylim = c(.6,4.4), yaxt = "n", xlab = "Estimated time loss (seconds)", ylab = "")
  axis(2, at = y, labels = labels, tick = FALSE)
  segments(low$pit_loss_s, y, high$pit_loss_s, y, lwd = 4, col = colors)
  points(mid$pit_loss_s, y, pch = 19, col = colors)
  text(mid$pit_loss_s, y + .24, sprintf("%.1f s", mid$pit_loss_s), cex = .9)
  par(mar = c(4,1,2,3))
  plot(NA, xlim = c(9,18), ylim = c(.6,4.4), axes = FALSE, xlab = "Position at the first sector after pit exit", ylab = "")
  axis(1, at = 10:18, labels = paste0("P",10:18), cex.axis = .85)
  segments(low$projected_rejoin_rank, y, high$projected_rejoin_rank, y, lwd = 4, col = colors)
  points(mid$projected_rejoin_rank, y, pch = 19, col = colors)
  text(mid$projected_rejoin_rank, y + .24, paste0("P", mid$projected_rejoin_rank), cex = .9)
  mtext("Jeddah 2024  |  Nico Hulkenberg's pit decision", outer = TRUE, side = 3, font = 2)
  mtext("Dots use the median cost. Bars use the 25th and 75th percentiles. Added queue time is hypothetical.",
        outer = TRUE, side = 1, cex = .85)
}
