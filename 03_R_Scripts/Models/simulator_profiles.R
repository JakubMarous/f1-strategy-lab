# Fit tyre pace while allowing each car/race its own baseline and each race its
# own lap trend (fuel and track evolution). Weak priors stabilise rare compounds.
simulator_wear <- function(clean) {
  compounds <- c("SOFT", "MEDIUM", "HARD")
  tyre <- outer(clean$compound, compounds, "==") * 1
  trends <- outer(clean$session_key, unique(clean$session_key), "==") * clean$lap_number
  design <- cbind(tyre[, 1:2, drop = FALSE], tyre * clean$tyre_age_at_lap_start, trends)
  prior <- c(-.9, -.45, .09, .07, .045, rep(-.05, ncol(trends)))
  weight <- c(30, 30, 750, 750, 750, rep(30, ncol(trends)))
  car <- interaction(clean$session_key, clean$driver_number, drop = TRUE)
  keep <- rep(TRUE, nrow(clean))
  for (pass in 1:3) {
    x <- design[keep, , drop = FALSE]
    group <- droplevels(car[keep])
    y <- clean$lap_duration[keep]
    x <- apply(x, 2, function(v) v - ave(v, group))
    y <- y - ave(y, group)
    beta <- solve(crossprod(x) + diag(weight), crossprod(x, y) + weight * prior)
    residual <- as.vector(y - x %*% beta)
    keep[keep] <- abs(residual - median(residual)) <= max(1, 3 * mad(residual))
  }
  list(offset = setNames(c(beta[1:2], 0), compounds),
       slope = setNames(pmin(.30, pmax(.01, beta[3:5])), compounds))
}

simulator_green_laps <- function(dry, phases) {
  green <- subset(phases, green_s > 0 & sc_s + vsc_s + red_s + restart_s + unknown_s == 0)
  lap_key <- c("session_key", "driver_number", "lap_number")
  merge(subset(dry, lap_number > 2 & pit_records == 0 & is_pit_out_lap == "False" &
                          rain_at_lap_start == 0 & is.finite(tyre_age_at_lap_start) &
                          lap_duration > 45 & lap_duration < 180), green[lap_key], by = lap_key)
}

# Build the simulator's small input tables from the existing offline archive.
build_simulator_profiles <- function(root = ".", training_end = NULL) {
  tables <- file.path(root, "06_Outputs/Tables")
  read_table <- function(name) read.csv(file.path(tables, paste0(name, ".csv")))
  races <- read_table("Historical_race_summary")
  costs <- read_table("Historical_pit_loss_by_circuit")
  laps <- read.csv(file.path(root, "02_Data/Processed/Historical_driver_laps.csv"))
  if (!is.null(training_end)) {
    races <- subset(races, year <= training_end)
    laps <- subset(laps, session_key %in% races$session_key)
  }
  pit <- subset(read_table("Historical_matched_pit_stops"),
                session_key %in% races$session_key & reason == "included")
  pit$circuit <- races$circuit_short_name[match(pit$session_key, races$session_key)]
  if (!is.null(training_end)) {
    pooled <- rbind(pit, transform(pit, circuit = "All circuits"))
    costs <- merge(aggregate(estimated_loss_s ~ circuit + state, pooled, median),
                   aggregate(estimated_loss_s ~ circuit + state, pooled, length),
                   by = c("circuit","state"))
    names(costs)[3:4] <- c("median_s","stops")
  }
  laps$circuit <- races$circuit_short_name[match(laps$session_key, races$session_key)]
  season <- subset(races, year == min(2024, max(year)))
  opening <- subset(laps, lap_number == 1)
  compounds <- c("SOFT", "MEDIUM", "HARD")
  dry <- subset(laps, tyre_family == "SLICK" & compound %in% compounds & !is.na(stint))
  stints <- aggregate(tyre_age_at_lap_start ~ circuit + session_key + driver_number + stint + compound, dry, max)
  stints$end_age <- stints$tyre_age_at_lap_start + 1
  phases <- read.csv(file.path(root, "02_Data/Processed/Historical_lap_conditions.csv"))
  clean <- simulator_green_laps(dry, phases)
  # Count complete slick-only histories for finishers. Suspensions can provide
  # a tyre change without a pit stop, so omit those races from this comparison.
  finishers <- read_table("Historical_classification_audit")
  finishers <- subset(finishers, detail %in% c("Finished","Lapped"))
  race_cars <- merge(subset(laps, session_key %in% races$session_key[races$red_flag == 0]),
                     finishers[c("session_key","driver_number","laps_completed")],
                     by = c("session_key","driver_number"))
  histories <- split(race_cars, interaction(race_cars$session_key, race_cars$driver_number, drop = TRUE))
  observed <- do.call(rbind, lapply(histories, function(car) {
    if (nrow(car) != car$laps_completed[1] || !all(car$tyre_family %in% "SLICK") ||
        anyNA(car$stint)) return(NULL)
    data.frame(circuit = car$circuit[1], stops = length(unique(car$stint))-1L)
  }))
  make_track <- function(i) {
    venue <- season$circuit_short_name[i]
    here <- subset(laps, session_key == season$session_key[i])
    start <- subset(opening, circuit == venue & tyre_family == "SLICK" & compound %in% compounds)
    if (!nrow(start)) start <- subset(opening, tyre_family == "SLICK" & compound %in% compounds)
    counts <- table(factor(start$compound, levels = compounds))
    pace <- subset(here, lap_number > 1 & pit_records == 0 & tyre_family == "SLICK" &
                     is_pit_out_lap == "False" & lap_duration > 45 & lap_duration < 180)
    if (!nrow(pace)) pace <- subset(laps, circuit == venue & tyre_family == "SLICK" & lap_duration > 45 & lap_duration < 180)
    row <- data.frame(circuit = venue, race = season$grand_prix[i], laps = max(here$lap_number),
                      lap_seconds = round(median(pace$lap_duration, na.rm = TRUE), 2))
    stops <- observed$stops[observed$circuit == venue]
    row$observed_zero <- sum(stops == 0)
    row$observed_one <- sum(stops == 1)
    row$observed_two <- sum(stops == 2)
    row$observed_more <- sum(stops >= 3)
    green <- subset(pit, circuit == venue & state == "GREEN")
    row$green_pits <- nrow(green)
    row$green_pit_races <- length(unique(green$session_key))
    bounds <- if (nrow(green) >= 5) quantile(green$estimated_loss_s, c(.25, .75)) else c(NA, NA)
    row$green_p25_s <- round(unname(bounds[1]), 3)
    row$green_p75_s <- round(unname(bounds[2]), 3)
    for (state in c("GREEN", "SC", "VSC")) {
      sample <- costs[costs$circuit == venue & costs$state == state & costs$stops >= 3, ]
      if (!nrow(sample)) sample <- costs[costs$circuit == "All circuits" & costs$state == state, ]
      row[[paste0("loss_", state)]] <- round(sample$median_s, 3)
      row[[paste0("source_", state)]] <- sample$circuit
    }
    fit <- simulator_wear(subset(clean, circuit == venue))
    for (compound in compounds) {
      local <- stints$end_age[stints$circuit == venue & stints$compound == compound]
      if (length(local) < 3) local <- stints$end_age[stints$compound == compound]
      row[[paste0("life_", compound)]] <- round(as.numeric(quantile(local, .90)), 1)
      row[[paste0("wear_", compound)]] <- round(fit$slope[compound], 5)
      row[[paste0("offset_", compound)]] <- round(fit$offset[compound], 3)
      row[[paste0("starts_", compound)]] <- as.integer(counts[compound])
    }
    row
  }
  tracks <- do.call(rbind, lapply(seq_len(nrow(season)), make_track))
  stopifnot(nrow(tracks) == nrow(season), !anyDuplicated(tracks$circuit),
            !anyNA(tracks[setdiff(names(tracks), c("green_p25_s", "green_p75_s"))]))
  if (!is.null(training_end)) return(tracks)
  roster <- read.csv(file.path(root, "02_Data/Raw/Bahrain_2024/drivers.csv"))
  roster <- roster[roster$session_key == 9472, ]
  opening24 <- subset(opening, session_key %in% season$session_key)
  order24 <- tapply(opening24$position_lap_end_jolpica, opening24$driver, median, na.rm = TRUE)
  drivers <- data.frame(driver = roster$name_acronym, name = paste(roster$first_name, roster$last_name),
                        team = roster$team_name, colour = roster$team_colour,
                        typical_position = unname(order24[roster$name_acronym]))
  stopifnot(nrow(tracks) == 24, nrow(drivers) == 20, !anyDuplicated(drivers$driver), !anyNA(drivers))
  write.csv(drivers, file.path(tables, "Simulator_drivers.csv"), row.names = FALSE)
  write.csv(tracks, file.path(tables, "Simulator_circuits.csv"), row.names = FALSE)
  invisible(tracks)
}
